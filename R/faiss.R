#' @include embeddings.R
NULL


# FAISS indexes and memory-mapped vector files, kept for the R session.
# Objects of class embeddings refer to them by path, so that they can be
# serialized.
.cache <- new.env()


#' Check the description of a FAISS index in _embeddings.json.
#' @noRd
.check_index_spec <- function(spec){
  index <- spec[["index"]]
  if (!identical(index[["library"]], "faiss"))
    stop(sprintf("_embeddings.json: index library '%s' not supported (supported: faiss)", index[["library"]]))
  # Labels returned by the index are the strucs of regions.
  if (!isTRUE(index[["id_map"]]))
    stop("_embeddings.json: the index needs to use struc numbers as IDs (id_map)")
  if (identical(index[["metric"]], "inner_product") && !isTRUE(spec[["normalized"]]))
    stop("_embeddings.json: an inner product index requires normalized vectors for cosine similarity")
  invisible(TRUE)
}


#' The directory of the vector files used for exact similarities: argument
#' dataset, or field source/dataset of _embeddings.json. NA if not available.
#' The dataset needs to have the vectors the index was built from.
#' @importFrom cli cli_alert_warning
#' @importFrom jsonlite read_json
#' @noRd
.resolve_dataset <- function(spec, path, dataset = NULL){
  if (length(dataset) == 1L && is.na(dataset)) return(NA_character_)
  explicit <- !is.null(dataset)
  if (!explicit){
    dataset <- spec[["source"]][["dataset"]]
    if (is.null(dataset)) return(NA_character_)
    if (!grepl("^(/|~|[A-Za-z]:)", dataset)) dataset <- file.path(path, dataset)
  }
  dataset <- path.expand(dataset)
  json <- file.path(dataset, "_embeddings.json")
  if (!file.exists(json)){
    if (explicit) stop(sprintf("file not found: %s", json))
    cli_alert_warning(
      "vectors of the index not found in {.path {dataset}}, similarities are approximate (see argument {.arg dataset})"
    )
    return(NA_character_)
  }
  ds_spec <- read_json(json)
  for (field in c("corpus", "corpus_version", "s_attribute", "model", "model_revision", "dim")){
    if (!identical(ds_spec[[field]], spec[[field]])){
      stop(
        sprintf(
          "%s of the vectors in %s (%s) differs from the index (%s)",
          field, dataset, format(ds_spec[[field]]), format(spec[[field]])
        )
      )
    }
  }
  normalizePath(dataset)
}


#' The FAISS index of embeddings, memory-mapped, from the cache if available.
#' @noRd
.faiss_index <- function(embeddings){
  if (!requireNamespace("RcppFAISS", quietly = TRUE))
    stop("package 'RcppFAISS' required for backend 'faiss'")
  files <- vapply(slot(embeddings, "spec")[["files"]], function(f) f[["path"]], character(1))
  file <- files[grepl("\\.faiss$", files)][1]
  if (is.na(file)) file <- "index.faiss"
  file <- file.path(slot(embeddings, "path"), file)

  key <- paste("index", file, sep = ":")
  index <- .cache[[key]]
  # External pointers are invalid after an R session has been restored.
  if (!is.null(index) && !is.null(tryCatch(RcppFAISS::faiss_index_info(index), error = function(e) NULL)))
    return(index)
  if (!file.exists(file)) stop(sprintf("file not found: %s", file))
  index <- RcppFAISS::faiss_read_index(file, mmap = TRUE)
  .cache[[key]] <- index
  index
}


#' The vector files of a dataset: path, format and the strucs (column "id") of
#' each file, ordered by the first struc. From the cache if available.
#' @noRd
.vector_files <- function(dataset){
  key <- paste("files", dataset, sep = ":")
  if (!is.null(.cache[[key]])) return(.cache[[key]])
  if (!requireNamespace("arrow", quietly = TRUE))
    stop("package 'arrow' required to read vector files")

  spec <- read_json(file.path(dataset, "_embeddings.json"))
  entries <- spec[["files"]]
  format <- vapply(
    entries,
    function(f){
      if (!is.null(f[["format"]])) return(f[["format"]])
      switch(
        tolower(tools::file_ext(f[["path"]])),
        parquet = "parquet",
        arrow = , feather = , ipc = "arrow_ipc",
        NA_character_
      )
    },
    character(1)
  )
  entries <- entries[!is.na(format)]
  format <- format[!is.na(format)]
  if (length(entries) == 0L) stop(sprintf("no vector files listed in %s", file.path(dataset, "_embeddings.json")))

  paths <- file.path(dataset, vapply(entries, function(f) f[["path"]], character(1)))
  ids <- lapply(
    seq_along(paths),
    function(i){
      x <- if (format[i] == "arrow_ipc"){
        .vector_table(paths[i], format[i])[["id"]]$as_vector()
      } else {
        arrow::read_parquet(paths[i], col_select = "id")[["id"]]
      }
      as.integer(x)
    }
  )
  first <- vapply(ids, function(x) if (length(x)) min(x) else NA_integer_, integer(1))
  o <- order(first)
  y <- list(path = paths[o], format = format[o], ids = ids[o], first = first[o])
  .cache[[key]] <- y
  y
}


#' The table of a vector file. Arrow IPC files are memory-mapped and cached,
#' Parquet files are read (all vectors of the file) for every request.
#' @importFrom cli cli_alert_info
#' @noRd
.vector_table <- function(path, format){
  if (format == "arrow_ipc"){
    key <- paste("ipc", path, sep = ":")
    if (is.null(.cache[[key]])){
      .cache[[key]] <- arrow::read_ipc_file(path, as_data_frame = FALSE, mmap = TRUE)
    }
    return(.cache[[key]])
  }
  if (!isTRUE(.cache[[".parquet_notified"]])){
    cli_alert_info(
      "reading vectors from Parquet files is slow, consider converting them to Arrow IPC files (uncompressed)"
    )
    .cache[[".parquet_notified"]] <- TRUE
  }
  arrow::read_parquet(path, col_select = "embedding", as_data_frame = FALSE)
}


#' Read the vectors of strucs from the vector files of a dataset. Returns a
#' matrix with rows in the order of strucs (NA if not available).
#' @noRd
.read_vectors <- function(dataset, strucs, dim){
  strucs <- as.integer(strucs)
  y <- matrix(NA_real_, nrow = length(strucs), ncol = dim)
  if (length(strucs) == 0L) return(y)
  files <- .vector_files(dataset)
  file_idx <- findInterval(strucs, files[["first"]])
  for (i in unique(file_idx[file_idx > 0L])){
    pos <- which(file_idx == i)
    rows <- match(strucs[pos], files[["ids"]][[i]])
    found <- !is.na(rows)
    if (!any(found)) next
    tbl <- .vector_table(files[["path"]][i], files[["format"]][i])
    emb <- tbl[["embedding"]]$Take(rows[found] - 1L)
    y[pos[found], ] <- matrix(unlist(emb$as_vector(), use.names = FALSE), ncol = dim, byrow = TRUE)
  }
  y
}


#' Search with a FAISS index: The index finds candidates, which are rescored
#' with exact vectors if available. A subcorpus with no more than exhaustive
#' regions is scored with exact vectors without using the index.
#' @importFrom data.table data.table
#' @importFrom cli cli_alert_info
#' @noRd
.search_faiss <- function(embeddings, q, strucs, k, exclude = NULL,
                          nprobe = NULL, candidates = NULL,
                          exhaustive = 20000L){
  dataset <- slot(embeddings, "dataset")
  dim <- slot(embeddings, "dim")
  exact <- !is.na(dataset)
  empty <- list(hits = data.table(struc = integer(), similarity = numeric()), exact = exact)

  if (!is.null(strucs)){
    if (!is.null(exclude)) strucs <- setdiff(strucs, exclude)
    if (length(strucs) == 0L) return(empty)
  }

  if (exact && !is.null(strucs) && length(strucs) <= exhaustive){
    sim <- as.vector(.read_vectors(dataset, strucs, dim) %*% q)
    ok <- !is.na(sim)
    labels <- strucs[ok]
    sim <- sim[ok]
  } else {
    if (is.null(candidates)) candidates <- max(100L, 10L * k)
    n <- max(as.integer(candidates), k)
    # Excluded regions may be among the candidates of a search of the corpus.
    if (is.null(strucs)) n <- n + length(exclude) else n <- min(n, length(strucs))
    if (is.null(nprobe)) nprobe <- slot(embeddings, "spec")[["index"]][["nprobe"]]

    res <- RcppFAISS::faiss_search(
      .faiss_index(embeddings), query = q, k = n, ids = strucs,
      nprobe = if (is.null(nprobe)) NULL else as.integer(nprobe)
    )
    labels <- res[["labels"]][1L, ]
    sim <- res[["distances"]][1L, ]
    ok <- !is.na(labels)
    labels <- as.integer(labels[ok])
    sim <- sim[ok]
    if (is.null(strucs) && !is.null(exclude)){
      keep <- !labels %in% exclude
      labels <- labels[keep]
      sim <- sim[keep]
    }
    if (!is.null(strucs) && length(labels) < min(k, length(strucs))){
      cli_alert_info(
        "the index found {length(labels)} of {k} hit{?s} in the subcorpus, increase {.arg nprobe} to find more"
      )
    }
    if (exact){
      sim <- as.vector(.read_vectors(dataset, labels, dim) %*% q)
      ok <- !is.na(sim)
      labels <- labels[ok]
      sim <- sim[ok]
    }
  }

  top <- order(-sim)[seq_len(min(k, length(sim)))]
  list(hits = data.table(struc = labels[top], similarity = sim[top]), exact = exact)
}
