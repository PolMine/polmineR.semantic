#' Embeddings of corpus regions
#'
#' An `embeddings` object describes vector representations (embeddings) of the
#' regions of a structural attribute (such as paragraphs `p`) of a corpus, and
#' how to access them. It is a handle and does not necessarily hold the
#' vectors: For a large corpus, they are stored in files (Arrow IPC or
#' Parquet) and searched with a FAISS index (backend "faiss"), described by a
#' file `_embeddings.json`. For small corpora and tests, the vectors can be
#' kept in memory as a `matrix` (backend "matrix"). Searching vector files
#' without an index (backend "parquet") is not yet implemented.
#'
#' With backend "faiss", the index finds candidates, which are rescored with
#' the exact vectors of the dataset the index was built from (field
#' `source`/`dataset` of `_embeddings.json`, or argument `dataset`). Rescoring
#' requires random access to vectors: Arrow IPC files (uncompressed) are
#' memory-mapped and fast, Parquet files work, but are slow. If the vectors
#' are not available, similarities are the approximations of the index. The
#' packages 'RcppFAISS' and 'arrow' are required.
#'
#' The class inherits from the `corpus` class. Embeddings refer to regions of
#' one specific build of a corpus: Region numbers (strucs) change when a corpus
#' is rebuilt with a different segmentation. The validity method therefore
#' checks that the corpus version recorded in `_embeddings.json` matches the
#' version of the corpus.
#'
#' Search indexes and memory-mapped vector files are not stored in a slot, but
#' kept in a cache within the package, so that `embeddings` objects can be
#' serialized.
#'
#' @slot s_attribute A length-one `character` vector, the s-attribute whose
#'   regions are embedded (e.g. "p").
#' @slot model A length-one `character` vector, the model (e.g. a Hugging Face
#'   model ID).
#' @slot model_revision A length-one `character` vector, the revision of the
#'   model. Model and revision define the vector space.
#' @slot dim A length-one `integer` vector, the number of dimensions.
#' @slot normalized A length-one `logical` vector, whether vectors are
#'   L2-normalized. If `TRUE`, the dot product is the cosine similarity.
#' @slot metric A length-one `character` vector, "cosine" or "dot".
#' @slot backend A length-one `character` vector, "matrix", "parquet" or
#'   "faiss".
#' @slot path The directory with the file `_embeddings.json`, or
#'   `NA` (backend "matrix").
#' @slot spec A `list`, the parsed content of `_embeddings.json`.
#' @slot vectors A `matrix` with one row per region (backend "matrix"
#'   only).
#' @slot vector_strucs An `integer` vector, the struc numbers of the rows of
#'   slot `vectors`.
#' @slot dataset A length-one `character` vector, the directory of the vector
#'   files used for exact similarities (backend "faiss"), or `NA`.
#' @param .Object A `corpus` object, or a length-one `character` vector with
#'   the ID of a corpus.
#' @param path The directory with the file `_embeddings.json`. If `NULL`, the
#'   directory is taken from the corpus property "embeddings" (path relative to
#'   the data directory of the corpus).
#' @param dataset The directory of the vector files used to rescore the
#'   candidates of a FAISS index (with a file `_embeddings.json` listing the
#'   files). If `NULL`, the directory is taken from field `source`/`dataset`
#'   of `_embeddings.json` (relative paths are relative to `path`). Use
#'   `dataset = NA` to rely on the approximate similarities of the index.
#' @param vectors A `matrix` with vectors (one row per region) to create an
#'   `embeddings` object with the backend "matrix".
#' @param strucs An `integer` vector, the struc numbers of the rows of
#'   `vectors`. Defaults to all regions of `s_attribute` in corpus order.
#' @param s_attribute The s-attribute whose regions are embedded (backend
#'   "matrix").
#' @param model,model_revision Model and model revision (backend "matrix").
#' @param normalize A `logical` value, whether to L2-normalize `vectors`.
#' @param x,object An `embeddings` object.
#' @param ... Further arguments.
#' @exportClass embeddings
#' @rdname embeddings
#' @name embeddings
#' @aliases embeddings-class
#' @seealso [semantic_search()]
#' @family embeddings
#' @examples
#' use("polmineR")
#'
#' # Random vectors for the regions of s-attribute 'speaker' stand in for
#' # embeddings computed with a language model.
#' n <- s_attributes("GERMAPARLMINI", "speaker", unique = FALSE) |> length()
#' m <- matrix(rnorm(n * 16), nrow = n)
#' emb <- embeddings("GERMAPARLMINI", vectors = m, s_attribute = "speaker")
#' emb
setClass(
  "embeddings",
  slots = c(
    s_attribute = "character",
    model = "character",
    model_revision = "character",
    dim = "integer",
    normalized = "logical",
    metric = "character",
    backend = "character",
    path = "character",
    spec = "list",
    vectors = "matrix",
    vector_strucs = "integer",
    dataset = "character"
  ),
  contains = "corpus",
  validity = function(object){
    msg <- character()

    if (length(slot(object, "s_attribute")) != 1L)
      msg <- c(msg, "slot 's_attribute' needs to be a length-one character vector")
    else if (!slot(object, "s_attribute") %in% corpus_s_attributes(corpus = slot(object, "corpus"), registry = slot(object, "registry_dir")))
      msg <- c(msg, sprintf("s-attribute '%s' not available", slot(object, "s_attribute")))

    if (!slot(object, "backend") %in% c("matrix", "parquet", "faiss"))
      msg <- c(msg, "slot 'backend' needs to be 'matrix', 'parquet' or 'faiss'")

    if (slot(object, "backend") == "matrix"){
      v <- slot(object, "vectors")
      if (ncol(v) != slot(object, "dim"))
        msg <- c(msg, "number of columns of slot 'vectors' differs from slot 'dim'")
      if (nrow(v) != length(slot(object, "vector_strucs")))
        msg <- c(msg, "number of rows of slot 'vectors' differs from length of slot 'vector_strucs'")
    }

    # Embeddings refer to one build of a corpus.
    spec_version <- slot(object, "spec")[["corpus_version"]]
    if (!is.null(spec_version)){
      version <- corpus_property(slot(object, "corpus"), registry = slot(object, "registry_dir"), property = "version")
      if (!is.na(version) && !identical(spec_version, version)){
        msg <- c(
          msg,
          sprintf(
            "embeddings computed for corpus version '%s', corpus version is '%s'",
            spec_version, version
          )
        )
      }
    }

    if (length(msg) == 0L) TRUE else msg
  }
)


#' @rdname embeddings
#' @exportMethod embeddings
setGeneric("embeddings", function(.Object, ...) standardGeneric("embeddings"))


#' @rdname embeddings
setMethod("embeddings", "corpus", function(
    .Object, path = NULL, dataset = NULL, vectors = NULL, strucs = NULL,
    s_attribute = NULL,
    model = NA_character_, model_revision = NA_character_, normalize = TRUE,
    ...
  ){
  # Embeddings refer to regions of the corpus, not of a subcorpus.
  x <- as(.Object, "corpus")
  if (!is.null(vectors)) {
    return(
      .embeddings_matrix(
        x, vectors = vectors, strucs = strucs, s_attribute = s_attribute,
        model = model, model_revision = model_revision, normalize = normalize
      )
    )
  }
  .embeddings_spec(x, path = path, dataset = dataset)
})


#' @importMethodsFrom polmineR corpus
#' @rdname embeddings
setMethod("embeddings", "character", function(.Object, ...){
  embeddings(corpus(.Object), ...)
})


#' @rdname embeddings
setMethod("show", "embeddings", function(object){
  cli_text("{.cls embeddings} of corpus {.val {slot(object, 'corpus')}}")
  version <- corpus_property(slot(object, "corpus"), registry = slot(object, "registry_dir"), property = "version")
  backend <- slot(object, "backend")
  if (backend == "faiss"){
    index <- slot(object, "spec")[["index"]]
    backend <- sprintf("faiss (%s)", index[["type"]])
  }
  bullets <- c(
    "*" = "Corpus version: {if (is.na(version)) 'not available' else version}",
    "*" = "Regions of s-attribute: {.val {slot(object, 's_attribute')}}",
    "*" = "Model: {slot(object, 'model')} (revision {slot(object, 'model_revision')})",
    "*" = "Dimensions: {slot(object, 'dim')}",
    "*" = "Backend: {backend}",
    "*" = "Number of regions: {length(object)}"
  )
  if (slot(object, "backend") == "faiss"){
    dataset <- slot(object, "dataset")
    bullets <- c(
      bullets,
      "*" = if (is.na(dataset)) "Exact vectors: not available (approximate similarities)"
        else "Exact vectors: {dataset}"
    )
  }
  cli_bullets(bullets)
  invisible(object)
})


#' @rdname embeddings
setMethod("length", "embeddings", function(x){
  if (slot(x, "backend") == "matrix")
    return(nrow(slot(x, "vectors")))
  n <- slot(x, "spec")[["n"]]
  if (is.null(n)) NA_integer_ else as.integer(n)
})


#' @importFrom RcppCWB cl_attribute_size corpus_s_attributes corpus_property
#' @importFrom cli cli_text cli_bullets
#' @noRd
.embeddings_matrix <- function(x, vectors, strucs, s_attribute, model,
                               model_revision, normalize){
  if (is.null(s_attribute)) stop("argument 's_attribute' is required")
  if (!is.matrix(vectors) || !is.numeric(vectors))
    stop("argument 'vectors' needs to be a numeric matrix")
  if (is.null(strucs)){
    n <- cl_attribute_size(
      corpus = slot(x, "corpus"), attribute = s_attribute,
      attribute_type = "s", registry = slot(x, "registry_dir")
    )
    if (nrow(vectors) != n)
      stop(
        sprintf(
          "'vectors' has %d rows, s-attribute '%s' has %d regions (provide 'strucs')",
          nrow(vectors), s_attribute, n
        )
      )
    strucs <- 0L:(n - 1L)
  }
  storage.mode(vectors) <- "double"
  if (normalize) vectors <- vectors / sqrt(rowSums(vectors^2))
  dimnames(vectors) <- NULL

  y <- new(
    "embeddings",
    x,
    s_attribute = s_attribute,
    model = as.character(model),
    model_revision = as.character(model_revision),
    dim = ncol(vectors),
    normalized = normalize,
    metric = "cosine",
    backend = "matrix",
    path = NA_character_,
    spec = list(),
    vectors = vectors,
    vector_strucs = as.integer(strucs),
    dataset = NA_character_
  )
  y
}


#' @importFrom jsonlite read_json
#' @noRd
.embeddings_spec <- function(x, path, dataset = NULL){
  if (is.null(path)){
    property <- corpus_property(slot(x, "corpus"), registry = slot(x, "registry_dir"), property = "embeddings")
    if (is.na(property)){
      stop(
        sprintf(
          "corpus '%s' does not declare embeddings (corpus property 'embeddings')",
          slot(x, "corpus")
        )
      )
    }
    path <- file.path(slot(x, "data_dir"), property)
  }
  json <- file.path(path, "_embeddings.json")
  if (!file.exists(json)) stop(sprintf("file not found: %s", json))
  spec <- read_json(json)

  if (!identical(spec[["schema"]], "polmineR-embeddings"))
    stop("_embeddings.json: unknown schema")
  if (!identical(toupper(spec[["corpus"]]), slot(x, "corpus")))
    stop(
      sprintf(
        "_embeddings.json refers to corpus '%s', not to '%s'",
        spec[["corpus"]], slot(x, "corpus")
      )
    )

  path <- normalizePath(path)
  if (!is.null(spec[["index"]])){
    backend <- "faiss"
    .check_index_spec(spec)
    dataset <- .resolve_dataset(spec, path = path, dataset = dataset)
  } else {
    # The vector files are described by the _embeddings.json in path.
    backend <- "parquet"
    dataset <- path
  }

  new(
    "embeddings",
    x,
    s_attribute = spec[["s_attribute"]],
    model = spec[["model"]],
    model_revision = if (is.null(spec[["model_revision"]])) NA_character_ else spec[["model_revision"]],
    dim = as.integer(spec[["dim"]]),
    normalized = isTRUE(spec[["normalized"]]),
    metric = if (is.null(spec[["metric"]])) "cosine" else spec[["metric"]],
    backend = backend,
    path = path,
    spec = spec,
    vectors = matrix(numeric(), ncol = as.integer(spec[["dim"]])),
    vector_strucs = integer(),
    dataset = dataset
  )
}


#' Results of a semantic search
#'
#' A `semantic_hits` object is a subcorpus with the regions (e.g. paragraphs)
#' found by [semantic_search()], and the similarity of each region with the
#' query. Since the class inherits from the `subcorpus` class, methods for
#' subcorpora (such as `count()`, `kwic()`, `split()` or `read()`) can be
#' applied to the hits.
#'
#' Regions are stored in corpus order, as expected by methods for subcorpora.
#' The rank of a hit is derived from slot `similarity`. The `subset()`-method
#' keeps slot `similarity` aligned with the regions that remain. If subsetting
#' yields regions that are not regions of the hits (e.g. sentences within
#' paragraphs), similarity values are meaningless and a `subcorpus` is
#' returned.
#'
#' @slot similarity A `numeric` vector, the similarity of the regions with the
#'   query, aligned with slot `strucs`.
#' @slot query The query: A `character` vector, a `numeric` vector, or a
#'   `subcorpus` ("more like this").
#' @slot model A `character` vector, model and revision of the embeddings.
#' @slot match An `integer` vector, aligned with slot `strucs`: for a query
#'   of several texts (or vectors) combined with `"max"` or `"each"`, the
#'   index of the text a hit is most similar to (`"max"`) or was selected for
#'   (`"each"`). Empty otherwise.
#' @slot k A length-one `integer` vector, the number of hits requested.
#' @slot exact A length-one `logical` vector, whether similarity values are
#'   exact (`FALSE` for approximations from a compressed index).
#' @param x,object A `semantic_hits` object.
#' @param subset An expression to subset the hits, see [subset()].
#' @param ... Further arguments passed into the `subset()`-method for
#'   `subcorpus` objects.
#' @exportClass semantic_hits
#' @rdname semantic_hits
#' @name semantic_hits
#' @aliases semantic_hits-class
#' @family embeddings
setClass(
  "semantic_hits",
  slots = c(
    similarity = "numeric",
    match = "integer",
    query = "ANY",
    model = "character",
    k = "integer",
    exact = "logical"
  ),
  contains = "subcorpus",
  validity = function(object){
    n <- length(slot(object, "strucs"))
    if (length(slot(object, "similarity")) != n || nrow(slot(object, "cpos")) != n)
      return("slots 'similarity', 'strucs' and 'cpos' need to have the same length")
    if (!length(slot(object, "match")) %in% c(0L, n))
      return("slot 'match' needs to be empty or to have the length of slot 'strucs'")
    TRUE
  }
)


#' @rdname semantic_hits
#' @param keep.rownames Required for consistency with the S3 generic of the
#'   data.table package. Unused.
#' @param sort A `logical` value, whether to order hits by similarity.
#' @importFrom data.table as.data.table data.table :=
#' @export
#' @method as.data.table semantic_hits
as.data.table.semantic_hits <- function(x, keep.rownames, sort = TRUE, ...){
  dt <- data.table(
    struc = slot(x, "strucs"),
    cpos_left = slot(x, "cpos")[, 1],
    cpos_right = slot(x, "cpos")[, 2],
    similarity = slot(x, "similarity")
  )
  if (length(slot(x, "match")) > 0L) dt[, "match" := slot(x, "match")]
  if (sort) dt <- dt[order(-dt[["similarity"]])]
  dt[, "rank" := seq_len(nrow(dt))]
  dt
}


#' @rdname semantic_hits
setMethod("show", "semantic_hits", function(object){
  q <- slot(object, "query")
  combine <- attr(q, "combine")
  query <- if (is.character(q) && length(q) > 1L){
    sprintf('%d texts (combined: %s), "%s", ...', length(q), combine, q[1])
  } else if (is.character(q)){
    sprintf('"%s"', q[1])
  } else if (is(q, "subcorpus")){
    "subcorpus (more like this)"
  } else if (is.matrix(q) && nrow(q) > 1L){
    sprintf("%d vectors (combined: %s)", nrow(q), combine)
  } else {
    "vector"
  }
  sim <- slot(object, "similarity")
  cli_text("{.cls semantic_hits} in corpus {.val {slot(object, 'corpus')}}")
  cli_bullets(
    c(
      "*" = "Query: {query}",
      "*" = "Model: {slot(object, 'model')}",
      "*" = "Hits: {length(sim)} region{?s} of s-attribute {.val {slot(object, 's_attribute_strucs')}}",
      "*" = "Similarity: {if (length(sim)) sprintf('%.3f to %.3f', min(sim), max(sim)) else '-'}{if (!slot(object, 'exact')) ' (approximate)' else ''}"
    )
  )
  match <- slot(object, "match")
  if (length(match) > 0L){
    n_queries <- if (is.matrix(q)) nrow(q) else length(q)
    cli_bullets(c("*" = "Hits per query: {paste(tabulate(match, nbins = n_queries), collapse = ', ')}"))
  }
  invisible(object)
})


#' @details The `[[`-method returns hits by rank: `x[[1]]` is the hit with the
#'   highest similarity, `x[[1:3]]` the three best hits. The result is a
#'   `semantic_hits` object with the selected regions (in the order of the
#'   corpus), so it can be used like any subcorpus, e.g. with `read()` or as
#'   query of [semantic_search()] ("more like this").
#' @param i An `integer` vector, the ranks of the hits to select.
#' @rdname semantic_hits
setMethod("[[", "semantic_hits", function(x, i){
  n <- length(slot(x, "similarity"))
  if (!is.numeric(i) || length(i) == 0L || anyNA(i))
    stop("i needs to be a numeric vector with ranks of hits")
  i <- as.integer(i)
  if (any(i < 1L | i > n))
    stop(sprintf("ranks need to be between 1 and %d (number of hits)", n))
  # ties keep the order of the corpus, as in as.data.table()
  idx <- sort(order(-slot(x, "similarity"))[unique(i)])
  cpos <- slot(x, "cpos")[idx, , drop = FALSE]
  slot(x, "cpos") <- cpos
  slot(x, "strucs") <- slot(x, "strucs")[idx]
  slot(x, "similarity") <- slot(x, "similarity")[idx]
  if (length(slot(x, "match")) > 0L) slot(x, "match") <- slot(x, "match")[idx]
  slot(x, "size") <- as.integer(sum(cpos[, 2] - cpos[, 1] + 1L))
  x
})


#' @rdname semantic_hits
setMethod("subset", "semantic_hits", function(x, subset, ...){
  s_attr <- slot(x, "s_attribute_strucs")
  # Within this method, the argument 'subset' masks the generic, so the call
  # is forwarded via a helper.
  y <- .subset_subcorpus(as(x, "subcorpus"), {{ subset }}, ...)
  if (is.null(y)) return(NULL)

  # The subset()-method for subcorpora may report the s-attribute used for
  # subsetting in slot 's_attribute_strucs', even if regions are unchanged.
  # So hits are matched by their regions: if every region of the result is a
  # region of the hits, similarity values remain valid.
  idx <- match(
    paste(slot(y, "cpos")[, 1], slot(y, "cpos")[, 2]),
    paste(slot(x, "cpos")[, 1], slot(x, "cpos")[, 2])
  )
  if (anyNA(idx)){
    cli_alert_info(
      "regions do not correspond to regions of s-attribute {.val {s_attr}} any more, returning subcorpus without similarity values"
    )
    return(y)
  }
  new(
    "semantic_hits",
    y,
    strucs = slot(x, "strucs")[idx],
    s_attribute_strucs = s_attr,
    similarity = slot(x, "similarity")[idx],
    match = if (length(slot(x, "match")) > 0L) slot(x, "match")[idx] else integer(),
    query = slot(x, "query"),
    model = slot(x, "model"),
    k = slot(x, "k"),
    exact = slot(x, "exact")
  )
})


#' Call the subset() generic for a subcorpus, forwarding the expression.
#' @importMethodsFrom polmineR subset
#' @importFrom cli cli_alert_info
#' @noRd
.subset_subcorpus <- function(x, ...) subset(x, ...)


#' Semantic search
#'
#' Find the regions of a corpus (e.g. paragraphs) that are most similar to a
#' query, using embeddings. Applied to a `subcorpus`, the search is restricted
#' to the regions fully contained in the subcorpus. Applied to a
#' `subcorpus_bundle`, `k` hits are returned for each subcorpus.
#'
#' The query can be:
#'
#' - a `character` vector, which is encoded with the model the embeddings were
#'   computed with (see [encoder()]). Several texts (e.g. exemplary
#'   statements) are combined as given by argument `combine`.
#' - a `numeric` vector with the same number of dimensions as the embeddings
#'   (a query that has been encoded already), or a `matrix` with one row for
#'   each of several queries, combined as given by argument `combine`.
#' - a `subcorpus` ("more like this"): The query is the mean of the vectors of
#'   the regions of the subcorpus. No model is required. These regions are
#'   excluded from the result if `exclude_query` is `TRUE`.
#'
#' Several texts or vectors are combined in one of two ways:
#'
#' - `combine = "mean"`: The query is the mean of the (normalized) vectors,
#'   and one search is performed. This suits variations of one idea (e.g.
#'   paraphrases), as the mean keeps what the texts have in common. For
#'   texts on different aspects, the mean may be similar to none of them.
#' - `combine = "max"`: Each text is searched, and the similarity of a region
#'   is its highest similarity to one of the texts. The regions closest to
#'   one of the texts are found, but a text with many close matches may yield
#'   all hits.
#' - `combine = "each"`: Each text is searched, and the texts take hits in
#'   turn, each its best hit not taken by another text, so that each of `n`
#'   texts yields about `k / n` of `k` hits (also if texts are similar). The
#'   similarity of a hit is its similarity to the text it was selected for.
#'   This suits texts on different aspects of a topic, if each aspect is to
#'   be represented.
#'
#' For `"max"` and `"each"`, slot `match` of the result is the index of the
#' text a hit is most similar to, or was selected for (column `match` of
#' `as.data.table()`).
#'
#' With backend "faiss" (see [embeddings()]), the index returns `candidates`
#' regions, which are rescored with exact vectors. Searching a subcorpus with
#' no more than `exhaustive` regions, the vectors of all its regions are scored
#' and the index is not used. Similarities are exact unless the vectors are not
#' available (slot `exact` of the result).
#'
#' @param .Object A `corpus`, `subcorpus` or `subcorpus_bundle` object, or a
#'   length-one `character` vector with a corpus ID.
#' @param query The query, see details.
#' @param k A length-one `integer` vector, the number of hits.
#' @param embeddings An `embeddings` object. Defaults to the embeddings
#'   declared for the corpus (see [embeddings()]).
#' @param encoder The `encoder` to encode a `character` query. If `NULL`, the
#'   function given by option `polmineR.semantic.encoder` is used if set, otherwise an
#'   encoder is created with `encoder(embeddings)` (see [encoder()], e.g. on
#'   option `polmineR.semantic.model_dir`). A custom function set as option
#'   `polmineR.semantic.encoder` is called with arguments `x`, `model`, `revision` and
#'   `prefix` and needs to return a `matrix`.
#' @param exclude_query A `logical` value, whether to exclude the regions of a
#'   `subcorpus` used as query from the result.
#' @param combine How several texts (or rows of a `matrix`) used as query are
#'   combined: `"mean"` (the mean of their vectors), `"max"` (the highest
#'   similarity to one of them) or `"each"` (hits for each of them in turn),
#'   see details.
#' @param ... Further arguments for backend "faiss":
#'   - `nprobe`: The number of inverted lists of an IVF index visited (default:
#'     as stated in `_embeddings.json`, otherwise the default of the index).
#'   - `candidates`: The number of candidates rescored with exact vectors
#'     (default: `max(100, 10 * k)`).
#'   - `exhaustive`: The maximum number of regions of a subcorpus that are
#'     scored without the index (default: 20000).
#' @return A `semantic_hits` object, or a `subcorpus_bundle` of
#'   `semantic_hits` objects for a `subcorpus_bundle`.
#' @exportMethod semantic_search
#' @rdname semantic_search
#' @name semantic_search
#' @family embeddings
#' @examples
#' use("polmineR")
#' n <- s_attributes("GERMAPARLMINI", "speaker", unique = FALSE) |> length()
#' m <- matrix(rnorm(n * 16), nrow = n)
#' emb <- embeddings("GERMAPARLMINI", vectors = m, s_attribute = "speaker")
#'
#' # More like this: utterances similar to the first utterance of a speaker
#' q <- corpus("GERMAPARLMINI") |> subset(speaker == "Volker Kauder")
#' hits <- semantic_search("GERMAPARLMINI", query = q, embeddings = emb, k = 5L)
#' hits
#' as.data.table(hits)
#'
#' # Restrict search to a subcorpus, and to each subcorpus of a bundle
#' corpus("GERMAPARLMINI") |>
#'   subset(party == "SPD") |>
#'   semantic_search(query = q, embeddings = emb, k = 3L)
#'
#' corpus("GERMAPARLMINI") |>
#'   split(s_attribute = "party") |>
#'   semantic_search(query = q, embeddings = emb, k = 3L)
setGeneric("semantic_search", function(.Object, ...) standardGeneric("semantic_search"))


#' @rdname semantic_search
setMethod("semantic_search", "corpus", function(.Object, query, k = 10L, embeddings = NULL, encoder = NULL, exclude_query = TRUE, combine = c("mean", "max", "each"), ...){
  if (is.null(embeddings)) embeddings <- embeddings(.Object)
  combine <- match.arg(combine)
  .semantic_search(
    .Object, query = .query_vector(query, embeddings, encoder, combine = combine), strucs = NULL,
    k = k, embeddings = embeddings, exclude_query = exclude_query, ...
  )
})


#' @rdname semantic_search
setMethod("semantic_search", "subcorpus", function(.Object, query, k = 10L, embeddings = NULL, encoder = NULL, exclude_query = TRUE, combine = c("mean", "max", "each"), ...){
  if (is.null(embeddings)) embeddings <- embeddings(.Object)
  combine <- match.arg(combine)
  .semantic_search(
    .Object, query = .query_vector(query, embeddings, encoder, combine = combine),
    strucs = .contained_strucs(.Object, slot(embeddings, "s_attribute")),
    k = k, embeddings = embeddings, exclude_query = exclude_query, ...
  )
})


#' @rdname semantic_search
setMethod("semantic_search", "subcorpus_bundle", function(.Object, query, k = 10L, embeddings = NULL, encoder = NULL, exclude_query = TRUE, combine = c("mean", "max", "each"), ...){
  if (is.null(embeddings)) embeddings <- embeddings(as(.Object, "corpus"))
  combine <- match.arg(combine)
  # Encode the query once for all subcorpora.
  q <- .query_vector(query, embeddings, encoder, combine = combine)
  y <- as(as(.Object, "corpus"), "subcorpus_bundle")
  slot(y, "objects") <- lapply(
    slot(.Object, "objects"),
    function(sc){
      .semantic_search(
        sc, query = q,
        strucs = .contained_strucs(sc, slot(embeddings, "s_attribute")),
        k = k, embeddings = embeddings, exclude_query = exclude_query, ...
      )
    }
  )
  names(slot(y, "objects")) <- names(.Object)
  y
})


#' @rdname semantic_search
setMethod("semantic_search", "character", function(.Object, ...){
  semantic_search(corpus(.Object), ...)
})


#' Turn a query into a vector, or into a matrix with one row for each of
#' several queries if combine is "max". The original query is kept as
#' attribute "query" (with attribute "combine" for several queries), the
#' regions of a subcorpus used as query as attribute "strucs".
#' @noRd
.query_vector <- function(query, embeddings, encoder = NULL, combine = "mean"){
  if (is(query, "subcorpus")){
    strucs <- .contained_strucs(query, slot(embeddings, "s_attribute"))
    if (length(strucs) == 0L)
      stop(
        sprintf(
          "query subcorpus does not contain a region of s-attribute '%s'",
          slot(embeddings, "s_attribute")
        )
      )
    v <- colMeans(.get_vectors(embeddings, strucs), na.rm = TRUE)
    attr(v, "strucs") <- strucs
  } else if (is.character(query)){
    if (length(query) == 0L || anyNA(query) || !all(nzchar(trimws(query))))
      stop("query needs to be one or several non-empty texts")
    if (is.null(encoder)) encoder <- getOption("polmineR.semantic.encoder")
    if (is.null(encoder)) encoder <- polmineR.semantic::encoder(embeddings)
    if (is(encoder, "encoder")){
      # the encoder needs to belong to the vector space of the embeddings
      for (s in c("model", "revision")){
        a <- slot(encoder, s)
        b <- slot(embeddings, if (s == "model") "model" else "model_revision")
        if (!identical(a, b)) stop(sprintf("%s of the encoder (%s) differs from the embeddings (%s)", s, a, b))
      }
      v <- encoder(query, type = "query")
    } else if (is.function(encoder)){
      v <- encoder(
        query,
        model = slot(embeddings, "model"),
        revision = slot(embeddings, "model_revision"),
        prefix = slot(embeddings, "spec")[["query"]][["prefix"]]
      )
    } else {
      stop("encoder needs to be an encoder object or a function")
    }
    v <- if (is.matrix(v)) v else matrix(as.numeric(v), nrow = 1L)
    if (nrow(v) != length(query))
      stop(sprintf("the encoder returned %d vectors for %d texts", nrow(v), length(query)))
  } else if (is.numeric(query)){
    v <- if (is.matrix(query)) query else as.numeric(query)
    if (is.matrix(v) && nrow(v) == 0L) stop("query matrix has no rows")
  } else {
    stop("query needs to be a character vector, a numeric vector or matrix, or a subcorpus")
  }

  strucs <- attr(v, "strucs")
  v <- if (is.matrix(v)) unname(v) else matrix(as.numeric(v), nrow = 1L)
  storage.mode(v) <- "double"
  if (ncol(v) != slot(embeddings, "dim"))
    stop(sprintf("query has %d dimensions, embeddings have %d", ncol(v), slot(embeddings, "dim")))
  normalized <- slot(embeddings, "normalized")
  if (normalized) v <- v / sqrt(rowSums(v^2))

  several <- nrow(v) > 1L
  if (!several || combine == "mean"){
    v <- colMeans(v)
    if (normalized && several) v <- v / sqrt(sum(v^2))
  }
  if (several) attr(query, "combine") <- combine
  attr(v, "strucs") <- strucs
  attr(v, "query") <- query
  v
}


#' Get the strucs of the regions of an s-attribute fully contained in the
#' regions of a subcorpus.
#' @importFrom RcppCWB cl_attribute_size get_region_matrix
#' @importFrom data.table foverlaps setkeyv
#' @noRd
.contained_strucs <- function(x, s_attribute){
  if (identical(slot(x, "s_attribute_strucs"), s_attribute))
    return(slot(x, "strucs"))

  n <- cl_attribute_size(
    corpus = slot(x, "corpus"), attribute = s_attribute,
    attribute_type = "s", registry = slot(x, "registry_dir")
  )
  regions <- get_region_matrix(
    corpus = slot(x, "corpus"), s_attribute = s_attribute,
    strucs = 0L:(n - 1L), registry = slot(x, "registry_dir")
  )
  units <- data.table(struc = 0L:(n - 1L), start = regions[, 1], end = regions[, 2])
  sc <- data.table(start = slot(x, "cpos")[, 1], end = slot(x, "cpos")[, 2])
  setkeyv(sc, c("start", "end"))
  matched <- foverlaps(units, sc, type = "within", nomatch = NULL)
  sort(unique(matched[["struc"]]))
}


#' Get vectors for strucs (rows in the order of strucs, NA if not available).
#' @noRd
.get_vectors <- function(embeddings, strucs){
  switch(
    slot(embeddings, "backend"),
    matrix = slot(embeddings, "vectors")[
      match(strucs, slot(embeddings, "vector_strucs")), , drop = FALSE
    ],
    faiss = ,
    parquet = {
      dataset <- slot(embeddings, "dataset")
      if (is.na(dataset))
        stop("the vectors of the embeddings are not available (see argument 'dataset' of embeddings())")
      .read_vectors(dataset, strucs = strucs, dim = slot(embeddings, "dim"))
    },
    stop(sprintf("backend '%s' not yet implemented", slot(embeddings, "backend")))
  )
}


#' Search the k regions most similar to vector q, restricted to strucs (if not
#' NULL), without the regions in exclude. Returns a list with a data.table
#' (columns struc and similarity) and whether similarities are exact.
#' @noRd
.search_backend <- function(embeddings, q, strucs, k, exclude = NULL, ...){
  switch(
    slot(embeddings, "backend"),
    matrix = {
      if (!is.null(exclude)){
        if (is.null(strucs)) strucs <- slot(embeddings, "vector_strucs")
        strucs <- setdiff(strucs, exclude)
      }
      rows <- if (is.null(strucs)){
        seq_len(nrow(slot(embeddings, "vectors")))
      } else {
        r <- match(strucs, slot(embeddings, "vector_strucs"))
        r[!is.na(r)]
      }
      sim <- as.vector(slot(embeddings, "vectors")[rows, , drop = FALSE] %*% q)
      top <- order(-sim)[seq_len(min(k, length(sim)))]
      list(
        hits = data.table(
          struc = slot(embeddings, "vector_strucs")[rows][top],
          similarity = sim[top]
        ),
        exact = TRUE
      )
    },
    faiss = .search_faiss(embeddings, q = q, strucs = strucs, k = k, exclude = exclude, ...),
    # "parquet": exhaustive search over the vectors, partition by partition
    stop(sprintf("backend '%s' not yet implemented", slot(embeddings, "backend")))
  )
}


#' Search with several query vectors (rows of Q). Each query is searched for
#' k hits. Returns hits with column match, the index of the query.
#'
#' - "max": The similarity of a region is its highest similarity to one of
#'   the queries. The union of the hits of the queries contains the k regions
#'   with the highest similarities, which are rescored with all queries if
#'   the vectors are available.
#' - "each": The queries take hits in turn, each its best hit not taken
#'   already, until there are k hits. As no query takes more than k hits,
#'   the k hits of each query suffice for its share.
#' @noRd
.search_several <- function(embeddings, Q, combine = c("max", "each"), strucs, k, exclude = NULL, ...){
  combine <- match.arg(combine)
  results <- lapply(
    seq_len(nrow(Q)),
    function(i) .search_backend(embeddings, q = Q[i, ], strucs = strucs, k = k, exclude = exclude, ...)
  )
  exact <- all(vapply(results, function(r) isTRUE(r[["exact"]]), logical(1)))
  hits <- do.call(
    rbind,
    lapply(
      seq_along(results),
      function(i){
        h <- results[[i]][["hits"]]
        data.table(
          struc = h[["struc"]], similarity = h[["similarity"]],
          match = rep(i, nrow(h)), rank = seq_len(nrow(h))
        )
      }
    )
  )
  empty <- data.table(struc = integer(), similarity = numeric(), match = integer())
  if (nrow(hits) == 0L) return(list(hits = empty, exact = exact))

  if (combine == "each"){
    # Round robin: each query in turn takes its best hit not taken already.
    lists <- lapply(results, `[[`, "hits")
    pos <- rep(1L, length(lists))
    taken <- integer()
    selected <- list()
    repeat {
      progress <- FALSE
      for (i in seq_along(lists)){
        if (length(taken) >= k) break
        h <- lists[[i]]
        while (pos[i] <= nrow(h) && h[["struc"]][pos[i]] %in% taken) pos[i] <- pos[i] + 1L
        if (pos[i] > nrow(h)) next
        taken <- c(taken, h[["struc"]][pos[i]])
        selected[[length(selected) + 1L]] <- data.table(
          struc = h[["struc"]][pos[i]], similarity = h[["similarity"]][pos[i]], match = i
        )
        pos[i] <- pos[i] + 1L
        progress <- TRUE
      }
      if (length(taken) >= k || !progress) break
    }
    return(list(hits = do.call(rbind, selected), exact = exact))
  }

  labels <- unique(hits[["struc"]])
  if (exact){
    sim <- .get_vectors(embeddings, labels) %*% t(Q)
    ok <- !is.na(sim[, 1L])
    labels <- labels[ok]
    sim <- sim[ok, , drop = FALSE]
    match <- max.col(sim, ties.method = "first")
    sim <- sim[cbind(seq_along(labels), match)]
  } else {
    # approximate similarities: the highest one reported for a region
    hits <- hits[order(-hits[["similarity"]])]
    hits <- hits[!duplicated(hits[["struc"]])]
    labels <- hits[["struc"]]
    sim <- hits[["similarity"]]
    match <- hits[["match"]]
  }
  top <- order(-sim)[seq_len(min(k, length(sim)))]
  list(
    hits = data.table(struc = labels[top], similarity = sim[top], match = as.integer(match[top])),
    exact = exact
  )
}


#' @importFrom RcppCWB get_region_matrix
#' @noRd
.semantic_search <- function(x, query, strucs, k, embeddings, exclude_query, ...){
  k <- as.integer(k)
  excl <- if (exclude_query) attr(query, "strucs") else NULL

  result <- if (is.matrix(query)){
    .search_several(
      embeddings, Q = query, combine = attr(attr(query, "query"), "combine"),
      strucs = strucs, k = k, exclude = excl, ...
    )
  } else {
    .search_backend(
      embeddings, q = as.numeric(query), strucs = strucs, k = k, exclude = excl,
      ...
    )
  }
  # Corpus order, as expected by methods for subcorpora
  hits <- result[["hits"]]
  hits <- hits[order(hits[["struc"]])]

  s_attr <- slot(embeddings, "s_attribute")
  cpos <- if (nrow(hits) > 0L){
    get_region_matrix(
      corpus = slot(x, "corpus"), s_attribute = s_attr,
      strucs = hits[["struc"]], registry = slot(x, "registry_dir")
    )
  } else {
    matrix(integer(), ncol = 2L)
  }
  dimnames(cpos) <- NULL

  sc <- as(as(x, "corpus"), "subcorpus")
  y <- new(
    "semantic_hits",
    sc,
    cpos = cpos,
    strucs = hits[["struc"]],
    s_attribute_strucs = s_attr,
    s_attributes = if (is(x, "subcorpus")) slot(x, "s_attributes") else list(),
    xml = slot(x, "xml"),
    similarity = hits[["similarity"]],
    match = if (is.null(hits[["match"]])) integer() else as.integer(hits[["match"]]),
    query = attr(query, "query"),
    model = paste(slot(embeddings, "model"), slot(embeddings, "model_revision"), sep = "@"),
    k = k,
    exact = result[["exact"]]
  )
  slot(y, "size") <- if (nrow(cpos) > 0L) as.integer(sum(cpos[, 2] - cpos[, 1] + 1L)) else 0L
  y
}


#' Texts of regions of an s-attribute, built from the corpus as the input of
#' the model: tokens of a p-attribute, joined by a separator (as declared by
#' "input" in _embeddings.json).
#' @importFrom RcppCWB get_region_matrix cl_cpos2str
#' @noRd
.region_text <- function(x, s_attribute, strucs, p_attribute = "word", collapse = " "){
  regions <- get_region_matrix(
    corpus = slot(x, "corpus"), s_attribute = s_attribute,
    strucs = strucs, registry = slot(x, "registry_dir")
  )
  vapply(
    seq_len(nrow(regions)),
    function(i){
      str <- cl_cpos2str(
        corpus = slot(x, "corpus"), p_attribute = p_attribute,
        registry = slot(x, "registry_dir"),
        cpos = regions[i, 1]:regions[i, 2]
      )
      Encoding(str) <- slot(x, "encoding")
      paste(str, collapse = collapse)
    },
    character(1)
  )
}
