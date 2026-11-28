library(polmineR)
library(polmineR.semantic)
polmineR::use("polmineR") # base::use() would be found first from the namespace

skip_if_not_installed("RcppFAISS")
skip_if_not_installed("arrow")

# Random vectors for the regions of s-attribute 'speaker' of GERMAPARLMINI,
# as in test_embeddings.R. The same vectors are used with backend "matrix"
# (reference) and backend "faiss".
n_speaker <- RcppCWB::cl_attribute_size(
  corpus = "GERMAPARLMINI", attribute = "speaker", attribute_type = "s",
  registry = registry()
)
set.seed(42)
m <- matrix(rnorm(n_speaker * 8L), nrow = n_speaker)
emb_matrix <- embeddings("GERMAPARLMINI", vectors = m, s_attribute = "speaker")
v <- slot(emb_matrix, "vectors") # normalized
kauder <- corpus("GERMAPARLMINI") |> subset(speaker == "Volker Kauder")

spec_fields <- list(
  schema = "polmineR-embeddings",
  corpus = "GERMAPARLMINI",
  s_attribute = "speaker",
  model = "test/model",
  model_revision = "abc123",
  dim = 8L,
  normalized = TRUE,
  metric = "cosine"
)

# A dataset of vector files, split into two partitions (in reverse order, to
# test that files are ordered by struc).
write_dataset <- function(format = c("arrow_ipc", "parquet")){
  format <- match.arg(format)
  dir <- tempfile("dataset")
  half <- floor(n_speaker / 2)
  parts <- list(seq(half + 1L, n_speaker), seq_len(half))
  ext <- if (format == "arrow_ipc") "arrow" else "parquet"
  files <- lapply(
    seq_along(parts),
    function(i){
      rows <- parts[[i]]
      tbl <- arrow::arrow_table(
        id = rows - 1L,
        embedding = arrow::Array$create(
          lapply(rows, function(r) v[r, ]),
          type = arrow::fixed_size_list_of(arrow::float32(), 8L)
        )
      )
      f <- sprintf("part=%d/part-0.%s", i, ext)
      dir.create(dirname(file.path(dir, f)), recursive = TRUE)
      if (format == "arrow_ipc"){
        arrow::write_ipc_file(tbl, file.path(dir, f), compression = "uncompressed")
      } else {
        arrow::write_parquet(tbl, file.path(dir, f))
      }
      list(path = f, n = length(rows))
    }
  )
  jsonlite::write_json(
    c(spec_fields, list(n = n_speaker, files = files)),
    file.path(dir, "_embeddings.json"), auto_unbox = TRUE
  )
  dir
}

# A FAISS index with IDs (strucs). IVF2,Flat with nprobe = 2 visits all lists,
# so search is exhaustive and results are exact.
write_index <- function(dataset){
  dir <- tempfile("faiss")
  dir.create(dir)
  idx <- RcppFAISS::faiss_index_factory(8L, "IVF2,Flat", metric = "inner_product")
  RcppFAISS::faiss_train(idx, v)
  RcppFAISS::faiss_add(idx, v, ids = seq_len(n_speaker) - 1L)
  RcppFAISS::faiss_write_index(idx, file.path(dir, "index.faiss"))
  jsonlite::write_json(
    c(
      spec_fields,
      list(
        n = n_speaker,
        index = list(library = "faiss", type = "IVF2,Flat", metric = "inner_product", id_map = TRUE, nprobe = 2L),
        source = list(dataset = dataset),
        files = list(list(path = "index.faiss"))
      )
    ),
    file.path(dir, "_embeddings.json"), auto_unbox = TRUE
  )
  dir
}

dataset_ipc <- write_dataset("arrow_ipc")
index_dir <- write_index(dataset_ipc)
emb <- embeddings("GERMAPARLMINI", path = index_dir)

expect_same_hits <- function(x, y){
  expect_identical(slot(x, "strucs"), slot(y, "strucs"))
  expect_identical(slot(x, "match"), slot(y, "match"))
  expect_equal(slot(x, "similarity"), slot(y, "similarity"), tolerance = 1e-6)
}


test_that(
  "embeddings() creates an embeddings object with backend 'faiss'",
  {
    expect_s4_class(emb, "embeddings")
    expect_identical(slot(emb, "backend"), "faiss")
    expect_identical(slot(emb, "dataset"), normalizePath(dataset_ipc))
    expect_identical(length(emb), n_speaker)
    out <- capture.output(show(emb), type = "message")
    expect_true(any(grepl("faiss (IVF2,Flat)", out, fixed = TRUE)))
    expect_true(any(grepl("Exact vectors", out)))
  }
)

test_that(
  "vectors are read from Arrow IPC files in the order of strucs",
  {
    strucs <- c(5L, 0L, as.integer(n_speaker) - 1L, 5L)
    expect_equal(polmineR.semantic:::.get_vectors(emb, strucs), v[strucs + 1L, ], tolerance = 1e-6)
    # a struc without a vector
    expect_true(all(is.na(polmineR.semantic:::.get_vectors(emb, n_speaker + 10L))))
  }
)

test_that(
  "semantic_search() with backend 'faiss' reproduces backend 'matrix'",
  {
    q <- m[1L, ]
    hits <- semantic_search("GERMAPARLMINI", query = q, embeddings = emb, k = 5L)
    expect_s4_class(hits, "semantic_hits")
    expect_true(slot(hits, "exact"))
    expect_true(validObject(hits))
    expect_same_hits(hits, semantic_search("GERMAPARLMINI", query = q, embeddings = emb_matrix, k = 5L))

    # more like this: the regions of the query are excluded
    mlt <- semantic_search("GERMAPARLMINI", query = kauder, embeddings = emb, k = 5L)
    expect_same_hits(mlt, semantic_search("GERMAPARLMINI", query = kauder, embeddings = emb_matrix, k = 5L))
    expect_length(intersect(slot(mlt, "strucs"), slot(kauder, "strucs")), 0L)
  }
)

test_that(
  "semantic_search() with backend 'faiss' in a subcorpus: exhaustive and with the index",
  {
    spd <- corpus("GERMAPARLMINI") |> subset(party == "SPD")
    ref <- semantic_search(spd, query = kauder, embeddings = emb_matrix, k = 10L)
    # small subcorpus: vectors are scored without the index
    expect_same_hits(semantic_search(spd, query = kauder, embeddings = emb, k = 10L), ref)
    # index restricted to the regions of the subcorpus
    hits <- semantic_search(spd, query = kauder, embeddings = emb, k = 10L, exhaustive = 0L)
    expect_same_hits(hits, ref)
    expect_identical(s_attributes(hits, "party"), "SPD")
  }
)

test_that(
  "semantic_search() with backend 'faiss' for a subcorpus_bundle",
  {
    sc_bundle <- corpus("GERMAPARLMINI") |> polmineR::split(s_attribute = "party", verbose = FALSE)
    hits <- semantic_search(sc_bundle, query = kauder, embeddings = emb, k = 3L, exhaustive = 0L)
    ref <- semantic_search(sc_bundle, query = kauder, embeddings = emb_matrix, k = 3L)
    for (p in names(hits)) expect_same_hits(hits[[p]], ref[[p]])
  }
)

test_that(
  "without vectors, similarities of the index are approximate",
  {
    emb_approx <- embeddings("GERMAPARLMINI", path = index_dir, dataset = NA)
    expect_true(is.na(slot(emb_approx, "dataset")))
    hits <- semantic_search("GERMAPARLMINI", query = m[1L, ], embeddings = emb_approx, k = 5L)
    expect_false(slot(hits, "exact"))
    out <- capture.output(show(hits), type = "message")
    expect_true(any(grepl("approximate", out)))
    # IVF2,Flat stores exact vectors, so results are the same
    expect_same_hits(hits, semantic_search("GERMAPARLMINI", query = m[1L, ], embeddings = emb_matrix, k = 5L))
    # more like this needs the vectors
    expect_error(semantic_search("GERMAPARLMINI", query = kauder, embeddings = emb_approx), "not available")
  }
)

test_that(
  "vectors can be read from Parquet files",
  {
    emb_pq <- embeddings("GERMAPARLMINI", path = index_dir, dataset = write_dataset("parquet"))
    expect_same_hits(
      semantic_search("GERMAPARLMINI", query = kauder, embeddings = emb_pq, k = 5L),
      semantic_search("GERMAPARLMINI", query = kauder, embeddings = emb_matrix, k = 5L)
    )
  }
)

test_that(
  "embeddings() checks the dataset of the index",
  {
    expect_error(embeddings("GERMAPARLMINI", path = index_dir, dataset = tempfile()), "not found")
    d <- write_dataset("arrow_ipc")
    spec <- jsonlite::read_json(file.path(d, "_embeddings.json"))
    spec[["model_revision"]] <- "other"
    jsonlite::write_json(spec, file.path(d, "_embeddings.json"), auto_unbox = TRUE)
    expect_error(embeddings("GERMAPARLMINI", path = index_dir, dataset = d), "model_revision")
  }
)

test_that(
  "embeddings objects with backend 'faiss' can be serialized",
  {
    f <- tempfile(fileext = ".rds")
    saveRDS(emb, f)
    emb2 <- readRDS(f)
    # the index is read again if the cache does not hold it
    rm(list = ls(polmineR.semantic:::.cache), envir = polmineR.semantic:::.cache)
    expect_same_hits(
      semantic_search("GERMAPARLMINI", query = kauder, embeddings = emb2, k = 3L),
      semantic_search("GERMAPARLMINI", query = kauder, embeddings = emb, k = 3L)
    )
  }
)


test_that(
  "semantic_search() with several vectors and backend 'faiss' reproduces backend 'matrix'",
  {
    for (combine in c("mean", "max", "each")){
      expect_same_hits(
        semantic_search("GERMAPARLMINI", query = m[1:3, ], embeddings = emb, k = 6L, combine = combine),
        semantic_search("GERMAPARLMINI", query = m[1:3, ], embeddings = emb_matrix, k = 6L, combine = combine)
      )
    }
    # approximate similarities: the highest one reported by the index
    emb_approx <- embeddings("GERMAPARLMINI", path = index_dir, dataset = NA)
    hits <- semantic_search("GERMAPARLMINI", query = m[1:3, ], embeddings = emb_approx, k = 6L, combine = "max")
    expect_false(slot(hits, "exact"))
    expect_same_hits(hits, semantic_search("GERMAPARLMINI", query = m[1:3, ], embeddings = emb_matrix, k = 6L, combine = "max"))
  }
)
