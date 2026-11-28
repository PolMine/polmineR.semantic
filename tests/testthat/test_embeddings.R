library(polmineR)
library(polmineR.semantic)
polmineR::use("polmineR") # base::use() would be found first from the namespace

# Random vectors for the regions of s-attribute 'speaker' of GERMAPARLMINI
# stand in for embeddings computed with a language model.
n_speaker <- RcppCWB::cl_attribute_size(
  corpus = "GERMAPARLMINI", attribute = "speaker", attribute_type = "s",
  registry = registry()
)
set.seed(42)
m <- matrix(rnorm(n_speaker * 8L), nrow = n_speaker)
emb <- embeddings("GERMAPARLMINI", vectors = m, s_attribute = "speaker")
kauder <- corpus("GERMAPARLMINI") |> subset(speaker == "Volker Kauder")


test_that(
  "embeddings() creates an embeddings object with backend 'matrix'",
  {
    expect_s4_class(emb, "embeddings")
    expect_s4_class(emb, "corpus")
    expect_identical(length(emb), n_speaker)
    expect_identical(slot(emb, "dim"), 8L)
    expect_equal(rowSums(slot(emb, "vectors")^2), rep(1, n_speaker))
    expect_true(validObject(emb))
    expect_s4_class(embeddings(kauder, vectors = m, s_attribute = "speaker"), "embeddings")
  }
)

test_that(
  "embeddings() checks input",
  {
    expect_error(embeddings("GERMAPARLMINI", vectors = m[-1L, ], s_attribute = "speaker"))
    expect_error(embeddings("GERMAPARLMINI", vectors = m))
    expect_error(embeddings("GERMAPARLMINI"), "does not declare embeddings")
  }
)

test_that(
  "semantic_search() with a numeric vector as query (corpus)",
  {
    hits <- semantic_search("GERMAPARLMINI", query = m[1L, ], embeddings = emb, k = 5L)
    expect_s4_class(hits, "semantic_hits")
    expect_s4_class(hits, "subcorpus")
    expect_length(slot(hits, "similarity"), 5L)
    expect_true(validObject(hits))

    # the region the query vector is taken from is the best hit
    dt <- as.data.table(hits)
    expect_identical(dt[["struc"]][1], 0L)
    expect_equal(dt[["similarity"]][1], 1)
    expect_identical(dt[["rank"]], 1:5)

    # brute force reference
    v <- slot(emb, "vectors")
    sim <- as.vector(v %*% (m[1L, ] / sqrt(sum(m[1L, ]^2))))
    expect_identical(dt[["struc"]], order(-sim)[1:5] - 1L)

    # regions are in corpus order
    expect_false(is.unsorted(slot(hits, "cpos")[, 1]))
    expect_identical(
      slot(hits, "cpos"),
      RcppCWB::get_region_matrix(
        "GERMAPARLMINI", s_attribute = "speaker", strucs = slot(hits, "strucs"),
        registry = registry()
      ) |> unname()
    )
  }
)

test_that(
  "semantic_search() with a subcorpus as query (more like this)",
  {
    hits <- semantic_search("GERMAPARLMINI", query = kauder, embeddings = emb, k = 5L)
    expect_length(slot(hits, "strucs"), 5L)
    expect_length(intersect(slot(hits, "strucs"), slot(kauder, "strucs")), 0L)
    expect_s4_class(slot(hits, "query"), "subcorpus")

    # With a single region as query, the region itself is the best hit,
    # unless it is excluded.
    k1 <- kauder
    slot(k1, "cpos") <- slot(kauder, "cpos")[1L, , drop = FALSE]
    slot(k1, "strucs") <- slot(kauder, "strucs")[1L]
    hits_incl <- semantic_search(
      "GERMAPARLMINI", query = k1, embeddings = emb, k = 5L,
      exclude_query = FALSE
    )
    dt <- as.data.table(hits_incl)
    expect_identical(dt[["struc"]][1], slot(k1, "strucs"))
    expect_equal(dt[["similarity"]][1], 1)
    hits_excl <- semantic_search("GERMAPARLMINI", query = k1, embeddings = emb, k = 5L)
    expect_false(slot(k1, "strucs") %in% slot(hits_excl, "strucs"))
  }
)

test_that(
  "semantic_search() is restricted to the regions of a subcorpus",
  {
    spd <- corpus("GERMAPARLMINI") |> subset(party == "SPD")
    hits <- semantic_search(spd, query = kauder, embeddings = emb, k = 10L)
    expect_identical(s_attributes(hits, "party"), "SPD")
    expect_true(all(slot(hits, "strucs") %in% slot(spd, "strucs")))
  }
)

test_that(
  "semantic_search() for a subcorpus_bundle returns hits for each subcorpus",
  {
    sc_bundle <- corpus("GERMAPARLMINI") |> polmineR::split(s_attribute = "party", verbose = FALSE)
    hits <- semantic_search(sc_bundle, query = kauder, embeddings = emb, k = 3L)
    expect_s4_class(hits, "subcorpus_bundle")
    expect_identical(names(hits), names(sc_bundle))
    expect_true(all(sapply(slot(hits, "objects"), is, "semantic_hits")))
    for (p in names(hits)){
      expect_identical(s_attributes(hits[[p]], "party"), p)
    }
  }
)

test_that(
  "subset() keeps similarity values aligned",
  {
    hits <- semantic_search("GERMAPARLMINI", query = kauder, embeddings = emb, k = 20L)
    party <- s_attributes(hits, "party", unique = FALSE)
    p <- names(sort(table(party), decreasing = TRUE))[1]
    hits_party <- subset(hits, party == !!p)
    expect_s4_class(hits_party, "semantic_hits")
    expect_true(validObject(hits_party))
    expect_identical(slot(hits_party, "strucs"), slot(hits, "strucs")[party == p])
    expect_identical(slot(hits_party, "similarity"), slot(hits, "similarity")[party == p])
    expect_identical(slot(hits_party, "s_attribute_strucs"), "speaker")
  }
)

test_that(
  "[[ selects hits by rank",
  {
    hits <- semantic_search("GERMAPARLMINI", query = m[2L, ], k = 5L, embeddings = emb)
    dt <- data.table::as.data.table(hits)

    h1 <- hits[[1]]
    expect_s4_class(h1, "semantic_hits")
    expect_identical(slot(h1, "strucs"), dt[rank == 1L][["struc"]])
    expect_identical(slot(h1, "similarity"), dt[rank == 1L][["similarity"]])
    expect_identical(slot(h1, "size"), as.integer(dt[rank == 1L, cpos_right - cpos_left + 1L]))
    expect_identical(slot(h1, "query"), slot(hits, "query"))

    h3 <- hits[[c(3, 1, 2)]]
    expect_identical(length(slot(h3, "strucs")), 3L)
    expect_identical(slot(h3, "strucs"), sort(dt[rank <= 3L][["struc"]]))
    expect_identical(slot(h3, "cpos")[, 1], sort(slot(h3, "cpos")[, 1]))
    expect_equal(
      slot(h3, "similarity"),
      dt[rank <= 3L][order(struc)][["similarity"]]
    )

    # a hit as query: more like this, the hit itself is excluded
    mlt <- semantic_search("GERMAPARLMINI", query = h1, k = 3L, embeddings = emb)
    expect_false(slot(h1, "strucs") %in% slot(mlt, "strucs"))

    expect_error(hits[[6]], "between 1 and 5")
    expect_error(hits[[0]], "between 1 and 5")
    expect_error(hits[["a"]], "ranks")
  }
)

test_that(
  "methods for subcorpora can be applied to semantic_hits",
  {
    hits <- semantic_search("GERMAPARLMINI", query = kauder, embeddings = emb, k = 5L)
    expect_s4_class(count(hits, p_attribute = "word"), "count")
    expect_identical(size(hits), sum(slot(hits, "cpos")[, 2] - slot(hits, "cpos")[, 1] + 1L))
  }
)

test_that(
  "semantic_search() checks the query",
  {
    old <- options(polmineR.semantic.encoder = NULL)
    on.exit(options(old))
    # embeddings with backend "matrix" do not state a model
    expect_error(semantic_search("GERMAPARLMINI", query = "Klimaschutz", embeddings = emb), "do not state a model")
    expect_error(semantic_search("GERMAPARLMINI", query = 1:3, embeddings = emb), "dimensions")

    # a custom encoder
    options(polmineR.semantic.encoder = function(x, model, revision, ...) m[2L, , drop = FALSE])
    hits <- semantic_search("GERMAPARLMINI", query = "Klimaschutz", embeddings = emb, k = 1L)
    expect_identical(slot(hits, "strucs"), 1L)
    expect_identical(slot(hits, "query"), "Klimaschutz")
  }
)

test_that(
  "embeddings objects can be serialized",
  {
    f <- tempfile(fileext = ".rds")
    saveRDS(emb, f)
    emb2 <- readRDS(f)
    expect_identical(
      as.data.table(semantic_search("GERMAPARLMINI", query = kauder, embeddings = emb2, k = 3L)),
      as.data.table(semantic_search("GERMAPARLMINI", query = kauder, embeddings = emb, k = 3L))
    )
  }
)


# A directory with the metadata 'hf download --local-dir' writes, standing in
# for a local copy of a model.
fake_model_dir <- function(revision){
  d <- file.path(tempfile(), "gbert-test")
  dir.create(file.path(d, ".cache", "huggingface", "download"), recursive = TRUE)
  writeLines(c(revision, "etag", "123"), file.path(d, ".cache", "huggingface", "download", "config.json.metadata"))
  d
}

emb_model <- embeddings(
  "GERMAPARLMINI", vectors = m, s_attribute = "speaker",
  model = "test/gbert-test", model_revision = "abc123"
)

test_that(
  "encoder() creates an encoder from embeddings, corpus and corpus ID",
  {
    d <- fake_model_dir("abc123")
    enc <- encoder(emb_model, path = d)
    expect_s4_class(enc, "sentence_encoder")
    expect_s4_class(enc, "encoder")
    expect_true(is.function(enc))
    expect_identical(slot(enc, "model"), "test/gbert-test")
    expect_identical(slot(enc, "revision"), "abc123")
    expect_identical(slot(enc, "revision_check"), "verified")
    expect_identical(slot(enc, "path"), normalizePath(d))
    expect_identical(slot(enc, "dimensions"), 8L)
    expect_identical(slot(enc, "s_attribute"), "speaker")
    expect_true(is.na(slot(enc, "query_prefix")))
    out <- capture.output(show(enc), type = "message")
    expect_true(any(grepl("verified", out)))
    expect_true(any(grepl("loaded on first use", out)))

    # local model found via option polmineR.semantic.model_dir
    old <- options(polmineR.semantic.model_dir = dirname(d))
    on.exit(options(old))
    expect_identical(slot(encoder(emb_model), "path"), normalizePath(d))
    options(old)

    # environment variable POLMINER_SEMANTIC_MODEL_DIR sets the option (as
    # when the package is loaded), unless the option is set
    old_env <- Sys.getenv("POLMINER_SEMANTIC_MODEL_DIR", unset = NA)
    old <- options(polmineR.semantic.model_dir = NULL)
    Sys.setenv(POLMINER_SEMANTIC_MODEL_DIR = dirname(d))
    md <- polmineR.semantic:::.model_dir_from_env()
    expect_true(md[["set"]])
    expect_identical(getOption("polmineR.semantic.model_dir"), dirname(d))
    expect_identical(slot(encoder(emb_model), "path"), normalizePath(d))
    options(polmineR.semantic.model_dir = tempfile())
    expect_false(polmineR.semantic:::.model_dir_from_env()[["set"]])
    expect_true(is.na(slot(encoder(emb_model), "path")))
    Sys.unsetenv("POLMINER_SEMANTIC_MODEL_DIR")
    expect_null(polmineR.semantic:::.model_dir_from_env())
    options(old)
    if (!is.na(old_env)) Sys.setenv(POLMINER_SEMANTIC_MODEL_DIR = old_env)

    # without a local copy: Hugging Face hub
    expect_true(is.na(slot(encoder(emb_model), "path")))

    # corpus and corpus ID: the embeddings declared for the corpus
    expect_error(encoder("GERMAPARLMINI"), "does not declare embeddings")
    expect_error(encoder(corpus("GERMAPARLMINI")), "does not declare embeddings")
  }
)

test_that(
  "encoder() checks model and revision",
  {
    expect_error(encoder(emb), "do not state a model")
    expect_error(encoder(emb_model, path = fake_model_dir("other")), "revision")
    expect_warning(
      enc <- encoder(emb_model, path = dirname(fake_model_dir("abc123"))),
      "cannot determine"
    )
    expect_identical(slot(enc, "revision_check"), "unknown")
    expect_error(encoder(emb_model, path = tempfile()), "not found")
  }
)


# Tests that load a model require the Python package sentence-transformers
# and a local copy of the model the embeddings of GERMAPARL2 were computed
# with: Set the environment variable POLMINER_TEST_ENCODER_MODEL to its
# directory.
encoder_model <- Sys.getenv("POLMINER_TEST_ENCODER_MODEL")

test_that(
  "an encoder reproduces stored vectors",
  {
    skip_if(encoder_model == "", "POLMINER_TEST_ENCODER_MODEL not set")
    # py_module_available() would import the module, and with it PyTorch,
    # before the encoder can handle the OpenMP runtimes (see ?encoder)
    skip_if_not(
      !is.null(reticulate::import("importlib.util")$find_spec("sentence_transformers"))
    )
    skip_if_not("GERMAPARL2" %in% RcppCWB::cqp_list_corpora())

    enc <- encoder("GERMAPARL2", path = encoder_model, fp16 = TRUE)
    expect_identical(slot(enc, "revision_check"), "verified")
    v <- enc(polmineR.semantic:::.region_text(corpus("GERMAPARL2"), "p", c(98406L, 5755999L)), type = "document")
    expect_identical(dim(v), c(2L, 1024L))
    expect_equal(sqrt(rowSums(v^2)), c(1, 1), tolerance = 1e-3)
    out <- capture.output(show(enc), type = "message")
    expect_true(any(grepl("Loaded: yes", out)))

    # one text, a matrix with one row
    expect_identical(dim(enc("Klimaschutz")), c(1L, 1024L))
  }
)

test_that(
  ".local_model_revision() reads the revision written by hf download",
  {
    d <- tempfile()
    dir.create(file.path(d, ".cache", "huggingface", "download"), recursive = TRUE)
    expect_identical(polmineR.semantic:::.local_model_revision(d), NA_character_)
    for (f in c("config.json", "vocab.txt")){
      writeLines(c("53404af", "etag", "123"), file.path(d, ".cache", "huggingface", "download", paste0(f, ".metadata")))
    }
    expect_identical(polmineR.semantic:::.local_model_revision(d), "53404af")
    writeLines("other", file.path(d, ".cache", "huggingface", "download", "x.metadata"))
    expect_identical(polmineR.semantic:::.local_model_revision(d), NA_character_)
  }
)


test_that(
  "semantic_search() with several texts or vectors as query",
  {
    # an encoder that encodes text "i" as row i of m
    old <- options(polmineR.semantic.encoder = function(x, ...) m[as.integer(x), , drop = FALSE])
    on.exit(options(old))
    v <- slot(emb, "vectors") # normalized
    q <- m[c(1L, 2L, 3L), ]
    q <- q / sqrt(rowSums(q^2))

    # mean: one search with the mean of the normalized vectors
    hits <- semantic_search("GERMAPARLMINI", query = c("1", "2", "3"), embeddings = emb, k = 5L)
    q_mean <- colMeans(q)
    sim <- as.vector(v %*% (q_mean / sqrt(sum(q_mean^2))))
    dt <- as.data.table(hits)
    expect_identical(dt[["struc"]], order(-sim)[1:5] - 1L)
    expect_equal(dt[["similarity"]], sort(sim, decreasing = TRUE)[1:5])
    expect_identical(attr(slot(hits, "query"), "combine"), "mean")
    out <- capture.output(show(hits), type = "message")
    expect_true(any(grepl("3 texts (combined: mean)", out, fixed = TRUE)))

    # max: the highest similarity to one of the texts
    hits <- semantic_search("GERMAPARLMINI", query = c("1", "2", "3"), embeddings = emb, k = 8L, combine = "max")
    sim <- apply(v %*% t(q), 1L, max)
    dt <- as.data.table(hits)
    expect_identical(dt[["struc"]], order(-sim)[1:8] - 1L)
    expect_equal(dt[["similarity"]], sort(sim, decreasing = TRUE)[1:8])
    # each text is its own best match
    expect_true(all(0:2 %in% dt[["struc"]]))
    expect_equal(dt[["similarity"]][1:3], c(1, 1, 1))

    # a matrix as query is the same as the texts
    expect_identical(
      slot(semantic_search("GERMAPARLMINI", query = m[1:3, ], embeddings = emb, k = 8L, combine = "max"), "strucs"),
      slot(hits, "strucs")
    )
    expect_identical(
      slot(semantic_search("GERMAPARLMINI", query = m[1:3, ], embeddings = emb, k = 5L), "strucs"),
      slot(semantic_search("GERMAPARLMINI", query = c("1", "2", "3"), embeddings = emb, k = 5L), "strucs")
    )

    # restricted to a subcorpus, and for each subcorpus of a bundle
    spd <- corpus("GERMAPARLMINI") |> subset(party == "SPD")
    spd_hits <- semantic_search(spd, query = c("1", "2"), embeddings = emb, k = 3L, combine = "max")
    in_spd <- slot(spd, "strucs")
    sim <- apply(v[in_spd + 1L, ] %*% t(q[1:2, ]), 1L, max)
    expect_identical(slot(spd_hits, "strucs"), sort(in_spd[order(-sim)[1:3]]))
    by_party <- corpus("GERMAPARLMINI") |> polmineR::split(s_attribute = "party")
    bundle_hits <- semantic_search(by_party, query = c("1", "2"), embeddings = emb, k = 2L, combine = "max")
    expect_identical(
      slot(bundle_hits[["SPD"]], "strucs"),
      slot(semantic_search(by_party[["SPD"]], query = c("1", "2"), embeddings = emb, k = 2L, combine = "max"), "strucs")
    )

    # a single text is not affected by combine
    expect_identical(
      slot(semantic_search("GERMAPARLMINI", query = "1", embeddings = emb, k = 5L, combine = "max"), "strucs"),
      slot(semantic_search("GERMAPARLMINI", query = "1", embeddings = emb, k = 5L), "strucs")
    )

    expect_error(semantic_search("GERMAPARLMINI", query = c("1", ""), embeddings = emb), "non-empty")
    expect_error(semantic_search("GERMAPARLMINI", query = c("1", "2"), embeddings = emb, combine = "min"), "should be one of")
    options(polmineR.semantic.encoder = function(x, ...) m[1L, , drop = FALSE])
    expect_error(semantic_search("GERMAPARLMINI", query = c("1", "2"), embeddings = emb), "1 vectors for 2 texts")
  }
)


test_that(
  "semantic_search() with combine = 'each' takes hits from each query in turn",
  {
    v <- slot(emb, "vectors") # normalized
    # Query 1 is the vector of region 0, and queries 2 and 3 are close to
    # region 10, so that with "max", their hits would take most places.
    Q <- rbind(m[1L, ], m[11L, ], m[11L, ] + 0.01 * m[12L, ])
    Qn <- Q / sqrt(rowSums(Q^2))
    hits <- semantic_search("GERMAPARLMINI", query = Q, embeddings = emb, k = 6L, combine = "each")
    dt <- as.data.table(hits)
    expect_identical(nrow(dt), 6L)
    expect_false(anyDuplicated(dt[["struc"]]) > 0L)
    expect_identical(tabulate(dt[["match"]], nbins = 3L), c(2L, 2L, 2L))

    # round robin: each query takes its best hit not taken already, so
    # queries 2 and 3 (nearly the same) get different hits
    ranked <- lapply(1:3, function(i) order(-as.vector(v %*% Qn[i, ])) - 1L)
    expected <- integer(); expected_match <- integer()
    while (length(expected) < 6L){
      for (i in 1:3){
        s <- setdiff(ranked[[i]], expected)[1]
        expected <- c(expected, s); expected_match <- c(expected_match, i)
      }
    }
    expect_setequal(dt[["struc"]], expected)
    expect_identical(dt[["match"]][match(expected, dt[["struc"]])], expected_match)
    # similarity to the query a hit was selected for
    expect_equal(
      dt[["similarity"]],
      vapply(seq_len(nrow(dt)), function(j) sum(v[dt[["struc"]][j] + 1L, ] * Qn[dt[["match"]][j], ]), numeric(1))
    )
    out <- capture.output(show(hits), type = "message")
    expect_true(any(grepl("Hits per query: 2, 2, 2", out, fixed = TRUE)))

    # with "max", the index of the query a hit is most similar to
    hits_max <- semantic_search("GERMAPARLMINI", query = Q, embeddings = emb, k = 6L, combine = "max")
    dt_max <- as.data.table(hits_max)
    sim <- v[dt_max[["struc"]] + 1L, ] %*% t(Qn)
    expect_identical(dt_max[["match"]], max.col(sim, ties.method = "first"))
    expect_length(slot(semantic_search("GERMAPARLMINI", query = Q, embeddings = emb, k = 6L), "match"), 0L)

    # match stays aligned with [[ and subset()
    best <- hits[[1:2]]
    expect_identical(as.data.table(best)[["match"]], dt[["match"]][1:2])
    expect_true(validObject(best))
    first_speaker <- s_attributes(hits[[1]], "speaker")
    sub <- eval(bquote(subset(hits, speaker == .(first_speaker))))
    expect_identical(slot(sub, "match"), slot(hits, "match")[slot(hits, "strucs") %in% slot(sub, "strucs")])
  }
)
