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

# An encoder that encodes every text as the vector of the first region.
fake_encoder <- function(x, model, revision, prefix) m[rep(1L, length(x)), , drop = FALSE]

semantic_tools <- mcp_semantic_tools(
  "GERMAPARLMINI", embeddings = list(GERMAPARLMINI = emb), encoder = fake_encoder
)
tools <- c(polmineR::mcp_tools("GERMAPARLMINI"), semantic_tools)

# Speakers of regions, in UTF-8 (GERMAPARLMINI is latin1-encoded).
hits_speaker <- function(struc){
  y <- RcppCWB::cl_struc2str("GERMAPARLMINI", s_attribute = "speaker", struc = struc, registry = registry())
  iconv(y, from = "latin1", to = "UTF-8")
}

mcp_call <- function(arguments, tool_list = tools){
  request <- jsonlite::toJSON(
    list(
      jsonrpc = "2.0", id = 1L, method = "tools/call",
      params = list(name = "semantic_search", arguments = arguments)
    ),
    auto_unbox = TRUE
  )
  response <- jsonlite::fromJSON(mcp_process(request, tools = tool_list), simplifyVector = FALSE)
  result <- response[["result"]]
  if (isTRUE(result[["isError"]])) return(structure(result[["content"]][[1]][["text"]], class = "mcp_error"))
  jsonlite::fromJSON(result[["content"]][[1]][["text"]])
}


test_that("mcp_semantic_tools() offers a tool for corpora with embeddings", {
  expect_named(semantic_tools, "semantic_search")
  tool <- semantic_tools[["semantic_search"]]
  expect_true(is.function(tool[["fn"]]))
  expect_identical(tool[["inputSchema"]][["properties"]][["corpus"]][["enum"]], list("GERMAPARLMINI"))
  # same syntax for subcorpora as the tools of polmineR
  expect_identical(tool[["inputSchema"]][["properties"]][["subset"]], polmineR::mcp_schema_subset())

  listed <- jsonlite::fromJSON(mcp_process('{"jsonrpc":"2.0","id":1,"method":"tools/list"}', tools = tools))
  expect_true(all(c("kwic", "semantic_search") %in% listed[["result"]][["tools"]][["name"]]))

  # corpora without embeddings are skipped
  expect_identical(mcp_semantic_tools("GERMAPARLMINI", verbose = FALSE), list())
  expect_message(mcp_semantic_tools("GERMAPARLMINI"), "no embeddings")
  expect_error(mcp_semantic_tools("GERMAPARLMINI", embeddings = list(REUTERS = emb)), "not offered")
  expect_error(mcp_semantic_tools("GERMAPARLMINI", embeddings = list(GERMAPARLMINI = m)), "named list")
})

test_that("semantic_search tool with a text query", {
  y <- mcp_call(list(corpus = "GERMAPARLMINI", query = "Wir brauchen mehr Klimaschutz.", k = 5L))
  expect_identical(y[["query"]], "Wir brauchen mehr Klimaschutz.")
  expect_identical(y[["region"]], "speaker")
  expect_true(y[["exact"]])
  hits <- y[["hits"]]
  expect_identical(hits[["rank"]], 1:5)
  expect_identical(hits[["struc"]][1], 0L)
  expect_equal(hits[["similarity"]][1], 1, tolerance = 1e-4)

  # same as semantic_search()
  ref_hits <- semantic_search("GERMAPARLMINI", query = m[1L, ], k = 5L, embeddings = emb)
  ref <- as.data.table(ref_hits)
  expect_identical(hits[["struc"]], ref[["struc"]])

  # text of the hits, truncated
  expect_true(all(nchar(hits[["text"]]) <= 400L + 3L))
  # the tokens of the region, joined by spaces (as input of the model)
  expect_identical(
    strsplit(hits[["text"]][1], " ")[[1]][1:10],
    enc2utf8(get_token_stream(ref_hits[[1]], p_attribute = "word")[1:10])
  )
  y <- mcp_call(list(corpus = "GERMAPARLMINI", query = "Klimaschutz", k = 2L, max_chars = 50L))
  expect_true(all(nchar(y[["hits"]][["text"]]) <= 53L))
  y <- mcp_call(list(corpus = "GERMAPARLMINI", query = "Klimaschutz", k = 2L, max_chars = 0L))
  expect_null(y[["hits"]][["text"]])
})

test_that("semantic_search tool with several texts as query", {
  row_encoder <- function(x, ...) m[as.integer(x), , drop = FALSE]
  tools_rows <- mcp_semantic_tools("GERMAPARLMINI", embeddings = list(GERMAPARLMINI = emb), encoder = row_encoder)
  for (combine in c("mean", "max", "each")){
    y <- mcp_call(list(corpus = "GERMAPARLMINI", query = list("1", "2", "3"), combine = combine, k = 6L), tool_list = tools_rows)
    expect_identical(y[["query"]], c("1", "2", "3"))
    expect_identical(y[["combine"]], combine)
    ref <- as.data.table(semantic_search("GERMAPARLMINI", query = m[1:3, ], k = 6L, embeddings = emb, combine = combine))
    expect_identical(y[["hits"]][["struc"]], ref[["struc"]])
  }
  # mean is the default
  y <- mcp_call(list(corpus = "GERMAPARLMINI", query = list("1", "2"), k = 3L), tool_list = tools_rows)
  expect_identical(y[["combine"]], "mean")

  # each: hits for each text in turn, with the index of the text
  y <- mcp_call(list(corpus = "GERMAPARLMINI", query = list("1", "2", "3"), combine = "each", k = 6L), tool_list = tools_rows)
  expect_identical(sort(y[["hits"]][["match"]]), c(1L, 1L, 2L, 2L, 3L, 3L))
  expect_null(mcp_call(list(corpus = "GERMAPARLMINI", query = list("1", "2"), k = 3L), tool_list = tools_rows)[["hits"]][["match"]])

  expect_match(mcp_call(list(corpus = "GERMAPARLMINI", query = list("1", "2"), combine = "min"), tool_list = tools_rows), "'mean', 'max' or 'each'")
  expect_match(mcp_call(list(corpus = "GERMAPARLMINI", query = as.list(as.character(1:21))), tool_list = tools_rows), "maximum is 20")
  expect_match(mcp_call(list(corpus = "GERMAPARLMINI", query = list("1", " ")), tool_list = tools_rows), "non-empty")
  expect_identical(
    semantic_tools[["semantic_search"]][["inputSchema"]][["properties"]][["combine"]][["enum"]],
    list("mean", "max", "each")
  )
})

test_that("semantic_search tool reports s-attributes of hits", {
  y <- mcp_call(list(corpus = "GERMAPARLMINI", struc = 0L, k = 3L, s_attributes = list("speaker", "party")))
  hits <- y[["hits"]]
  expect_identical(hits[["speaker"]], hits_speaker(hits[["struc"]]))
  expect_true(all(hits[["party"]] %in% s_attributes("GERMAPARLMINI", "party")))
  expect_s3_class(mcp_call(list(corpus = "GERMAPARLMINI", struc = 0L, s_attributes = list("foo"))), "mcp_error")
})

test_that("semantic_search tool: more like this (struc and like)", {
  # a region as query is excluded
  y <- mcp_call(list(corpus = "GERMAPARLMINI", struc = 0L, k = 5L))
  expect_identical(y[["struc"]], 0L)
  expect_false(0L %in% y[["hits"]][["struc"]])
  ref <- as.data.table(semantic_search("GERMAPARLMINI", query = m[1L, ], k = 6L, embeddings = emb))
  expect_identical(y[["hits"]][["struc"]], ref[["struc"]][-1])

  # a subcorpus as query
  y <- mcp_call(list(corpus = "GERMAPARLMINI", like = list(speaker = "Volker Kauder"), k = 5L))
  kauder <- corpus("GERMAPARLMINI") |> subset(speaker == "Volker Kauder")
  ref <- as.data.table(semantic_search("GERMAPARLMINI", query = kauder, k = 5L, embeddings = emb))
  expect_identical(y[["hits"]][["struc"]], ref[["struc"]])
  expect_length(intersect(y[["hits"]][["struc"]], slot(kauder, "strucs")), 0L)

  expect_s3_class(mcp_call(list(corpus = "GERMAPARLMINI", struc = n_speaker)), "mcp_error")
  expect_match(mcp_call(list(corpus = "GERMAPARLMINI", like = list(speaker = "Nobody"))), "no text matches")
})

test_that("semantic_search tool restricted to a subcorpus", {
  y <- mcp_call(list(corpus = "GERMAPARLMINI", query = "Rente", subset = list(party = "SPD"), k = 3L, s_attributes = list("party")))
  expect_true(all(y[["hits"]][["party"]] == "SPD"))
  spd <- corpus("GERMAPARLMINI") |> subset(party == "SPD")
  ref <- as.data.table(semantic_search(spd, query = m[1L, ], k = 3L, embeddings = emb))
  expect_identical(y[["hits"]][["struc"]], ref[["struc"]])
})

test_that("semantic_search tool checks the query", {
  expect_match(mcp_call(list(corpus = "GERMAPARLMINI")), "exactly one of")
  expect_match(mcp_call(list(corpus = "GERMAPARLMINI", query = "Rente", struc = 1L)), "exactly one of")
  expect_match(mcp_call(list(corpus = "GERMAPARLMINI", query = " ")), "non-empty")
  expect_match(mcp_call(list(corpus = "REUTERS", struc = 1L)), "not available")

  # without text queries
  no_text <- mcp_semantic_tools("GERMAPARLMINI", embeddings = list(GERMAPARLMINI = emb), encoder = FALSE)
  expect_null(no_text[["semantic_search"]][["inputSchema"]][["properties"]][["query"]])
  expect_match(mcp_call(list(corpus = "GERMAPARLMINI", query = "Rente"), tool_list = no_text), "not available on this server")
  expect_length(mcp_call(list(corpus = "GERMAPARLMINI", struc = 1L, k = 2L), tool_list = no_text)[["hits"]][["struc"]], 2L)
})

test_that("mcp_server() offers the semantic_search tool", {
  request <- '{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"semantic_search","arguments":{"corpus":"GERMAPARLMINI","struc":0,"k":2}}}'
  output_file <- tempfile()
  output <- file(output_file, open = "w")
  mcp_server(
    corpora = "GERMAPARLMINI", verbose = FALSE,
    tools = function(corpora) c(
      polmineR::mcp_tools(corpora),
      mcp_semantic_tools(corpora, embeddings = list(GERMAPARLMINI = emb), encoder = FALSE)
    ),
    input = textConnection(request), output = output
  )
  close(output)
  result <- jsonlite::fromJSON(readLines(output_file, encoding = "UTF-8"))[["result"]]
  expect_false(result[["isError"]])
  expect_length(jsonlite::fromJSON(result[["content"]][["text"]])[["hits"]][["struc"]], 2L)
})
