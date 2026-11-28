#' @include embeddings.R faiss.R
NULL


#' Semantic search as a tool of the MCP server of polmineR
#'
#' `mcp_semantic_tools()` returns a tool `semantic_search` for the MCP server
#' of polmineR ([polmineR::mcp_server()], [polmineR::mcp_http_server()]), so
#' that an AI assistant can find the regions of a corpus (e.g. paragraphs)
#' that are similar in meaning to a query.
#'
#' The tool takes one of three queries:
#'
#' - `query`: A text (e.g. a sentence) or several texts (e.g. exemplary
#'   statements, combined as given by argument `combine`, see
#'   [semantic_search()]), encoded with the model the embeddings were computed
#'   with (see [encoder()]). This requires Python and the model on the machine
#'   running the server.
#' - `struc`: A region of the corpus, given by its struc number (e.g. a hit of
#'   a previous search): "more like this".
#' - `like`: A subcorpus, defined as argument `subset` of the tools of
#'   polmineR (e.g. the speeches of a speaker in a year): "more like this",
#'   with the mean of the vectors of its regions as query.
#'
#' The regions of `struc` and `like` are excluded from the result, and these
#' queries do not need the model. Argument `subset` restricts the search to a
#' subcorpus. For each hit, the tool returns its rank, the similarity, the
#' struc number, the values of s-attributes and the beginning of its text.
#'
#' The tool is offered for corpora with embeddings: corpora that declare
#' embeddings in their registry file (see [embeddings()]), or corpora given by
#' argument `embeddings`. Corpora without embeddings are skipped.
#'
#' With the stdio transport ([polmineR::mcp_server()]), stdout is reserved for
#' the protocol. Output of R is suppressed while handling requests, but Python
#' writes to stdout directly, so the model should not print to stdout when it
#' is loaded. The model is loaded when the first text query is encoded, which
#' takes some seconds.
#'
#' @param corpora A `character` vector with the ids of the corpora offered by
#'   the server.
#' @param embeddings A named `list` of `embeddings` objects (names are corpus
#'   ids), for corpora that do not declare embeddings in their registry file
#'   or to use other embeddings. If `NULL` (default), the embeddings declared
#'   by the corpora are used.
#' @param encoder The encoder for text queries: If `NULL` (default), the
#'   function given by option `polmineR.semantic.encoder` if set, otherwise an
#'   encoder created with `encoder(embeddings)` on the first text query. An
#'   `encoder` object or a function (see [semantic_search()]) is used for all
#'   corpora. If `FALSE`, text queries are not offered (e.g. if the server
#'   does not have the model).
#' @param verbose A `logical` value, whether to report corpora without
#'   embeddings.
#' @return A `list` with the tool (a `list` with name, description, JSON
#'   Schema of the input and function), or an empty `list` if no corpus has
#'   embeddings.
#' @export mcp_semantic_tools
#' @importFrom polmineR mcp_arg_chr mcp_arg_int mcp_arg_lgl mcp_get_corpus
#'   mcp_get_object mcp_subcorpus mcp_schema_corpus mcp_schema_subset
#'   mcp_schema_regex mcp_schema_int
#' @importFrom cli cli_alert_info
#' @examples
#' polmineR::use("polmineR")
#' # Random vectors for the regions of s-attribute 'speaker' stand in for
#' # embeddings computed with a model.
#' n <- length(s_attributes("GERMAPARLMINI", "speaker", unique = FALSE))
#' emb <- embeddings(
#'   "GERMAPARLMINI", vectors = matrix(rnorm(n * 16), nrow = n),
#'   s_attribute = "speaker"
#' )
#' tools <- c(
#'   polmineR::mcp_tools("GERMAPARLMINI"),
#'   mcp_semantic_tools("GERMAPARLMINI", embeddings = list(GERMAPARLMINI = emb), encoder = FALSE)
#' )
#' mcp_process(
#'   '{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"semantic_search",
#'   "arguments":{"corpus":"GERMAPARLMINI","struc":0,"k":3,"s_attributes":["speaker"]}}}',
#'   tools = tools
#' )
#'
#' \dontrun{
#' # A server offering the tools of polmineR and semantic search
#' library(polmineR.semantic)
#' mcp_http_server(
#'   corpora = "GERMAPARL2",
#'   tools = function(corpora) c(mcp_tools(corpora), mcp_semantic_tools(corpora))
#' )
#' }
mcp_semantic_tools <- function(corpora, embeddings = NULL, encoder = NULL, verbose = TRUE){
  emb <- .mcp_embeddings(corpora, embeddings = embeddings)
  if (verbose){
    skipped <- setdiff(corpora, names(emb))
    if (length(skipped) > 0L)
      cli_alert_info("no embeddings, semantic search not offered for: {.val {skipped}}")
  }
  if (length(emb) == 0L) return(list())

  text_queries <- !isFALSE(encoder)
  if (!text_queries) encoder <- NULL

  # Encoders created on first use, one for each corpus.
  encoders <- new.env(parent = emptyenv())
  get_encoder <- function(id){
    if (!is.null(encoder)) return(encoder)
    if (!is.null(getOption("polmineR.semantic.encoder"))) return(NULL)
    if (is.null(encoders[[id]])) encoders[[id]] <- polmineR.semantic::encoder(emb[[id]])
    encoders[[id]]
  }

  regions <- vapply(
    names(emb),
    function(id) sprintf("%s: '%s'", id, slot(emb[[id]], "s_attribute")),
    character(1)
  )

  query_types <- c(
    if (text_queries) "'query' (a text or several texts)",
    "'struc' (a region, e.g. a hit of a previous search)",
    "'like' (a subcorpus)"
  )

  properties <- list(
    corpus = mcp_schema_corpus(names(emb)),
    query = if (text_queries) list(
      anyOf = list(
        list(type = "string"),
        list(type = "array", items = list(type = "string"), minItems = 1L, maxItems = 20L)
      ),
      description = paste(
        "A text (e.g. a sentence or a short passage) stating what to find, in",
        "the language of the corpus, or an array of up to 20 texts (e.g.",
        "exemplary statements), combined as given by 'combine'. Regions are",
        "found by meaning, so they do not need to share words with the query."
      )
    ),
    combine = if (text_queries) list(
      type = "string", enum = list("mean", "max", "each"), default = "mean",
      description = paste(
        "How several texts in 'query' are combined. 'mean': one search with",
        "the mean of their vectors, for variations of one idea (e.g.",
        "paraphrases of a statement). 'max': a region's similarity is its",
        "highest similarity to one of the texts; a text with many close",
        "matches may yield all hits. 'each': the texts take hits in turn, so",
        "that each text (e.g. each aspect of a topic) yields about k / n hits.",
        "For 'max' and 'each', 'match' of a hit is the index",
        "(from 1) of the text it is most similar to or was selected for."
      )
    ),
    struc = list(
      type = "integer", minimum = 0L,
      description = paste(
        "Find regions similar to the region with this struc number (as",
        "returned for each hit): more like this. The region is excluded."
      )
    ),
    like = utils::modifyList(
      mcp_schema_subset(),
      list(description = paste(
        "Find regions similar to the regions of a subcorpus, defined as",
        "'subset' (e.g. {\"speaker_name\": \"Svenja Schulze\", \"protocol_year\":",
        "\"2019\"}): more like this, with the mean of their vectors as query.",
        "The regions of the subcorpus are excluded."
      ))
    ),
    subset = mcp_schema_subset(),
    regex = mcp_schema_regex(),
    k = mcp_schema_int(10L, 1L, 50L, "Number of hits."),
    s_attributes = list(
      type = "array", items = list(type = "string"),
      description = paste(
        "Structural attributes to report for each hit, e.g.",
        '["speaker_name", "speaker_party", "protocol_date"].'
      )
    ),
    max_chars = mcp_schema_int(
      400L, 0L, 4000L,
      "Maximum number of characters of the text of each hit (0: no text)."
    )
  )
  properties <- properties[!vapply(properties, is.null, logical(1))]

  tool <- list(
    name = "semantic_search",
    description = paste(
      "Semantic search: find the regions of a corpus that are most similar in",
      "meaning to a query, using embeddings computed with a language model",
      "(cosine similarity). Regions are", paste(regions, collapse = ", "),
      "(s-attribute). Unlike count or kwic, this finds passages that express",
      "an idea in other words, but the result is a ranking of the k most",
      "similar regions, not a complete list of occurrences, so do not use it",
      "for counts. Give exactly one of", paste(query_types, collapse = ", "),
      "as query. Use 'subset' to search a subcorpus only, and read_text to",
      "read the context of a hit."
    ),
    inputSchema = list(type = "object", properties = properties, required = list("corpus")),
    fn = function(args){
      x <- mcp_get_object(args, corpora = names(emb))
      id <- slot(x, "corpus")
      e <- emb[[id]]
      s_attr <- slot(e, "s_attribute")

      given <- c(
        query = !is.null(args[["query"]]),
        struc = !is.null(args[["struc"]]),
        like = length(args[["like"]]) > 0L
      )
      if (sum(given) != 1L)
        stop(sprintf("give exactly one of %s as query", paste(query_types, collapse = ", ")))

      if (given[["query"]]){
        if (!text_queries)
          stop("text queries are not available on this server, use 'struc' or 'like' (more like this)")
        query <- mcp_arg_chr(args, "query")
        if (length(query) == 0L || !all(nzchar(trimws(query))))
          stop("'query' needs to be a non-empty string or an array of non-empty strings")
        if (length(query) > 20L)
          stop(sprintf("'query' has %d texts, the maximum is 20", length(query)))
        combine <- mcp_arg_chr(args, "combine", default = "mean")
        if (length(combine) != 1L || !combine %in% c("mean", "max", "each"))
          stop("'combine' needs to be 'mean', 'max' or 'each'")
        enc <- get_encoder(id)
        query_info <- if (length(query) > 1L) list(query = query, combine = combine) else list(query = query)
      } else if (given[["struc"]]){
        struc <- mcp_arg_int(args, "struc", default = NULL)
        query <- .region_subcorpus(x, s_attribute = s_attr, struc = struc)
        enc <- NULL
        query_info <- list(struc = struc)
      } else {
        query <- mcp_subcorpus(
          polmineR::corpus(id), def = args[["like"]],
          regex = mcp_arg_lgl(args, "regex", default = FALSE), required = TRUE
        )
        enc <- NULL
        query_info <- list(like = args[["like"]])
      }

      s_attrs <- mcp_arg_chr(args, "s_attributes", default = character())
      unknown <- setdiff(s_attrs, polmineR::s_attributes(x))
      if (length(unknown) > 0L)
        stop(sprintf("s-attribute(s) not available: %s", paste(unknown, collapse = ", ")))

      hits <- semantic_search(
        x, query = query, k = mcp_arg_int(args, "k", default = 10L, max = 50L),
        embeddings = e, encoder = enc,
        combine = if (given[["query"]]) combine else "mean"
      )
      c(
        list(corpus = id, region = s_attr),
        query_info,
        list(
          model = slot(hits, "model"),
          exact = slot(hits, "exact"),
          hits = .mcp_hits(
            hits, s_attributes = s_attrs,
            max_chars = mcp_arg_int(args, "max_chars", default = 400L, max = 4000L)
          )
        )
      )
    }
  )
  list(semantic_search = tool)
}


#' The embeddings of the corpora: from argument embeddings, otherwise as
#' declared in the registry file. Corpora without embeddings are dropped.
#' @importFrom RcppCWB corpus_property
#' @noRd
.mcp_embeddings <- function(corpora, embeddings = NULL){
  if (!is.null(embeddings)){
    if (!is.list(embeddings) || is.null(names(embeddings)) ||
        !all(vapply(embeddings, is, logical(1), "embeddings")))
      stop("'embeddings' needs to be a named list of embeddings objects")
    unknown <- setdiff(names(embeddings), corpora)
    if (length(unknown) > 0L)
      stop(sprintf("embeddings for corpora not offered: %s", paste(unknown, collapse = ", ")))
  }
  y <- lapply(
    corpora,
    function(id){
      if (!is.null(embeddings[[id]])) return(embeddings[[id]])
      x <- polmineR::corpus(id)
      declared <- corpus_property(slot(x, "corpus"), registry = slot(x, "registry_dir"), property = "embeddings")
      if (is.na(declared)) return(NULL)
      polmineR.semantic::embeddings(x)
    }
  )
  names(y) <- corpora
  y[!vapply(y, is.null, logical(1))]
}


#' A subcorpus with a single region of an s-attribute.
#' @importFrom RcppCWB cl_attribute_size get_region_matrix
#' @noRd
.region_subcorpus <- function(x, s_attribute, struc){
  n <- cl_attribute_size(
    corpus = slot(x, "corpus"), attribute = s_attribute, attribute_type = "s",
    registry = slot(x, "registry_dir")
  )
  if (struc >= n)
    stop(sprintf("struc %d out of range: s-attribute '%s' has %d regions (0 to %d)", struc, s_attribute, n, n - 1L))
  cpos <- get_region_matrix(
    corpus = slot(x, "corpus"), s_attribute = s_attribute, strucs = struc,
    registry = slot(x, "registry_dir")
  )
  dimnames(cpos) <- NULL
  y <- as(as(x, "corpus"), "subcorpus")
  slot(y, "cpos") <- cpos
  slot(y, "strucs") <- struc
  slot(y, "s_attribute_strucs") <- s_attribute
  slot(y, "size") <- as.integer(cpos[1, 2] - cpos[1, 1] + 1L)
  y
}


#' The hits as a data.frame for the JSON result of the tool: rank,
#' similarity, struc, values of s-attributes (at the first token of a hit) and
#' text (truncated to max_chars).
#' @importFrom RcppCWB cl_cpos2struc cl_struc2str
#' @noRd
.mcp_hits <- function(hits, s_attributes = character(), max_chars = 400L){
  dt <- as.data.table(hits)
  y <- data.frame(rank = dt[["rank"]], similarity = dt[["similarity"]], struc = dt[["struc"]])
  if (!is.null(dt[["match"]])) y[["match"]] <- dt[["match"]]
  corpus_id <- slot(hits, "corpus")
  registry <- slot(hits, "registry_dir")
  for (s_attr in s_attributes){
    strucs <- cl_cpos2struc(
      corpus = corpus_id, s_attribute = s_attr, cpos = dt[["cpos_left"]], registry = registry
    )
    values <- rep(NA_character_, length(strucs))
    ok <- strucs >= 0L
    if (any(ok)){
      values[ok] <- cl_struc2str(
        corpus = corpus_id, s_attribute = s_attr, struc = strucs[ok], registry = registry
      )
      Encoding(values) <- slot(hits, "encoding")
      values <- enc2utf8(values)
    }
    y[[s_attr]] <- values
  }
  if (max_chars > 0L && nrow(dt) > 0L){
    text <- enc2utf8(.region_text(hits, s_attribute = slot(hits, "s_attribute_strucs"), strucs = dt[["struc"]]))
    long <- nchar(text) > max_chars
    text[long] <- paste0(substr(text[long], 1L, max_chars), "...")
    y[["text"]] <- text
  }
  y
}
