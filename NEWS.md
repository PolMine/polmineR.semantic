# polmineR.semantic 0.0.0.9000-9006

* `semantic_search()` has a third way to combine several texts:
`combine = "each"`, the texts take hits in turn, so that each text (e.g. each
aspect of a topic) is represented. For `"max"` and `"each"`, the new slot
`match` of `semantic_hits` objects (column `match` of `as.data.table()`, and of
the hits returned by the MCP tool) is the index of the text a hit is most
similar to, or was selected for.
* `semantic_search()` accepts several texts (e.g. exemplary statements) or a
matrix of vectors as query, combined as given by the new argument `combine`:
`"mean"` (one search with the mean of the vectors) or `"max"` (the highest
similarity to one of the queries). Previously, only the first of several texts
was used. The MCP tool `semantic_search` accepts an array of texts and argument
`combine` as well.
* If the environment variable `POLMINER_SEMANTIC_MODEL_DIR` is set (e.g. in
`.Renviron` or in the configuration of an MCP server), option
`polmineR.semantic.model_dir` is set to it when the package is loaded, unless
the option is already set. A startup message reports the directory.
* New function `mcp_semantic_tools()` offers semantic search as a tool of the
MCP server of polmineR (`mcp_server()`, `mcp_http_server()`, argument `tools`),
with a text, a region (struc) or a subcorpus as query.
* New vignette "Semantic search with polmineR.semantic", using the paragraph
embeddings of GermaParl2: encoder, search in the corpus and in subcorpora, more
like this, bundles, exact and approximate similarities. The code is evaluated if
GermaParl2 with its embeddings is available, text queries if the Python
environment and the model are available as well.
* Backend "faiss" for `embeddings` objects: `semantic_search()` finds
candidates with a FAISS index (via RcppFAISS, memory-mapped), which are rescored
with the exact vectors of the dataset the index was built from (field
`source`/`dataset` of `_embeddings.json`, or new argument `dataset` of
`embeddings()`). Vectors are read from Arrow IPC files (memory-mapped, fast) or
Parquet files (slow). Subcorpora with no more than `exhaustive` regions are
scored without the index. Without vectors, similarities are the approximations
of the index (slot `exact` of `semantic_hits`). New arguments `nprobe`,
`candidates` and `exhaustive` of `semantic_search()`.
* Semantic search moved from polmineR into this package, so that the Python
dependency (via reticulate) stays out of polmineR (#307 in polmineR).
* Options are renamed from `polmineR.encoder` and `polmineR.model_dir` to
`polmineR.semantic.encoder` and `polmineR.semantic.model_dir`.
* Draft of semantic search (experimental): S4 class `embeddings` and
constructor `embeddings()` for vector representations of the regions of an
s-attribute (e.g. paragraphs), method `semantic_search()` for `corpus`,
`subcorpus` and `subcorpus_bundle` objects, and class `semantic_hits`, which
inherits from `subcorpus` and adds the similarity of regions with the query.
The query can be a character vector (encoded with the model the embeddings were
computed with, see below), a numeric vector or a subcorpus ("more like this").
So far, only vectors held in memory are supported (backend "matrix"). Hits can
be selected by rank with `[[` (e.g. `hits[[1]]` for the best hit), and used as a
subcorpus.
* Method `encoder()` for `embeddings`, `corpus` and `character` objects
(draft): returns an encoder for the model of the embeddings (class
`sentence_encoder`, inheriting from `encoder`, models of sentence-transformers
via reticulate). Encoders are functions that encode texts; model, revision and
prefixes are taken from the embeddings, the revision of a local copy of the
model is checked. Local models are found via argument `path` or option
`polmineR.semantic.model_dir`.
