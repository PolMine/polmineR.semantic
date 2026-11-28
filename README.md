# polmineR.semantic

Embedding-based semantic search for [polmineR](https://github.com/PolMine/polmineR)
and corpora indexed with the [Corpus Workbench](https://cwb.sourceforge.io).

The package extends polmineR's `corpus`, `subcorpus` and `subcorpus_bundle`
classes. It is kept separate from polmineR so that the Python dependency
(via [reticulate](https://rstudio.github.io/reticulate/) and
sentence-transformers) stays out of the core package, and so that it can be
released on its own schedule while the design is experimental.

## Installation

polmineR.semantic requires polmineR (>= 0.8.9.9049), currently the
development version (branch `dev`):

```r
remotes::install_github("PolMine/polmineR", ref = "dev")
remotes::install_github("PolMine/polmineR.semantic")
```

Encoding queries requires a Python environment with `sentence-transformers`.

The "faiss" backend for large corpora requires [RcppFAISS](https://github.com/PolMine/RcppFAISS)
(compiled against an installation of FAISS) and [arrow](https://arrow.apache.org/docs/r/):

```r
remotes::install_github("PolMine/RcppFAISS")
install.packages("arrow")
```

## Configuration

Text queries are encoded with the model the embeddings were computed with. To
use a local copy of the model (e.g. downloaded with `hf download <model>
--revision <revision> --local-dir <dir>/<model name>`), set the directory with
local copies of models in `.Renviron`:

```
POLMINER_SEMANTIC_MODEL_DIR=${HOME}/path/to/models
```

When the package is loaded, the option `polmineR.semantic.model_dir` is set to
this directory, unless the option is already set.

## MCP server

polmineR can run as a server for the Model Context Protocol (MCP), so that AI
assistants such as Claude Code can query corpora with polmineR (see
`?polmineR::mcp_server`). `mcp_semantic_tools()` adds a tool
`semantic_search`, for corpora with embeddings. To register the server with
the tools of polmineR and semantic search with Claude Code (in a terminal):

```sh
claude mcp add -s user polmineR \
  -e RETICULATE_PYTHON=/path/to/venv/bin/python \
  -- Rscript -e "polmineR::mcp_server(tools = function(corpora) c(polmineR::mcp_tools(corpora), polmineR.semantic::mcp_semantic_tools(corpora)))"
```

- `RETICULATE_PYTHON` is the Python of the environment with
  `sentence-transformers`. It is set for the server only, so other R sessions
  are not affected.
- Corpora are looked up in the registry directory given by the environment
  variable `CORPUS_REGISTRY` (e.g. in `.Renviron`), and the model in
  `POLMINER_SEMANTIC_MODEL_DIR` (see above).
- `-s user` makes the server available in all projects. Use the full path to
  `Rscript` if it is not on the search path of Claude Code.

The tool takes a text (`query`), a region of the corpus (`struc`, e.g. a hit
of a previous search) or a subcorpus (`like`) as query. Without Python and the
model, use `mcp_semantic_tools(corpora, encoder = FALSE)`: The tool then
offers "more like this" (`struc`, `like`) only.

```sh
claude mcp add -s user polmineR \
  -- Rscript -e "polmineR::mcp_server(tools = function(corpora) c(polmineR::mcp_tools(corpora), polmineR.semantic::mcp_semantic_tools(corpora, encoder = FALSE)))"
```

The same arguments are used for a remote server with the HTTP transport
(`polmineR::mcp_http_server()`).
