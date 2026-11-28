# polmineR.semantic

Embedding-based semantic search for [polmineR](https://github.com/PolMine/polmineR)
and corpora indexed with the [Corpus Workbench](https://cwb.sourceforge.io).

The package extends polmineR's `corpus`, `subcorpus` and `subcorpus_bundle`
classes. It is kept separate from polmineR so that the Python dependency
(via [reticulate](https://rstudio.github.io/reticulate/) and
sentence-transformers) stays out of the core package, and so that it can be
released on its own schedule while the design is experimental.

## Installation

```r
remotes::install_github("PolMine/polmineR.semantic")
```

Encoding queries requires a Python environment with `sentence-transformers`.

The "faiss" backend for large corpora requires [RcppFAISS](https://github.com/PolMine/RcppFAISS)
(compiled against an installation of FAISS) and [arrow](https://arrow.apache.org/docs/r/):

```r
remotes::install_github("PolMine/RcppFAISS")
install.packages("arrow")
```
