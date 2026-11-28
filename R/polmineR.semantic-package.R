#' polmineR.semantic: Semantic Search for 'polmineR'
#'
#' Embedding-based semantic search for CWB-indexed corpora, extending the
#' classes of 'polmineR'. The Python dependency (via 'reticulate') is needed
#' only to encode queries with a sentence transformer model.
#'
#' @keywords internal
#' @importFrom methods setClass setGeneric setMethod new slot slot<- as is
#' @importClassesFrom polmineR corpus subcorpus subcorpus_bundle
"_PACKAGE"


# What .onLoad() did, reported by .onAttach().
.startup <- new.env()


#' Set option polmineR.semantic.model_dir to the environment variable
#' POLMINER_SEMANTIC_MODEL_DIR, unless the option is already set. Returns a
#' list with the directory and whether the option was set (invisibly), or NULL
#' if the variable is not set.
#' @noRd
.model_dir_from_env <- function(){
  env <- Sys.getenv("POLMINER_SEMANTIC_MODEL_DIR")
  if (!nzchar(env)) return(invisible(NULL))
  option <- getOption("polmineR.semantic.model_dir")
  if (is.null(option)) options(polmineR.semantic.model_dir = env)
  invisible(list(dir = env, set = is.null(option), option = option))
}


.onLoad <- function(libname, pkgname){
  .startup[["model_dir"]] <- .model_dir_from_env()
}


.onAttach <- function(libname, pkgname){
  md <- .startup[["model_dir"]]
  if (is.null(md)) return(invisible(NULL))
  msg <- if (md[["set"]]){
    sprintf(
      "polmineR.semantic: models are loaded from %s (environment variable POLMINER_SEMANTIC_MODEL_DIR)%s",
      md[["dir"]],
      if (dir.exists(path.expand(md[["dir"]]))) "" else " - directory not found"
    )
  } else if (!identical(path.expand(md[["option"]]), path.expand(md[["dir"]]))){
    sprintf(
      "polmineR.semantic: option polmineR.semantic.model_dir is set (%s), environment variable POLMINER_SEMANTIC_MODEL_DIR (%s) is not used",
      md[["option"]], md[["dir"]]
    )
  }
  if (!is.null(msg)) packageStartupMessage(msg)
  invisible(NULL)
}
