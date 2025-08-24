#' Disable Package Data Tracking
#'
#' Generic function to disable data tracking for specified functions in any package.
#' This function restores the original function definitions.
#'
#' @param pkg Character string of package name (e.g., "dplyr", "tidyr")
#' @param verbs Character vector of function names to restore. If NULL, all tracked functions are restored
#' @param patch_exports Logical indicating whether to patch exported functions (default: TRUE)
#' @return Invisible TRUE on success
#' @export
#' @examples
#' # Disable tracking for all dplyr functions
#' disable_pkg_data_tracking("dplyr")
#'
#' # Disable tracking for specific functions only
#' disable_pkg_data_tracking("dplyr", c("filter", "mutate"))
disable_pkg_data_tracking <- function(pkg, verbs = NULL, patch_exports = TRUE) {
  stopifnot(is.character(pkg), length(pkg) == 1)
  ns <- asNamespace(pkg)
  if (!exists(pkg, envir = .tracked_originals, inherits = FALSE)) {
    return(invisible(TRUE))
  }
  store <- .get_pkg_store(pkg)

  verb_list <- if (is.null(verbs)) ls(store) else intersect(verbs, ls(store))

  if (length(verb_list) == 0) {
    return(invisible(TRUE))
  }

  for (v in verb_list) {
    orig <- get(v, envir = store, inherits = FALSE)
    try(assignInNamespace(v, orig, ns = pkg), silent = TRUE)
    if (patch_exports && .is_pkg_attached(pkg)) {
      pkg_env <- as.environment(paste0("package:", pkg))
      if (!is.null(pkg_env) && exists(v, envir = pkg_env, inherits = FALSE)) {
        if (bindingIsLocked(v, pkg_env)) {
          unlockBinding(v, pkg_env)
        }
        assign(v, orig, envir = pkg_env)
        lockBinding(v, pkg_env)
      }
    }
  }

  # Clean up stored originals
  rm(list = verb_list, envir = store)
  if (length(ls(store)) == 0) {
    rm(list = pkg, envir = .tracked_originals)
  }

  invisible(TRUE)
}