#' Enable Package Data Tracking
#'
#' Generic function to enable data tracking for specified functions in any package.
#' This function wraps the specified functions to track row and column changes.
#'
#' @param pkg Character string of package name (e.g., "dplyr", "tidyr")
#' @param verbs Character vector of function names to track
#' @param what Character vector specifying what to track: "rows", "cols", or both
#' @param show_time Logical indicating whether to show execution time (default: FALSE)
#' @param patch_exports Logical indicating whether to patch exported functions (default: TRUE)
#' @param data_arg Integer position of the data argument in the functions (default: 1)
#' @param format Character string: "full" (show arguments) or "short" (function name only)
#' @return Invisible TRUE on success
#' @export
#' @examples
#' # Enable tracking for dplyr functions
#' enable_pkg_data_tracking("dplyr", c("filter", "mutate"))
#'
#' # Enable with full format and time tracking
#' enable_pkg_data_tracking("dplyr", c("filter", "mutate"),
#'                          format = "full", show_time = TRUE)
enable_pkg_data_tracking <- function(
  pkg,
  verbs = NULL,
  what = c("rows", "cols"),
  show_time = FALSE,
  patch_exports = TRUE,
  data_arg = 1,
  format = c("full", "short")
) {
  stopifnot(is.character(pkg), length(pkg) == 1)
  what <- unique(match.arg(what, c("rows", "cols"), several.ok = TRUE))
  format <- match.arg(format)

  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop(sprintf("Package '%s' is not installed.", pkg))
  }

  ns <- asNamespace(pkg)
  store <- .get_pkg_store(pkg)

  for (v in verbs) {
    if (exists(v, envir = ns, inherits = FALSE)) {
      current <- get(v, envir = ns)
      # Skip if already wrapped
      if (is_fun_tracked(current)) {
        next
      }
      # Save original only once
      if (!exists(v, envir = store, inherits = FALSE)) {
        assign(v, current, envir = store)
      }
      wrapped <- .build_data_tracking_wrapper(
        current,
        label = paste0(pkg, "::", v),
        data_arg = data_arg,
        what = what,
        show_time = show_time,
        format = format,
        patch_exports = patch_exports,
        pkg = pkg,
        verb = v,
        ns = ns
      )

      # Try to assign in namespace, skip if binding is locked
      tryCatch(
        {
          assignInNamespace(v, wrapped, ns = pkg)
        },
        error = function(e) {
          if (grepl("locked binding", e$message)) {
            # Skip locked bindings silently
            return(NULL)
          } else {
            # Re-throw other errors
            stop(e)
          }
        }
      )
    }
  }
  invisible(TRUE)
}