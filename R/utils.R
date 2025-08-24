#' Check if Function is Data Tracked
#'
#' Determines whether a function has already been wrapped for data tracking.
#'
#' @param f A function object to check
#' @return Logical value indicating if the function is already wrapped for tracking
#' @export
#' @examples
#' is_fun_tracked(dplyr::filter)  # FALSE (before wrapping)
#' # After enabling tracking:
#' # is_fun_tracked(dplyr::filter)  # TRUE
is_fun_tracked <- function(f) {
  is.function(f) && isTRUE(attr(f, "data_tracking"))
}


#' Check if Package is Attached
#'
#' Internal function to detect whether a package is attached on the search path.
#'
#' @param pkg Character string of package name
#' @return Logical value indicating if package is attached
#' @keywords internal
.is_pkg_attached <- function(pkg) {
  paste0("package:", pkg) %in% search()
}

#' Storage for Original Functions
#'
#' Internal environment to store original function definitions before wrapping.
#' @keywords internal
.tracked_originals <- new.env(parent = emptyenv())

#' Get Package Storage Environment
#'
#' Internal function to get or create a storage environment for a specific package.
#'
#' @param pkg Character string of package name
#' @return Environment object for storing original functions
#' @keywords internal
.get_pkg_store <- function(pkg) {
  if (!exists(pkg, envir = .tracked_originals, inherits = FALSE)) {
    assign(pkg, new.env(parent = emptyenv()), envir = .tracked_originals)
  }
  get(pkg, envir = .tracked_originals, inherits = FALSE)
}
