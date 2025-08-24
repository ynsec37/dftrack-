#' Show All Tracked Functions
#'
#' Displays all functions that are currently being tracked for data changes,
#' organized by package.
#'
#' @return A named list where names are package names and values are character vectors
#'   of tracked function names. If no functions are tracked, returns an empty list.
#' @export
#' @examples
#' # Enable tracking for some functions first
#' enable_pkg_data_tracking("dplyr", c("filter", "mutate"))
#'
#' # Show all tracked functions
#' show_tracked_functions()
#'
#' # Disable tracking
#' disable_pkg_data_tracking("dplyr")
show_tracked_functions <- function() {
  tracked_pkgs <- ls(.tracked_originals)

  if (length(tracked_pkgs) == 0) {
    cat("No functions are currently being tracked.\n")
    return(invisible(list()))
  }

  result <- list()

  for (pkg in tracked_pkgs) {
    store <- .get_pkg_store(pkg)
    tracked_funcs <- ls(store)

    if (length(tracked_funcs) > 0) {
      result[[pkg]] <- sort(tracked_funcs)
      cat(sprintf("Package: %s\n", pkg))
      cat(sprintf(
        "  Tracked functions: %s\n",
        paste(tracked_funcs, collapse = ", ")
      ))
      cat("\n")
    }
  }

  if (length(result) == 0) {
    cat("No functions are currently being tracked.\n")
    return(invisible(list()))
  }

  invisible(result)
}