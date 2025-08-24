#' Disable All Tracked Functions
#'
#' Disables data tracking for all functions across all packages that are currently
#' being tracked. This function restores all tracked functions to their original
#' definitions.
#'
#' @param patch_exports Logical indicating whether to patch exported functions (default: TRUE)
#' @return Invisible TRUE on success. Returns a message if no functions are tracked.
#' @export
#' @examples
#' # Enable tracking for some functions first
#' enable_pkg_data_tracking("dplyr", c("filter", "mutate"))
#' enable_pkg_data_tracking("tidyr", c("pivot_longer", "pivot_wider"))
#'
#' # Show currently tracked functions
#' show_tracked_functions()
#'
#' # Disable all tracked functions
#' disable_tracked_functions()
#'
#' # Verify no functions are tracked
#' show_tracked_functions()
disable_tracked_functions <- function(patch_exports = TRUE) {
  tracked_pkgs <- ls(.tracked_originals)

  if (length(tracked_pkgs) == 0) {
    cat("No functions are currently being tracked.\n")
    return(invisible(TRUE))
  }

  # Count total functions before disabling
  total_functions <- 0
  for (pkg in tracked_pkgs) {
    store <- .get_pkg_store(pkg)
    total_functions <- total_functions + length(ls(store))
  }

  cat(sprintf(
    "Disabling tracking for %d functions across %d packages...\n",
    total_functions,
    length(tracked_pkgs)
  ))

  # Disable tracking for each package
  for (pkg in tracked_pkgs) {
    store <- .get_pkg_store(pkg)
    tracked_funcs <- ls(store)

    if (length(tracked_funcs) > 0) {
      cat(sprintf(
        "  Package %s: %s\n",
        pkg,
        paste(tracked_funcs, collapse = ", ")
      ))
      disable_pkg_data_tracking(
        pkg,
        verbs = NULL,
        patch_exports = patch_exports
      )
    }
  }

  cat("All tracked functions have been disabled.\n")
  invisible(TRUE)
}