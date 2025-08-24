# This file provides tidyr-specific row and column tracking functionality

# Default tidyr verbs to track
.tidyr_verbs_default <- c(
  "pivot_longer",
  "pivot_wider",
  "separate",
  "unite",
  "extract",
  "expand",
  "complete",
  "drop_na",
  "fill",
  "replace_na",
  "nest",
  "unnest",
  "gather",
  "spread",
  "separate_rows",
  "crossing",
  "nesting"
)

#' Enable tidyr Data Tracking
#'
#' Enable data tracking for tidyr functions to monitor row and column changes.
#'
#' @param verbs Character vector of tidyr function names to track
#' @param what Character vector specifying what to track: "rows", "cols", or both
#' @param show_time Logical indicating whether to show execution time
#' @param patch_exports Logical indicating whether to patch exported functions
#' @param format Character string: "full" or "short" format
#' @return Invisible TRUE on success
#' @export
#' @examples
#' dftrack_tidyr_on()
#' dftrack_tidyr_on(format = "full", show_time = TRUE)
dftrack_tidyr_on <- function(
  verbs = .tidyr_verbs_default,
  what = c("rows", "cols"),
  show_time = FALSE,
  patch_exports = TRUE,
  format = c("full", "short")
) {
  enable_pkg_data_tracking(
    pkg = "tidyr",
    verbs = verbs,
    what = what,
    show_time = show_time,
    patch_exports = patch_exports,
    data_arg = 1,
    format = format
  )
}

#' Disable tidyr Data Tracking
#'
#' Disable data tracking for tidyr functions and restore original functions.
#'
#' @param patch_exports Logical indicating whether to patch exported functions
#' @param verbs Character vector of function names to restore. If NULL, all tracked functions are restored
#' @return Invisible TRUE on success
#' @export
#' @examples
#' dftrack_tidyr_off()
dftrack_tidyr_off <- function(patch_exports = TRUE, verbs = NULL) {
  disable_pkg_data_tracking(
    pkg = "tidyr",
    verbs = verbs,
    patch_exports = patch_exports
  )
}
