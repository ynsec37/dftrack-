# This file provides dplyr-specific row and column tracking functionality

# Default dplyr verbs to track
.dplyr_verbs_default <- c(
  "filter",
  "select",
  "mutate",
  "arrange",
  "distinct",
  "slice",
  "summarise",
  "summarize",
  "group_by",
  "ungroup",
  "sample_n",
  "sample_frac",
  "rename",
  "relocate",
  "inner_join",
  "left_join",
  "right_join",
  "full_join",
  "semi_join",
  "anti_join",
  "bind_rows",
  "bind_cols"
)

#' Enable dplyr Data Tracking
#'
#' Enable data tracking for dplyr functions to monitor row and column changes.
#'
#' @param verbs Character vector of dplyr function names to track
#' @param what Character vector specifying what to track: "rows", "cols", or both
#' @param show_time Logical indicating whether to show execution time
#' @param patch_exports Logical indicating whether to patch exported functions
#' @param format Character string: "full" or "short" format
#' @return Invisible TRUE on success
#' @export
#' @examples
#' dftrack_dplyr_on()
#' dftrack_dplyr_on(format = "full", show_time = TRUE)
dftrack_dplyr_on <- function(
  verbs = .dplyr_verbs_default,
  what = c("rows", "cols"),
  show_time = FALSE,
  patch_exports = TRUE,
  format = c("full", "short")
) {
  enable_pkg_data_tracking(
    pkg = "dplyr",
    verbs = verbs,
    what = what,
    show_time = show_time,
    patch_exports = patch_exports,
    data_arg = 1,
    format = format
  )
}

#' Disable dplyr Data Tracking
#'
#' Disable data tracking for dplyr functions and restore original functions.
#'
#' @param patch_exports Logical indicating whether to patch exported functions
#' @param verbs Character vector of function names to restore. If NULL, all tracked functions are restored
#' @return Invisible TRUE on success
#' @export
#' @examples
#' dftrack_dplyr_off()
dftrack_dplyr_off <- function(patch_exports = TRUE, verbs = NULL) {
  disable_pkg_data_tracking(
    pkg = "dplyr",
    verbs = verbs,
    patch_exports = patch_exports
  )
}
