# This file provides dplyr-specific row and column tracking functionality

# Load base tracking functions
source("data_tracking_base.R")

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

# Enable dplyr data tracking
enable_dplyr_data_tracking <- function(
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

# Disable dplyr data tracking
disable_dplyr_data_tracking <- function(patch_exports = TRUE, verbs = NULL) {
  disable_pkg_data_tracking(
    pkg = "dplyr",
    verbs = verbs,
    patch_exports = patch_exports
  )
}

# Test examples (only run in interactive mode)
if (interactive()) {
  # Example 1: Basic dplyr operations with tracking
  cat("\n=== dplyr Row Tracking Test Examples ===\n")

  # Enable tracking
  enable_dplyr_data_tracking(what = c("rows", "cols"))

  cat("\nTest 1: Filter, mutate, and select operations\n")
  result1 <- mtcars |>
    dplyr::filter(mpg > 20, cyl == 4) |>
    dplyr::mutate(ratio = hp / wt, efficiency = mpg / hp) |>
    dplyr::select(mpg, cyl, hp, wt, ratio, efficiency)

  print(head(result1, 3))

  cat("\nTest 2: Grouping and summarizing operations\n")
  result2 <- mtcars |>
    dplyr::group_by(cyl) |>
    dplyr::summarise(
      avg_mpg = mean(mpg),
      avg_hp = mean(hp),
      count = dplyr::n(),
      .groups = "drop"
    )

  print(result2)

  cat("\nTest 3: Join operations\n")
  df1 <- data.frame(id = 1:3, value_a = c(10, 20, 30))
  df2 <- data.frame(id = 2:4, value_b = c("B", "C", "D"))

  result3 <- df1 |>
    dplyr::left_join(df2, by = "id")

  print(result3)

  # Disable tracking
  disable_dplyr_data_tracking()

  cat("\n=== dplyr tracking disabled ===\n")

  # Test without tracking
  result4 <- mtcars |>
    dplyr::filter(mpg > 25) |>
    dplyr::select(mpg, cyl, hp)

  print(head(result4, 3))

  # Libraries were loaded explicitly66
  library(dplyr)
  enable_dplyr_data_tracking()
  result5 <- mtcars |>
    filter(cyl == 4) |>
    select(mpg, hp, wt)

  print(head(result5, 3))
}
