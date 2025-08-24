# This file provides tidyr-specific row and column tracking functionality

# Load base tracking functions
source("data_tracking_base.R")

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

# Enable tidyr data tracking
enable_tidyr_data_tracking <- function(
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

# Disable tidyr data tracking
disable_tidyr_data_tracking <- function(patch_exports = TRUE, verbs = NULL) {
  disable_pkg_data_tracking(
    pkg = "tidyr",
    verbs = verbs,
    patch_exports = patch_exports
  )
}

# Test examples (only run in interactive mode)
if (interactive()) {
  # Example 1: Basic tidyr operations with tracking
  cat("\n=== tidyr Row Tracking Test Examples ===\n")

  # Enable tracking
  enable_tidyr_data_tracking(what = c("rows", "cols"))

  cat("\nTest 1: Pivot operations\n")
  result1 <- mtcars |>
    tidyr::pivot_longer(
      cols = c(mpg, cyl, disp),
      names_to = "metric",
      values_to = "value"
    ) |>
    tidyr::pivot_wider(
      names_from = metric,
      values_from = value
    )

  print(head(result1, 3))

  cat("\nTest 2: Separate and unite operations\n")
  test_data <- data.frame(
    id = 1:3,
    combined = c("A_1", "B_2", "C_3")
  )

  result2 <- test_data |>
    tidyr::separate(combined, into = c("letter", "number"), sep = "_") |>
    tidyr::unite("new_combined", letter, number, sep = "-")

  print(result2)

  cat("\nTest 3: Missing data operations\n")
  messy_data <- data.frame(
    x = c(1, 2, NA, 4),
    y = c(NA, "b", "c", "d"),
    z = c("p", "q", "r", NA)
  )

  result3 <- messy_data |>
    tidyr::drop_na() |>
    tidyr::complete(x = 1:4)

  print(result3)

  # Disable tracking
  disable_tidyr_data_tracking()

  cat("\n=== tidyr tracking disabled ===\n")

  # Test without tracking
  result4 <- mtcars |>
    tidyr::pivot_longer(
      cols = c(hp, wt),
      names_to = "measure",
      values_to = "value"
    )

  print(head(result4, 3))

  library(tidyr)
  enable_tidyr_data_tracking()
  result5 <- mtcars[1:3, 1:3] |>
    pivot_longer(cols = -mpg, names_to = "var", values_to = "val")
  print(head(result5, 3))
}
