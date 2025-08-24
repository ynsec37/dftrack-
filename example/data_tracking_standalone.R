# =============================================================================
# DATA TRACKING STANDALONE SCRIPT
# =============================================================================
#
# This is a standalone R script that provides data tracking functionality
# for dplyr, tidyr, and admiral package functions.
# No package installation required - just source this file to use.
#
# Features:
# - Track row and column changes before/after function execution
# - Optional execution time display
# - Support for full format (show function arguments) and short format
# - Support for common functions from dplyr, tidyr, and admiral packages
#
# Usage:
#   source("data_tracking_standalone.R")
#   enable_all_data_tracking()  # Enable tracking for all packages
#   # Or enable individually:
#   enable_dplyr_data_tracking()
#   enable_tidyr_data_tracking()
#   enable_admiral_data_tracking()
#
# =============================================================================

# =============================================================================
# BASE DATA TRACKING FUNCTIONS
# =============================================================================

#' Check if function is already wrapped for data tracking
is_fun_tracked <- function(f) {
  is.function(f) && isTRUE(attr(f, "data_tracking"))
}

#' Internal function: detect whether a package is attached to search path
.is_pkg_attached <- function(pkg) {
  paste0("package:", pkg) %in% search()
}

#' Internal storage: store original functions by package
.tracked_originals <- new.env(parent = emptyenv())

#' Get package storage environment
.get_pkg_store <- function(pkg) {
  if (!exists(pkg, envir = .tracked_originals, inherits = FALSE)) {
    assign(pkg, new.env(parent = emptyenv()), envir = .tracked_originals)
  }
  get(pkg, envir = .tracked_originals, inherits = FALSE)
}

#' Build data tracking wrapper
.build_data_tracking_wrapper <- function(
  fun,
  label,
  data_arg = 1,
  what = c("rows", "cols"),
  show_time = TRUE,
  format = c("full", "short")
) {
  stopifnot(is.function(fun))
  what <- unique(match.arg(what, c("rows", "cols"), several.ok = TRUE))
  format <- match.arg(format)

  wrapper <- function(.data, ...) {
    start_rows <- NROW(.data)
    start_cols <- NCOL(.data)

    # Build function call text based on format
    if (format == "short") {
      call_text <- label
    } else {
      # Build complete function call text (including arguments)
      conds <- substitute(list(...))
      if (length(conds) > 1) {
        args_text <- paste(
          sapply(seq_along(conds[-1]), function(i) {
            arg <- conds[-1][[i]]
            arg_name <- names(conds[-1])[i]
            arg_text <- paste(deparse(arg), collapse = " ")
            if (!is.null(arg_name) && arg_name != "") {
              paste0(arg_name, " = ", arg_text)
            } else {
              arg_text
            }
          }),
          collapse = ", "
        )
        call_text <- paste0(label, "(", args_text, ")")
      } else {
        call_text <- paste0(label, "()")
      }
    }

    t0 <- Sys.time()
    err <- NULL
    result <- tryCatch(
      {
        fun(.data, ...)
      },
      error = function(e) {
        err <<- e
        cat(sprintf("[%s] ERROR: %s\n", call_text, e$message))
        NULL
      }
    )
    t1 <- Sys.time()

    end_rows <- NROW(result)
    end_cols <- NCOL(result)

    delta_rows <- if (!is.na(start_rows) && !is.na(end_rows)) {
      end_rows - start_rows
    } else {
      NA
    }
    delta_cols <- if (!is.na(start_cols) && !is.na(end_cols)) {
      end_cols - start_cols
    } else {
      NA
    }

    # Display results
    if ("rows" %in% what) {
      cat(sprintf(
        "[%s] rows: %s -> %s (%+s)\n",
        call_text,
        start_rows,
        end_rows,
        delta_rows
      ))
    }
    if ("cols" %in% what) {
      cat(sprintf(
        "[%s] cols: %s -> %s (%+s)\n",
        call_text,
        start_cols,
        end_cols,
        delta_cols
      ))
    }
    if (show_time) {
      cat(sprintf(
        "[%s] time: %.3fs\n---\n\n",
        call_text,
        as.numeric(difftime(t1, t0, units = "secs"))
      ))
    } else {
      # Add blank line between different function calls when not showing time
      cat("\n")
    }

    if (!is.null(err)) {
      stop(err)
    }
    result
  }

  attr(wrapper, "data_tracking") <- TRUE
  attr(wrapper, "data_tracking_label") <- label
  wrapper
}

#' Generic enabler: applicable to any package and specified functions
enable_pkg_data_tracking <- function(
  pkg,
  verbs,
  what = c("rows", "cols"),
  show_time = FALSE,
  patch_exports = TRUE,
  data_arg = 1,
  format = c("full", "short")
) {
  stopifnot(is.character(pkg), length(pkg) == 1)
  what <- unique(match.arg(what, c("rows", "cols"), several.ok = TRUE))
  format <- match.arg(format)

  # Check if package is loaded
  if (!requireNamespace(pkg, quietly = TRUE)) {
    warning(sprintf(
      "Package '%s' is not available. Please install it first.",
      pkg
    ))
    return(invisible(FALSE))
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
      # Save original function only once
      if (!exists(v, envir = store, inherits = FALSE)) {
        assign(v, current, envir = store)
      }
      wrapped <- .build_data_tracking_wrapper(
        current,
        label = paste0(pkg, "::", v),
        data_arg = data_arg,
        what = what,
        show_time = show_time,
        format = format
      )

      # Use utils::assignInNamespace
      utils::assignInNamespace(v, wrapped, ns = pkg)

      if (patch_exports && .is_pkg_attached(pkg)) {
        pkg_env <- as.environment(paste0("package:", pkg))
        if (!is.null(pkg_env) && exists(v, envir = pkg_env, inherits = FALSE)) {
          if (bindingIsLocked(v, pkg_env)) {
            unlockBinding(v, pkg_env)
          }
          assign(v, get(v, envir = ns), envir = pkg_env)
          lockBinding(v, pkg_env)
        }
      }
    }
  }
  invisible(TRUE)
}

#' Generic disabler: restore original functions for any package
disable_pkg_data_tracking <- function(pkg, verbs = NULL, patch_exports = TRUE) {
  stopifnot(is.character(pkg), length(pkg) == 1)

  if (!requireNamespace(pkg, quietly = TRUE)) {
    return(invisible(TRUE))
  }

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
    try(utils::assignInNamespace(v, orig, ns = pkg), silent = TRUE)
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

  # Clean up stored original functions
  rm(list = verb_list, envir = store)
  if (length(ls(store)) == 0) {
    rm(list = pkg, envir = .tracked_originals)
  }

  invisible(TRUE)
}

# =============================================================================
# DPLYR FUNCTION TRACKING
# =============================================================================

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

#' Enable dplyr data tracking
#'
#' @param verbs Vector of dplyr functions to track, defaults to common functions
#' @param what Tracking content: "rows" (row count), "cols" (column count), or both
#' @param show_time Whether to display function execution time
#' @param patch_exports Whether to patch exported functions of attached packages
#' @param format Output format: "full" (complete) or "short" (brief)
#' @return No return value (invisibly returns TRUE)
#' @export
#'
#' @examples
#' enable_dplyr_data_tracking()
#' enable_dplyr_data_tracking(what = "rows", show_time = TRUE)
enable_dplyr_data_tracking <- function(
  verbs = .dplyr_verbs_default,
  what = c("rows", "cols"),
  show_time = FALSE,
  patch_exports = TRUE,
  format = c("full", "short")
) {
  # Check if dplyr package is installed
  if (!rlang::is_installed("dplyr")) {
    stop("Package 'dplyr' is not installed.")
  }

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

#' Disable dplyr data tracking
#'
#' @param patch_exports Whether to patch exported functions of attached packages
#' @param verbs Vector of dplyr functions to disable tracking, defaults to all tracked functions
#' @return No return value (invisibly returns TRUE)
#' @export
#'
#' @examples
#' disable_dplyr_data_tracking()
disable_dplyr_data_tracking <- function(patch_exports = TRUE, verbs = NULL) {
  disable_pkg_data_tracking(
    pkg = "dplyr",
    verbs = verbs,
    patch_exports = patch_exports
  )
}

# =============================================================================
# TIDYR FUNCTION TRACKING
# =============================================================================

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

#' Enable tidyr data tracking
#'
#' @param verbs Vector of tidyr functions to track, defaults to common functions
#' @param what Tracking content: "rows" (row count), "cols" (column count), or both
#' @param show_time Whether to display function execution time
#' @param patch_exports Whether to patch exported functions of attached packages
#' @param format Output format: "full" (complete) or "short" (brief)
#' @return No return value (invisibly returns TRUE)
#' @export
#'
#' @examples
#' enable_tidyr_data_tracking()
#' enable_tidyr_data_tracking(what = "cols", format = "short")
enable_tidyr_data_tracking <- function(
  verbs = .tidyr_verbs_default,
  what = c("rows", "cols"),
  show_time = FALSE,
  patch_exports = TRUE,
  format = c("full", "short")
) {
  # Check if tidyr package is installed
  if (!rlang::is_installed("tidyr")) {
    stop("Package 'tidyr' is not installed. ")
  }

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

#' Disable tidyr data tracking
#'
#' @param patch_exports Whether to patch exported functions of attached packages
#' @param verbs Vector of tidyr functions to disable tracking, defaults to all tracked functions
#' @return No return value (invisibly returns TRUE)
#' @export
#'
#' @examples
#' disable_tidyr_data_tracking()
disable_tidyr_data_tracking <- function(patch_exports = TRUE, verbs = NULL) {
  disable_pkg_data_tracking(
    pkg = "tidyr",
    verbs = verbs,
    patch_exports = patch_exports
  )
}

# =============================================================================
# ADMIRAL FUNCTION TRACKING
# =============================================================================

# Default admiral verbs to track
.admiral_verbs_default <- c(
  # Variable derivation functions
  "derive_vars_merged",
  "derive_vars_joined",
  "derive_vars_transposed",
  "derive_vars_dt",
  "derive_vars_dtm",
  "derive_vars_computed",
  "derive_vars_cat",
  "derive_vars_merged_lookup",
  "derive_vars_joined_summary",

  # Single variable derivation functions
  "derive_var_extreme_flag",
  "derive_var_joined_exist_flag",
  "derive_var_merged_ef_msrc",
  "derive_var_merged_exist_flag",
  "derive_var_merged_summary",
  "derive_var_obs_number",
  "derive_var_relative_flag",
  "derive_var_trtdurd",
  "derive_var_base",

  # Parameter derivation functions
  "derive_param_computed",
  "derive_param_bmi",
  "derive_param_map",
  "derive_param_qtc",
  "derive_param_rr",
  "derive_param_exist_flag",
  "derive_param_framingham",

  # Record derivation functions
  "derive_basetype_records",
  "derive_summary_records",
  "derive_extreme_records",
  "derive_locf_records",

  # Higher-order functions
  "call_derivation",
  "restrict_derivation",
  "slice_derivation",

  # Utility functions
  "convert_blanks_to_na",
  "convert_dtc_to_dt",
  "convert_dtc_to_dtm",
  "impute_dtc"
)

#' Enable admiral data tracking
#'
#' @param verbs Vector of admiral functions to track, defaults to common functions
#' @param what Tracking content: "rows" (row count), "cols" (column count), or both
#' @param show_time Whether to display function execution time
#' @param patch_exports Whether to patch exported functions of attached packages
#' @param format Output format: "full" (complete) or "short" (brief)
#' @return No return value (invisibly returns TRUE)
#' @export
#'
#' @examples
#' enable_admiral_data_tracking()
#' enable_admiral_data_tracking(what = "rows", show_time = TRUE)
enable_admiral_data_tracking <- function(
  verbs = .admiral_verbs_default,
  what = c("rows", "cols"),
  show_time = FALSE,
  patch_exports = TRUE,
  format = c("full", "short")
) {
  # Check if admiral package is installed
  if (!rlang::is_installed("admiral")) {
    stop("Package 'admiral' is not installed.")
  }

  enable_pkg_data_tracking(
    pkg = "admiral",
    verbs = verbs,
    what = what,
    show_time = show_time,
    patch_exports = patch_exports,
    data_arg = 1,
    format = format
  )
}

#' Disable admiral data tracking
#'
#' @param patch_exports Whether to patch exported functions of attached packages
#' @param verbs Vector of admiral functions to disable tracking, defaults to all tracked functions
#' @return No return value (invisibly returns TRUE)
#' @export
#'
#' @examples
#' disable_admiral_data_tracking()
disable_admiral_data_tracking <- function(patch_exports = TRUE, verbs = NULL) {
  disable_pkg_data_tracking(
    pkg = "admiral",
    verbs = verbs,
    patch_exports = patch_exports
  )
}

# =============================================================================
# CONVENIENCE FUNCTIONS
# =============================================================================

#' Enable data tracking for all packages
#'
#' Simultaneously enables data tracking functionality for dplyr, tidyr, and admiral.
#'
#' @param what Character vector specifying tracking content: "rows", "cols", or both
#' @param show_time Logical value, whether to display execution time
#' @param patch_exports Logical value, whether to patch exported functions
#' @param format Character string: "full" (complete format) or "short" (brief format)
#' @return Invisibly returns TRUE on success
#' @examples
#' enable_all_data_tracking()
#' enable_all_data_tracking(format = "full", show_time = TRUE)
enable_all_data_tracking <- function(
  what = c("rows", "cols"),
  show_time = FALSE,
  patch_exports = TRUE,
  format = c("full", "short")
) {
  cat("Enabling data tracking functionality...\n")

  # Enable dplyr tracking
  if (requireNamespace("dplyr", quietly = TRUE)) {
    cat("- Enabling dplyr data tracking\n")
    enable_dplyr_data_tracking(
      what = what,
      show_time = show_time,
      patch_exports = patch_exports,
      format = format
    )
  } else {
    cat("- dplyr package not installed, skipping\n")
  }

  # Enable tidyr tracking
  if (requireNamespace("tidyr", quietly = TRUE)) {
    cat("- Enabling tidyr data tracking\n")
    enable_tidyr_data_tracking(
      what = what,
      show_time = show_time,
      patch_exports = patch_exports,
      format = format
    )
  } else {
    cat("- tidyr package not installed, skipping\n")
  }

  # Enable admiral tracking
  if (requireNamespace("admiral", quietly = TRUE)) {
    cat("- Enabling admiral data tracking\n")
    enable_admiral_data_tracking(
      what = what,
      show_time = show_time,
      patch_exports = patch_exports,
      format = format
    )
  } else {
    cat("- admiral package not installed, skipping\n")
  }

  cat("Data tracking functionality enabled!\n")
  invisible(TRUE)
}

#' Disable data tracking for all packages
#'
#' Simultaneously disables data tracking functionality for dplyr, tidyr, and admiral.
#'
#' @param patch_exports Logical value, whether to patch exported functions
#' @return Invisibly returns TRUE on success
#' @examples
#' disable_all_data_tracking()
disable_all_data_tracking <- function(patch_exports = TRUE) {
  cat("Disabling data tracking functionality...\n")

  cat("- Disabling dplyr data tracking\n")
  disable_dplyr_data_tracking(patch_exports = patch_exports)

  cat("- Disabling tidyr data tracking\n")
  disable_tidyr_data_tracking(patch_exports = patch_exports)

  cat("- Disabling admiral data tracking\n")
  disable_admiral_data_tracking(patch_exports = patch_exports)

  cat("Data tracking functionality disabled!\n")
  invisible(TRUE)
}

#' Enable dplyr and tidyr data tracking (compatibility function)
enable_dplyr_tidyr_tracking <- function(
  what = c("rows", "cols"),
  show_time = FALSE,
  patch_exports = TRUE,
  format = c("full", "short")
) {
  cat("Enabling dplyr and tidyr data tracking...\n")
  enable_dplyr_data_tracking(
    what = what,
    show_time = show_time,
    patch_exports = patch_exports,
    format = format
  )
  enable_tidyr_data_tracking(
    what = what,
    show_time = show_time,
    patch_exports = patch_exports,
    format = format
  )
  cat("dplyr and tidyr data tracking enabled!\n")
  invisible(TRUE)
}

#' Disable dplyr and tidyr data tracking (compatibility function)
disable_dplyr_tidyr_tracking <- function(patch_exports = TRUE) {
  cat("Disabling dplyr and tidyr data tracking...\n")
  disable_dplyr_data_tracking(patch_exports = patch_exports)
  disable_tidyr_data_tracking(patch_exports = patch_exports)
  cat("dplyr and tidyr data tracking disabled!\n")
  invisible(TRUE)
}

# =============================================================================
# USAGE EXAMPLES AND INFORMATION
# =============================================================================

if (interactive()) {
  cat("\n=== Data Tracking Standalone Script ===\n")
  cat(
    "This script provides data tracking functionality for dplyr, tidyr, and admiral packages.\n\n"
  )
  cat("Quick start:\n")
  cat("  # Enable tracking for all packages:\n")
  cat("  enable_all_data_tracking()\n\n")
  cat("  # Enable full format (show function arguments):\n")
  cat("  enable_all_data_tracking(format = 'full')\n\n")
  cat("  # Enable only dplyr tracking:\n")
  cat("  enable_dplyr_data_tracking()\n\n")
  cat("  # Enable only tidyr tracking:\n")
  cat("  enable_tidyr_data_tracking()\n\n")
  cat("  # Enable only admiral tracking:\n")
  cat("  enable_admiral_data_tracking()\n\n")
  cat("  # Disable all tracking:\n")
  cat("  disable_all_data_tracking()\n\n")
  cat("Available formats:\n")
  cat("  - 'short': [pkg::function] (default)\n")
  cat("  - 'full': [pkg::function(arguments)]\n\n")
  cat("Available tracking options:\n")
  cat("  - what: c('rows', 'cols') - tracking content\n")
  cat("  - show_time: FALSE - show execution time\n")
  cat("  - patch_exports: TRUE - patch attached packages\n\n")
  cat("Usage example:\n")
  cat("  library(dplyr)\n")
  cat("  enable_dplyr_data_tracking()\n")
  cat("  mtcars %>% filter(mpg > 20) %>% select(mpg, cyl)\n\n")
  cat("Data tracking standalone script loaded!\n")
}
