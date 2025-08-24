# Data Tracking Functions - Standalone Version
# This file contains all data tracking functions merged from individual files
# Generated automatically - do not edit manually

# Generated on: 2025-08-24 19:57:01.266189

# ===== Functions from utils.R =====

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


# ===== Functions from build_data_tracking_wrapper.R =====

#' Build Data Tracking Wrapper
#'
#' Creates a wrapper function that tracks row and column changes for data manipulation functions.
#'
#' @param fun The original function to wrap
#' @param label Character string label for the function (e.g., "dplyr::filter")
#' @param data_arg Integer position of the data argument (default: 1)
#' @param what Character vector specifying what to track: "rows", "cols", or both
#' @param show_time Logical indicating whether to show execution time
#' @param format Character string: "full" (show arguments) or "short" (function name only)
#' @param patch_exports Logical indicating whether to patch exported functions (default: TRUE)
#' @param pkg Character string of package name (required when patch_exports = TRUE)
#' @param verb Character string of function name (required when patch_exports = TRUE)
#' @param ns Namespace environment (required when patch_exports = TRUE)
#' @return A wrapped function with data tracking capabilities
#' @keywords internal
.build_data_tracking_wrapper <- function(
  fun,
  label,
  data_arg = 1,
  what = c("rows", "cols"),
  show_time = TRUE,
  format = c("full", "short"),
  patch_exports = TRUE,
  pkg = NULL,
  verb = NULL,
  ns = NULL
) {
  fun <- match.fun(fun)

  what <- unique(match.arg(what, c("rows", "cols"), several.ok = TRUE))
  format <- match.arg(format)

  wrapper <- function(...) {
    args = match.call(sys.function(), expand.dots = FALSE)$...
    data_expr <- args[[data_arg]]
    data <- eval.parent(substitute(data_expr))

    start_rows <- NROW(data)
    start_cols <- NCOL(data)

    # Build function call text based on format
    if (format == "short") {
      call_text <- label
    } else {
      # Build complete function call text (including arguments)
      # Use match.call to avoid re-evaluation issues
      call_obj <- match.call()
      if (length(call_obj) > 1) {
        args_text <- paste(
          sapply(seq_along(call_obj[-1]), function(i) {
            arg <- call_obj[-1][[i]]
            arg_name <- names(call_obj[-1])[i]
            arg_text <- paste(deparse(arg, width.cutoff = 500), collapse = " ")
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
        fun(...)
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

  # Handle patch_exports functionality
  if (patch_exports && !is.null(pkg) && !is.null(verb) && !is.null(ns)) {
    if (.is_pkg_attached(pkg)) {
      pkg_env <- as.environment(paste0("package:", pkg))
      if (
        !is.null(pkg_env) && exists(verb, envir = pkg_env, inherits = FALSE)
      ) {
        if (bindingIsLocked(verb, pkg_env)) {
          unlockBinding(verb, pkg_env)
        }
        assign(verb, wrapper, envir = pkg_env)
        lockBinding(verb, pkg_env)
      }
    }
  }

  wrapper
}


# ===== Functions from discover_data_functions.R =====

#' Discover Package Functions with Data Arguments
#'
#' Discovers exported functions from a package that have specified data argument names
#' as their first parameter, suitable for data tracking.
#'
#' @param pkg Character string of package name (e.g., "dplyr", "tidyr")
#' @param include_patterns Character vector of regex patterns to include function names (optional)
#' @param exclude_patterns Character vector of regex patterns to exclude function names (optional)
#' @param data_arg_names Character vector of argument names to check for (default: c("data", "dataset", ".data"))
#' @return Character vector of function names that have specified data arguments as first parameter
#' @export
#' @examples
#' # Discover all dplyr functions with data as first argument
#' discover_data_functions("dplyr")
#'
#' # Discover with custom patterns
#' discover_data_functions("dplyr", include_patterns = c("^filter", "^mutate"))
#'
#' # Discover with custom data argument names
#' discover_data_functions("dplyr", data_arg_names = c("data", "x"))
discover_data_functions <- function(
  pkg,
  include_patterns = NULL,
  exclude_patterns = "_$",
  data_arg_names = c("data", "dataset", ".data")
) {
  stopifnot(is.character(pkg), length(pkg) == 1)

  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop(sprintf("Package '%s' is not installed.", pkg))
  }

  # Get all exported functions from the package
  ns <- asNamespace(pkg)
  exported_names <- getNamespaceExports(ns)

  # Filter to only functions
  functions_only <- character(0)
  for (name in exported_names) {
    if (exists(name, envir = ns, inherits = FALSE)) {
      obj <- get(name, envir = ns, inherits = FALSE)
      if (is.function(obj)) {
        functions_only <- c(functions_only, name)
      }
    }
  }

  # Apply include patterns if specified
  if (!is.null(include_patterns)) {
    included <- character(0)
    for (pattern in include_patterns) {
      included <- c(included, grep(pattern, functions_only, value = TRUE))
    }
    functions_only <- unique(included)
  }

  # Apply exclude patterns if specified
  if (!is.null(exclude_patterns)) {
    for (pattern in exclude_patterns) {
      functions_only <- grep(
        pattern,
        functions_only,
        value = TRUE,
        invert = TRUE
      )
    }
  }

  # Check which functions have 'data' or 'dataset' as first parameter
  data_functions <- character(0)

  for (func_name in functions_only) {
    tryCatch(
      {
        func <- get(func_name, envir = ns, inherits = FALSE)
        if (is.function(func)) {
          # Get function arguments
          args <- formals(func)
          if (length(args) > 0) {
            first_arg_name <- names(args)[1]
            # Check if first argument matches specified data argument names (case insensitive)
            if (
              !is.null(first_arg_name) &&
                tolower(first_arg_name) %in% tolower(data_arg_names)
            ) {
              data_functions <- c(data_functions, func_name)
            }
          }
        }
      },
      error = function(e) {
        # Skip functions that can't be inspected
      }
    )
  }

  return(sort(unique(data_functions)))
}


# ===== Functions from enable_pkg_data_tracking.R =====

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


# ===== Functions from disable_pkg_data_tracking.R =====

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


# ===== Functions from show_tracked_functions.R =====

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


# ===== Functions from disable_tracked_functions.R =====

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


# ===== Functions from dftrack_admiral.R =====

# Track Admiral Functions
# This file provides data tracking functionality for admiral package functions

# Default admiral verbs to track
# These are the most commonly used admiral functions for ADaM dataset creation
default_admiral_verbs <- c(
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

  # Higher order functions
  "call_derivation",
  "restrict_derivation",
  "slice_derivation"
)

#' Enable Admiral Data Tracking
#'
#' This function enables data tracking for admiral package functions.
#' It wraps the specified admiral functions to log row/column changes
#' and execution time for each function call.
#'
#' @param verbs Character vector of admiral function names to track.
#'              Defaults to common admiral derivation functions.
#' @param what Character vector specifying what to track ("rows", "cols", or both).
#' @param show_time Logical indicating whether to show timing information.
#' @param patch_exports Logical indicating whether to patch exported functions.
#' @param data_arg Integer specifying which argument contains the data.
#' @param format Character string specifying output format ("full" or "short").
#'
#' @return Invisible NULL. Function is called for side effects.
#'
#' @examples
#' \dontrun{
#' # Enable tracking for default admiral functions
#' dftrack_admiral_on()
#'
#' # Enable tracking for specific admiral functions
#' dftrack_admiral_on(
#'   verbs = c("derive_vars_merged", "derive_param_computed"),
#'   condition_text = "Custom admiral tracking"
#' )
#'
#' # Example usage with admiral functions
#' library(admiral)
#' library(dplyr)
#'
#' # Create sample data
#' adsl <- data.frame(
#'   USUBJID = c("001", "002", "003"),
#'   STUDYID = c("STUDY1", "STUDY1", "STUDY1"),
#'   TRT01A = c("Treatment A", "Treatment B", "Treatment A")
#' )
#'
#' vs <- data.frame(
#'   USUBJID = c("001", "001", "002", "002", "003", "003"),
#'   STUDYID = c("STUDY1", "STUDY1", "STUDY1", "STUDY1", "STUDY1", "STUDY1"),
#'   VSTESTCD = c("SYSBP", "DIABP", "SYSBP", "DIABP", "SYSBP", "DIABP"),
#'   VSSTRESN = c(120, 80, 130, 85, 125, 82),
#'   VISIT = c("Week 1", "Week 1", "Week 1", "Week 1", "Week 1", "Week 1")
#' )
#'
#' # This will now be tracked
#' advs <- vs %>%
#'   derive_vars_merged(
#'     dataset_add = adsl,
#'     by_vars = exprs(STUDYID, USUBJID),
#'     new_vars = exprs(TRT01A)
#'   )
#' }
#' @export
dftrack_admiral_on <- function(
  verbs = default_admiral_verbs,
  what = c("rows", "cols"),
  show_time = FALSE,
  patch_exports = TRUE,
  data_arg = 1,
  format = c("full", "short")
) {
  enable_pkg_data_tracking(
    pkg = "admiral",
    verbs = verbs,
    what = what,
    show_time = show_time,
    patch_exports = patch_exports,
    data_arg = data_arg,
    format = format
  )
}

#' Disable Admiral Data Tracking
#'
#' This function disables data tracking for admiral package functions
#' by restoring the original function definitions.
#'
#' @param verbs Character vector of admiral function names to restore.
#'              If NULL (default), all previously tracked functions are restored.
#' @param patch_exports Logical indicating whether to patch exported functions.
#'
#' @return Invisible NULL. Function is called for side effects.
#'
#' @examples
#' \dontrun{
#' # Disable tracking for all admiral functions
#' dftrack_admiral_off()
#'
#' # Disable tracking for specific admiral functions
#' dftrack_admiral_off(
#'   verbs = c("derive_vars_merged", "derive_param_computed")
#' )
#' }
#' @export
dftrack_admiral_off <- function(verbs = NULL, patch_exports = TRUE) {
  disable_pkg_data_tracking(
    pkg = "admiral",
    verbs = verbs,
    patch_exports = patch_exports
  )
}


# ===== Functions from dftrack_dplyr.R =====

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


# ===== Functions from dftrack_tidyr.R =====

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


