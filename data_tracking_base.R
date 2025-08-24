# Data Tracking Base Functions
# This file contains shared utilities for tracking row and column changes in data manipulation functions

# Utility functions for safe dimension checking
safe_nrow <- function(x) {
  if (!is.null(dim(x))) nrow(x) else if (is.data.frame(x)) nrow(x) else NA_integer_
}

safe_ncol <- function(x) {
  if (!is.null(dim(x))) ncol(x) else if (is.data.frame(x)) ncol(x) else NA_integer_
}

# Check if a function is already wrapped for data tracking
is_data_tracked <- function(f) {
  is.function(f) && isTRUE(attr(f, "data_tracking"))
}

# Internal: detect whether a package is attached on the search path
.is_pkg_attached <- function(pkg) {
  paste0("package:", pkg) %in% search()
}

# Internal: storage for originals per package
.tracked_originals <- new.env(parent = emptyenv())
.get_pkg_store <- function(pkg) {
  if (!exists(pkg, envir = .tracked_originals, inherits = FALSE)) {
    assign(pkg, new.env(parent = emptyenv()), envir = .tracked_originals)
  }
  get(pkg, envir = .tracked_originals, inherits = FALSE)
}

# Build a generic wrapper that logs row/col changes and elapsed time
.build_data_tracking_wrapper <- function(fun,
                                         label,
                                         data_arg = 1,
                                         what = c("rows", "cols"),
                                         show_time = TRUE,
                                         format = c("full", "short")) {
  stopifnot(is.function(fun))
  what <- unique(match.arg(what, c("rows", "cols"), several.ok = TRUE))
  format <- match.arg(format)

  wrapper <- function(.data, ...) {
    start_rows <- safe_nrow(.data)
    start_cols <- safe_ncol(.data)

    # Build function call text based on format
    if (format == "short") {
      call_text <- label
    } else {
      # Build complete function call text with arguments
      conds <- substitute(list(...))
      if (length(conds) > 1) {
        args_text <- paste(sapply(seq_along(conds[-1]), function(i) {
          arg <- conds[-1][[i]]
          arg_name <- names(conds[-1])[i]
          arg_text <- paste(deparse(arg), collapse = " ")
          if (!is.null(arg_name) && arg_name != "") {
            paste0(arg_name, " = ", arg_text)
          } else {
            arg_text
          }
        }), collapse = ", ")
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

    end_rows <- safe_nrow(result)
    end_cols <- safe_ncol(result)

    delta_rows <- if (!is.na(start_rows) && !is.na(end_rows)) end_rows - start_rows else NA
    delta_cols <- if (!is.na(start_cols) && !is.na(end_cols)) end_cols - start_cols else NA

    # Display results with complete function call
    if ("rows" %in% what) cat(sprintf("[%s] rows: %s -> %s (%+s)\n", call_text, start_rows, end_rows, delta_rows))
    if ("cols" %in% what) cat(sprintf("[%s] cols: %s -> %s (%+s)\n", call_text, start_cols, end_cols, delta_cols))
    if (show_time) cat(sprintf("[%s] time: %.3fs\n---\n\n", call_text, as.numeric(difftime(t1, t0, units = "secs"))))

    if (!is.null(err)) stop(err)
    result
  }

  attr(wrapper, "data_tracking") <- TRUE
  attr(wrapper, "data_tracking_label") <- label
  wrapper
}

# Generic enabler: works for any package and specified functions
enable_pkg_data_tracking <- function(pkg,
                                     verbs,
                                     what = c("rows", "cols"),
                                     show_time = FALSE,
                                     patch_exports = TRUE,
                                     data_arg = 1,
                                     format = c("full", "short")) {
  stopifnot(is.character(pkg), length(pkg) == 1)
  what <- unique(match.arg(what, c("rows", "cols"), several.ok = TRUE))
  format <- match.arg(format)
  ns <- asNamespace(pkg)
  store <- .get_pkg_store(pkg)

  for (v in verbs) {
    if (exists(v, envir = ns, inherits = FALSE)) {
      current <- get(v, envir = ns)
      # Skip if already wrapped
      if (is_data_tracked(current)) next
      # Save original only once
      if (!exists(v, envir = store, inherits = FALSE)) {
        assign(v, current, envir = store)
      }
      wrapped <- .build_data_tracking_wrapper(current,
        label = paste0(pkg, "::", v), data_arg = data_arg,
        what = what, show_time = show_time, format = format
      )
      assignInNamespace(v, wrapped, ns = pkg)

      if (patch_exports && .is_pkg_attached(pkg)) {
        pkg_env <- as.environment(paste0("package:", pkg))
        if (!is.null(pkg_env) && exists(v, envir = pkg_env, inherits = FALSE)) {
          if (bindingIsLocked(v, pkg_env)) unlockBinding(v, pkg_env)
          assign(v, get(v, envir = ns), envir = pkg_env)
          lockBinding(v, pkg_env)
        }
      }
    }
  }
  invisible(TRUE)
}

# Generic disabler: restores originals for any package
disable_pkg_data_tracking <- function(pkg,
                                      verbs = NULL,
                                      patch_exports = TRUE) {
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
        if (bindingIsLocked(v, pkg_env)) unlockBinding(v, pkg_env)
        assign(v, orig, envir = pkg_env)
        lockBinding(v, pkg_env)
      }
    }
  }

  # Clean up stored originals
  rm(list = verb_list, envir = store)
  if (length(ls(store)) == 0) rm(list = pkg, envir = .tracked_originals)

  invisible(TRUE)
}
