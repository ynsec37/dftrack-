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
    # browser()
    start_rows <- NROW(data)
    start_cols <- NCOL(data)
    n <- sys.nframe()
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
        browser()
        print( format(Sys.time(),"%Y-%m-%dT%H:%M:%OS6"))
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