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