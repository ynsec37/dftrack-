# Test file for data_tracking.R functions

# Test is_fun_tracked function
test_that("is_fun_tracked works correctly", {
  # Test with regular function
  regular_func <- function(x) x + 1
  expect_false(is_fun_tracked(regular_func))

  # Test with tracked function
  tracked_func <- function(x) x + 1
  attr(tracked_func, "data_tracking") <- TRUE
  expect_true(is_fun_tracked(tracked_func))

  # Test with non-function object
  expect_false(is_fun_tracked("not a function"))
  expect_false(is_fun_tracked(123))
})

# Test .is_pkg_attached function
test_that(".is_pkg_attached works correctly", {
  # Test with base package (always attached)
  expect_true(.is_pkg_attached("base"))

  # Test with stats package (usually attached)
  expect_true(.is_pkg_attached("stats"))

  # Test with non-existent package
  expect_false(.is_pkg_attached("nonexistent_package_xyz"))
})

# Test .get_pkg_store function
test_that(".get_pkg_store works correctly", {
  # Test creating store for a package
  store <- .get_pkg_store("test_pkg")
  expect_true(is.environment(store))

  # Test that same package returns same store
  store2 <- .get_pkg_store("test_pkg")
  expect_identical(store, store2)

  # Test that different package returns different store
  store3 <- .get_pkg_store("test_pkg2")
  expect_false(identical(store, store3))
})

# Test auto_discover_data_functions function
test_that("discover_data_functions works correctly", {
  skip_if_not_installed("dplyr")

  # Test with dplyr package
  dplyr_funcs <- discover_data_functions("dplyr")
  expect_true(is.character(dplyr_funcs))
  expect_true(length(dplyr_funcs) > 0)
  expect_true("filter" %in% dplyr_funcs)
  expect_true("mutate" %in% dplyr_funcs)

  # Test with include patterns
  filtered_funcs <- discover_data_functions(
    "dplyr",
    include_patterns = "^filter"
  )
  expect_true(all(grepl("^filter", filtered_funcs)))

  # Test with exclude patterns
  excluded_funcs <- discover_data_functions(
    "dplyr",
    exclude_patterns = "^filter"
  )
  expect_false(any(grepl("^filter", excluded_funcs)))

  # Test with custom data argument names
  custom_funcs <- discover_data_functions(
    "dplyr",
    data_arg_names = c("data", "x")
  )
  expect_true(is.character(custom_funcs))

  # Test with non-existent package
  expect_error(discover_data_functions("nonexistent_package_xyz"))
})

# Test enable_pkg_data_tracking and disable_pkg_data_tracking functions
test_that("enable_pkg_data_tracking and disable_pkg_data_tracking work correctly", {
  skip_if_not_installed("dplyr")

  # Clean up any existing tracking first
  suppressWarnings(disable_pkg_data_tracking("dplyr"))

  # Test enabling tracking
  expect_invisible(enable_pkg_data_tracking("dplyr", c("filter", "mutate")))

  # Test that functions are now tracked
  filter_func <- get("filter", envir = asNamespace("dplyr"))
  expect_true(is_fun_tracked(filter_func))

  # Test disabling tracking
  expect_invisible(disable_pkg_data_tracking("dplyr"))

  # Test that functions are no longer tracked
  filter_func_after <- get("filter", envir = asNamespace("dplyr"))
  expect_false(is_fun_tracked(filter_func_after))

  # Test with non-existent package
  expect_error(enable_pkg_data_tracking("nonexistent_package_xyz", "some_func"))
})

# Test .build_data_tracking_wrapper function
test_that(".build_data_tracking_wrapper works correctly", {
  # Create a simple test function
  test_func <- function(data, x) {
    data$new_col <- x
    data
  }

  # Wrap the function
  wrapped_func <- .build_data_tracking_wrapper(
    test_func,
    label = "test_func",
    data_arg = 1,
    what = c("rows", "cols"),
    show_time = FALSE,
    format = "short"
  )

  # Test that wrapper has tracking attributes
  expect_true(is_fun_tracked(wrapped_func))
  expect_equal(attr(wrapped_func, "data_tracking_label"), "test_func")

  # Test that wrapped function works
  test_data <- data.frame(a = 1:3, b = 4:6)
  result <- wrapped_func(test_data, 10)
  expect_equal(ncol(result), 3)
  expect_equal(result$new_col, rep(10, 3))
})

# Test error handling
test_that("error handling works correctly", {
  # Test with invalid package name
  expect_error(enable_pkg_data_tracking(123, "some_func"))
  expect_error(enable_pkg_data_tracking(c("pkg1", "pkg2"), "some_func"))

  # Test with invalid what parameter
  expect_error(enable_pkg_data_tracking("base", "some_func", what = "invalid"))
})

# Test show_tracked_functions function
test_that("show_tracked_functions works correctly", {
  skip_if_not_installed("dplyr")
  skip_if_not_installed("tidyr")

  # Clean up any existing tracking first
  suppressWarnings(disable_pkg_data_tracking("dplyr"))
  suppressWarnings(disable_pkg_data_tracking("tidyr"))

  # Test with no tracked functions
  result_empty <- show_tracked_functions()
  expect_true(is.list(result_empty))
  expect_equal(length(result_empty), 0)

  # Test with single package tracking
  enable_pkg_data_tracking("dplyr", c("filter", "mutate"))
  result_single <- show_tracked_functions()
  expect_true(is.list(result_single))
  expect_true("dplyr" %in% names(result_single))
  expect_true(is.character(result_single[["dplyr"]]))
  expect_true("filter" %in% result_single[["dplyr"]])
  expect_true("mutate" %in% result_single[["dplyr"]])
  expect_equal(length(result_single[["dplyr"]]), 2)

  # Test with multiple packages tracking
  enable_pkg_data_tracking("tidyr", c("pivot_longer", "pivot_wider"))
  result_multiple <- show_tracked_functions()
  expect_true(is.list(result_multiple))
  expect_equal(length(result_multiple), 2)
  expect_true("dplyr" %in% names(result_multiple))
  expect_true("tidyr" %in% names(result_multiple))
  expect_equal(length(result_multiple[["dplyr"]]), 2)
  expect_equal(length(result_multiple[["tidyr"]]), 2)
  expect_true("pivot_longer" %in% result_multiple[["tidyr"]])
  expect_true("pivot_wider" %in% result_multiple[["tidyr"]])

  # Test that functions are sorted
  expect_true(all(
    result_multiple[["dplyr"]] == sort(result_multiple[["dplyr"]])
  ))
  expect_true(all(
    result_multiple[["tidyr"]] == sort(result_multiple[["tidyr"]])
  ))

  # Test after disabling one package
  disable_pkg_data_tracking("dplyr")
  result_after_disable <- show_tracked_functions()
  expect_true(is.list(result_after_disable))
  expect_equal(length(result_after_disable), 1)
  expect_true("tidyr" %in% names(result_after_disable))
  expect_false("dplyr" %in% names(result_after_disable))

  # Clean up
  disable_pkg_data_tracking("tidyr")
  result_final <- show_tracked_functions()
  expect_equal(length(result_final), 0)
})
