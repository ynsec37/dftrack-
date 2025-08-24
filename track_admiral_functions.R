# Track Admiral Functions
# This file provides data tracking functionality for admiral package functions
# Source: data_tracking_base.R

source("data_tracking_base.R")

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
  "slice_derivation",
  
  # Utility functions
  "convert_blanks_to_na",
  "convert_dtc_to_dt",
  "convert_dtc_to_dtm",
  "impute_dtc"
)

#' Enable Admiral Data Tracking
#'
#' This function enables data tracking for admiral package functions.
#' It wraps the specified admiral functions to log row/column changes
#' and execution time for each function call.
#'
#' @param verbs Character vector of admiral function names to track.
#'              Defaults to common admiral derivation functions.
#' @param condition_text Character string to include in tracking output.
#'                      Defaults to "admiral operation".
#' @param track_time Logical indicating whether to track execution time.
#'                   Defaults to TRUE.
#' @param verbose Logical indicating whether to print tracking information.
#'                Defaults to TRUE.
#'
#' @return Invisible NULL. Function is called for side effects.
#'
#' @examples
#' \dontrun{
#' # Enable tracking for default admiral functions
#' enable_admiral_data_tracking()
#' 
#' # Enable tracking for specific admiral functions
#' enable_admiral_data_tracking(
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
enable_admiral_data_tracking <- function(verbs = default_admiral_verbs,
                                        what = c("rows", "cols"),
                                        show_time = TRUE,
                                        patch_exports = TRUE,
                                        data_arg = 1,
                                        format = c("full", "short")) {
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
#' @param verbose Logical indicating whether to print restoration information.
#'                Defaults to TRUE.
#'
#' @return Invisible NULL. Function is called for side effects.
#'
#' @examples
#' \dontrun{
#' # Disable tracking for all admiral functions
#' disable_admiral_data_tracking()
#' 
#' # Disable tracking for specific admiral functions
#' disable_admiral_data_tracking(
#'   verbs = c("derive_vars_merged", "derive_param_computed")
#' )
#' }
disable_admiral_data_tracking <- function(verbs = NULL) {
  disable_pkg_data_tracking(
    pkg = "admiral",
    verbs = verbs
  )
}