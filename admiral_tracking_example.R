source("track_admiral_functions.R")

cat("=== Testing Admiral Data Tracking with Short Format ===\n")
enable_admiral_data_tracking(format = "short")

# Example usage with admiral functions
library(admiral)
library(dplyr)

# Create sample data
adsl <- data.frame(
  USUBJID = c("001", "002", "003"),
  STUDYID = c("STUDY1", "STUDY1", "STUDY1"),
  TRT01A = c("Treatment A", "Treatment B", "Treatment A")
)

vs <- data.frame(
  USUBJID = c("001", "001", "002", "002", "003", "003"),
  STUDYID = c("STUDY1", "STUDY1", "STUDY1", "STUDY1", "STUDY1", "STUDY1"),
  VSTESTCD = c("SYSBP", "DIABP", "SYSBP", "DIABP", "SYSBP", "DIABP"),
  VSSTRESN = c(120, 80, 130, 85, 125, 82),
  VISIT = c("Week 1", "Week 1", "Week 1", "Week 1", "Week 1", "Week 1")
)

# This will now be tracked
advs <- vs %>%
  derive_vars_merged(
    dataset_add = adsl,
    by_vars = exprs(STUDYID, USUBJID),
    new_vars = exprs(TRT01A)
  )

cat("\n=== ADVS Dataset (after derive_vars_merged) ===\n")
print(advs)

# Create sample LB data for more examples
lb <- data.frame(
  USUBJID = c("001", "001", "002", "002", "003", "003"),
  STUDYID = c("STUDY1", "STUDY1", "STUDY1", "STUDY1", "STUDY1", "STUDY1"),
  LBTESTCD = c("ALT", "AST", "ALT", "AST", "ALT", "AST"),
  LBSTRESN = c(25, 30, 28, 32, 26, 29),
  VISIT = c("Week 1", "Week 1", "Week 1", "Week 1", "Week 1", "Week 1")
)

# Create ADLB with parameter derivation
adlb <- lb %>%
  derive_vars_merged(
    dataset_add = adsl,
    by_vars = exprs(STUDYID, USUBJID),
    new_vars = exprs(TRT01A)
  ) %>%
  mutate(
    PARAM = case_when(
      LBTESTCD == "ALT" ~ "Alanine Aminotransferase (U/L)",
      LBTESTCD == "AST" ~ "Aspartate Aminotransferase (U/L)",
      TRUE ~ NA_character_
    ),
    AVAL = LBSTRESN
  )

cat("\n=== ADLB Dataset (after derive_vars_merged and derive_vars_computed) ===\n")
print(adlb)

cat("\n=== Disabling Admiral Data Tracking ===\n")
disable_admiral_data_tracking()

cat("\n=== Testing Admiral Data Tracking with Full Format ===\n")
enable_admiral_data_tracking(format = "full")

# Create another dataset to demonstrate full format tracking
alt_data <- data.frame(
  USUBJID = c("001", "002", "003"),
  STUDYID = c("STUDY1", "STUDY1", "STUDY1"),
  ALTVAL = c(25, 28, 26)
)

# This operation will show full format tracking
final_data <- alt_data %>%
  derive_vars_merged(
    dataset_add = adsl,
    by_vars = exprs(STUDYID, USUBJID),
    new_vars = exprs(TRT01A)
  )

cat("\n=== Final ALT Data (with full format tracking) ===\n")
print(final_data)

cat("\n=== Disabling Admiral Data Tracking Again ===\n")
disable_admiral_data_tracking()

cat("\n=== Admiral tracking example completed! ===\n")
