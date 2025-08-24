# Test format control for data tracking
# This script demonstrates the new format parameter for controlling output display

# Load required libraries
source("track_dplyr_functions.R")
source("track_tidyr_functions.R")
source("track_admiral_functions.R")

library(dplyr)
library(tidyr)
library(admiral)

# Create sample data
data <- data.frame(
  id = 1:6,
  group = rep(c("A", "B"), each = 3),
  value1 = c(10, 20, 30, 15, 25, 35),
  value2 = c(1, 2, 3, 4, 5, 6)
)

cat("=== Testing DPLYR with SHORT format ===\n")
enable_dplyr_data_tracking(format = "short")

result1 <- data %>%
  filter(group == "A") %>%
  mutate(new_col = value1 * 2) %>%
  select(id, group, new_col)

print(result1)

cat("\n=== Testing DPLYR with FULL format ===\n")
disable_dplyr_data_tracking()
enable_dplyr_data_tracking(format = "full")

result2 <- data %>%
  filter(group == "B") %>%
  mutate(new_col = value1 + value2) %>%
  arrange(desc(new_col))

print(result2)

cat("\n=== Testing TIDYR with SHORT format ===\n")
enable_tidyr_data_tracking(format = "short")

wide_data <- data.frame(
  id = 1:3,
  A_val = c(10, 20, 30),
  B_val = c(15, 25, 35)
)

long_result <- wide_data %>%
  pivot_longer(cols = c(A_val, B_val), names_to = "type", values_to = "value")

print(long_result)

cat("\n=== Testing TIDYR with FULL format ===\n")
disable_tidyr_data_tracking()
enable_tidyr_data_tracking(format = "full")

separate_data <- data.frame(
  id = 1:3,
  combined = c("A_10", "B_20", "C_30")
)

separate_result <- separate_data %>%
  separate(combined, into = c("letter", "number"), sep = "_")

print(separate_result)

cat("\n=== Testing ADMIRAL with SHORT format ===\n")
enable_admiral_data_tracking(format = "short")

# Create sample ADSL data
adsl <- data.frame(
  STUDYID = rep("STUDY1", 3),
  USUBJID = c("001", "002", "003"),
  TRT01A = c("Treatment A", "Treatment B", "Treatment A")
)

# Create sample VS data
vs <- data.frame(
  USUBJID = c("001", "002", "003"),
  STUDYID = rep("STUDY1", 3),
  VSTESTCD = rep("SYSBP", 3),
  VSSTRESN = c(120, 130, 125)
)

advs_short <- vs %>%
  derive_vars_merged(
    dataset_add = adsl,
    by_vars = exprs(STUDYID, USUBJID),
    new_vars = exprs(TRT01A)
  )

print(advs_short)

cat("\n=== Testing ADMIRAL with FULL format ===\n")
disable_admiral_data_tracking()
enable_admiral_data_tracking(format = "full")

advs_full <- vs %>%
  derive_vars_merged(
    dataset_add = adsl,
    by_vars = exprs(STUDYID, USUBJID),
    new_vars = exprs(TRT01A)
  )

print(advs_full)

cat("\n=== Disabling all tracking ===\n")
disable_dplyr_data_tracking()
disable_tidyr_data_tracking()
disable_admiral_data_tracking()

cat("\n=== Format control test completed! ===\n")