# Test script for the consolidated track_dplyr_tidy.R file
# This script demonstrates how to use the consolidated tracking functionality

# Load the consolidated tracking file
source("track_dplyr_tidyr.R")

# Load required libraries
library(dplyr)
library(tidyr)

cat("=== Testing Consolidated Data Tracking ===\n\n")

# Create sample data
test_data <- data.frame(
  id = 1:6,
  group = rep(c("A", "B"), each = 3),
  value1 = c(10, 20, 30, 15, 25, 35),
  value2 = c(1, 2, 3, 4, 5, 6)
)

cat("Original data:\n")
print(test_data)
cat("\n")

# Test 1: Enable both dplyr and tidyr tracking with short format
cat("=== Test 1: Short format tracking ===\n")
enable_dplyr_tidyr_tracking(format = "short")

result1 <- test_data %>%
  filter(group == "A") %>%
  mutate(total = value1 + value2) %>%
  select(id, group, total)

cat("Result 1:\n")
print(result1)
cat("\n")

# Test 2: Switch to full format
cat("=== Test 2: Full format tracking ===\n")
disable_dplyr_tidyr_tracking()
enable_dplyr_tidyr_tracking(format = "full")

result2 <- test_data %>%
  filter(value1 > 20) %>%
  arrange(desc(value1)) %>%
  mutate(ratio = value1 / value2)

cat("Result 2:\n")
print(result2)
cat("\n")

# Test 3: Test tidyr functions
cat("=== Test 3: tidyr functions ===\n")
wide_data <- data.frame(
  id = 1:3,
  A_val = c(10, 20, 30),
  B_val = c(15, 25, 35)
)

result3 <- wide_data %>%
  pivot_longer(
    cols = c(A_val, B_val),
    names_to = "type",
    values_to = "value"
  ) %>%
  separate(type, into = c("letter", "suffix"), sep = "_")

cat("Result 3:\n")
print(result3)
cat("\n")

# Test 4: Disable tracking
cat("=== Test 4: Disabled tracking ===\n")
disable_dplyr_tidyr_tracking()

result4 <- test_data %>%
  filter(id <= 3) %>%
  select(id, value1)

cat("Result 4 (no tracking output):\n")
print(result4)
cat("\n")

cat("=== All tests completed ===\n")
