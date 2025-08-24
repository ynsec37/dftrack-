# Test script to demonstrate interactive examples
# This script simulates interactive mode to show the test examples

cat("=== Testing Interactive Examples ===\n")

# Override interactive() to return TRUE for testing
assignInNamespace("interactive", function() TRUE, ns = "base")

cat("\n1. Testing dplyr examples:\n")
source("track_dplyr_functions.R")

cat("\n\n2. Testing tidyr examples:\n")
source("track_tidyr_functions.R")

cat("\n=== All interactive examples completed successfully! ===\n")

# Rscript test_interactive_examples.R
