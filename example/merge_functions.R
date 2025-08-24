# Script to merge R functions into a standalone file
# Uses fs, readr and here packages to combine all function files logically

library(fs)
library(readr)
library(here)

# Define the correct order for merging files based on dependencies
# utils.R must come first as it contains base functions and environments
file_order <- c(
  "utils.R",
  "build_data_tracking_wrapper.R",
  "discover_data_functions.R",
  "enable_pkg_data_tracking.R",
  "disable_pkg_data_tracking.R",
  "show_tracked_functions.R",
  "disable_tracked_functions.R",
  "dftrack_admiral.R",
  "dftrack_dplyr.R",
  "dftrack_tidyr.R"
)

# Set paths using here package for better path management
r_dir <- here("R")
output_file <- here("example", "data_tracking_standalone.R")

# Initialize output content
output_content <- c(
  "# Data Tracking Functions - Standalone Version",
  "# This file contains all data tracking functions merged from individual files",
  "# Generated automatically - do not edit manually",
  "",
  paste("# Generated on:", Sys.time()),
  ""
)

# Function to clean content and preserve proper order
clean_content <- function(content) {
  # Remove leading empty lines
  while (length(content) > 0 && content[1] == "") {
    content <- content[-1]
  }
  # Remove trailing empty lines
  while (length(content) > 0 && content[length(content)] == "") {
    content <- content[-length(content)]
  }
  return(content)
}

# Read and merge files in the specified order
for (file_name in file_order) {
  file_path <- file.path(r_dir, file_name)

  if (file_exists(file_path)) {
    cat("Reading:", file_name, "\n")

    # Read file content
    file_content <- read_lines(file_path)

    # Clean content
    file_content <- clean_content(file_content)

    # Add separator and file header
    output_content <- c(
      output_content,
      paste("# ===== Functions from", file_name, "====="),
      "",
      file_content,
      "",
      ""
    )
  } else {
    warning("File not found:", file_path)
  }
}

# Write the merged content to output file
cat("Writing merged content to:", output_file, "\n")
write_lines(output_content, output_file)

cat("Successfully created", output_file, "\n")
cat("Total lines:", length(output_content), "\n")

# Verify the output file was created
if (file_exists(output_file)) {
  file_info <- file_info(output_file)
  cat("File size:", file_info$size, "bytes\n")

  # Show first few lines to verify structure
  cat("\nFirst 10 lines of output file:\n")
  first_lines <- read_lines(output_file, n_max = 10)
  for (i in seq_along(first_lines)) {
    cat(sprintf("%2d: %s\n", i, first_lines[i]))
  }
} else {
  stop("Failed to create output file")
}
