# Data Tracking Package

> **Note**: This project was developed with AI assistance.

These scripts track row and column changes in data manipulation operations for R packages, e.g `dpylr` or `tidyr`.

- The tracking functions modify package namespaces temporarily
- Original function behavior is preserved
- Use `disable_*_data_tracking()` to restore original functions
- Tracking of data transformations by wrapping data manipulation functions to log:
  - Row count changes
  - Column count changes
  - Execution time
  - Function arguments

## Installation

1. Clone or download this repository
2. Source the required files in your R session:

```r
# For dplyr tracking
source("track_dplyr_functions.R")

# For tidyr tracking
source("track_tidyr_functions.R")

# For admiral tracking
source("track_admiral_functions.R")

# For custom tracking
source("data_tracking_base.R")
```

## Quick Start

### 1. Enable dplyr Tracking

```r
# Load the tracking functions
source("track_dplyr_functions.R")

# Enable tracking for dplyr functions
enable_dplyr_data_tracking(what = c("rows", "cols"))

# Your normal dplyr code will now show tracking information
result <- mtcars |>
  dplyr::filter(mpg > 20) |>
  dplyr::mutate(efficiency = mpg / hp) |>
  dplyr::select(mpg, hp, efficiency)
```

Output:
```
[dplyr::filter] rows: 32 -> 14 (-18)
[dplyr::filter] cols: 11 -> 11 (+0)
[dplyr::mutate] rows: 14 -> 14 (+0)
[dplyr::mutate] cols: 11 -> 12 (+1)
[dplyr::select] rows: 14 -> 14 (+0)
[dplyr::select] cols: 12 -> 3 (-9)
```

### 2. Enable tidyr Tracking

```r
# Load the tracking functions
source("track_tidyr_functions.R")

# Enable tracking for tidyr functions
enable_tidyr_data_tracking(what = c("rows", "cols"))

# Your tidyr operations will now show tracking information
result <- mtcars |>
  tidyr::pivot_longer(cols = c(mpg, cyl, disp), 
               names_to = "metric", 
               values_to = "value")
```

### 3. Enable admiral Tracking (Clinical Data)

```r
# Load the tracking functions
source("track_admiral_functions.R")

# Enable tracking for admiral functions
enable_admiral_data_tracking(what = c("rows", "cols"))

# Your admiral operations will now show tracking information
library(admiral)
library(dplyr)

# Example: Create ADVS dataset with tracking
advs <- vs_data |>
  admiral::derive_vars_merged(
    dataset_add = adsl,
    by_vars = exprs(STUDYID, USUBJID),
    new_vars = exprs(TRT01A, TRT01P, TRTSDT, TRTEDT)
  ) |>
  admiral::derive_param_computed(
    by_vars = exprs(USUBJID, AVISIT),
    parameters = c("SYSBP", "DIABP"),
    set_values_to = exprs(
      AVAL = (AVAL.SYSBP + 2 * AVAL.DIABP) / 3,
      PARAMCD = "MAP",
      PARAM = "Mean Arterial Pressure (mmHg)"
    )
  )
```

## Core Functions

### Data Tracking Base (`data_tracking_base.R`)

- `enable_pkg_data_tracking()`: Enable tracking for any package
- `disable_pkg_data_tracking()`: Disable tracking and restore original functions
- `.build_data_tracking_wrapper()`: Create tracking wrappers for functions
- `is_data_tracked()`: Check if a function is already wrapped

### dplyr Functions (`track_dplyr_functions.R`)

- `enable_dplyr_data_tracking()`: Enable tracking for dplyr functions
- `disable_dplyr_data_tracking()`: Disable dplyr tracking

### admiral Functions (`track_admiral_functions.R`)

- `enable_admiral_data_tracking()`: Enable tracking for admiral ADaM derivation functions
- `disable_admiral_data_tracking()`: Disable tracking for admiral functions
- Supports tracking of key admiral functions including:
  - Variable derivation: `derive_vars_merged`, `derive_vars_joined`, `derive_vars_computed`
  - Parameter derivation: `derive_param_computed`, `derive_param_bmi`, `derive_param_map`
  - Record derivation: `derive_basetype_records`, `derive_summary_records`
  - Higher order functions: `call_derivation`, `restrict_derivation`

**Supported dplyr functions:**
- Data manipulation: `filter`, `select`, `mutate`, `arrange`, `distinct`, `slice`
- Summarization: `summarise`, `summarize`, `group_by`, `ungroup`
- Sampling: `sample_n`, `sample_frac`
- Column operations: `rename`, `relocate`
- Joins: `inner_join`, `left_join`, `right_join`, `full_join`, `semi_join`, `anti_join`
- Binding: `bind_rows`, `bind_cols`

### tidyr Functions (`track_tidyr_functions.R`)

- `enable_tidyr_data_tracking()`: Enable tracking for tidyr functions
- `disable_tidyr_data_tracking()`: Disable tidyr tracking

**Supported tidyr functions:**
- Pivoting: `pivot_longer`, `pivot_wider`, `gather`, `spread`
- Separation: `separate`, `unite`, `extract`, `separate_rows`
- Completion: `expand`, `complete`, `crossing`, `nesting`
- Missing data: `drop_na`, `fill`, `replace_na`
- Nesting: `nest`, `unnest`

## Configuration Options

### What to Track

```r
# Track only rows
enable_dplyr_data_tracking(what = "rows")

# Track only columns
enable_dplyr_data_tracking(what = "cols")

# Track both (default)
enable_dplyr_data_tracking(what = c("rows", "cols"))
```

### Show Execution Time

```r
# Enable time tracking
enable_dplyr_data_tracking(show_time = TRUE)
```

Output with timing:
```
[dplyr::filter] rows: 32 -> 14 (-18)
[dplyr::filter] cols: 11 -> 11 (+0)
[dplyr::filter] time: 0.002s
---
```

### Custom Function Sets

```r
# Track only specific functions
enable_dplyr_data_tracking(verbs = c("filter", "select", "mutate"))
```

## Examples

### Basic Usage

```r
# Load the package
source("data_tracking_base.R")

# Enable tracking for dplyr
source("track_dplyr_functions.R")
enable_dplyr_data_tracking()

# Your data operations will now show tracking info
library(dplyr)
data(mtcars)

result <- mtcars %>%
  filter(mpg > 20) %>%
  select(mpg, cyl, hp) %>%
  arrange(desc(mpg))

# Output will show:
# [dplyr::filter] rows: 32 -> 14 (-18)
# [dplyr::select] cols: 11 -> 3 (-8)
# [dplyr::arrange] rows: 14 -> 14 (+0)
```

## Advanced Usage

### Manual Function Wrapping

```r
# Load base functions
source("data_tracking_base.R")

# Enable tracking for any package
enable_pkg_data_tracking(
  pkg = "dplyr",
  verbs = c("filter", "mutate"),
  what = c("rows", "cols"),
  show_time = TRUE
)
```

### Disable Tracking

```r
# Disable all dplyr tracking
disable_dplyr_data_tracking()

# Disable specific functions only
disable_dplyr_data_tracking(verbs = c("filter", "select"))
```

### Basic Pipeline Tracking

```r
source("track_dplyr_functions.R")
enable_dplyr_data_tracking()

# Complex data pipeline with tracking
result <- mtcars |>
  filter(mpg > 15, cyl %in% c(4, 6)) |>
  mutate(
    power_to_weight = hp / wt,
    efficiency_class = case_when(
      mpg > 25 ~ "High",
      mpg > 20 ~ "Medium",
      TRUE ~ "Low"
    )
  ) |>
  group_by(cyl, efficiency_class) |>
  summarise(
    count = n(),
    avg_mpg = mean(mpg),
    avg_power_to_weight = mean(power_to_weight),
    .groups = "drop"
  ) |>
  arrange(desc(avg_mpg))
```