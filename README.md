
<!-- README.md is generated from README.Rmd. Please edit that file -->

# dftrack - Data Tracking Package **experimental**

<!-- badges: start -->

<!-- badges: end -->

> **Note**: Code was developed with AI assistance.

These scripts track row and column changes in data manipulation
operations for R packages, e.g `dpylr` or `tidyr`.

- The tracking functions modify package namespaces temporarily
- Original function behavior is preserved
- Use `disable_tracked_functions()` to restore original functions
- Tracking of data transformations by wrapping data manipulation
  functions to log:
  - Row count changes
  - Column count changes
  - Execution time

## Usage

You can install the development version of dftrack from GitHub:

``` r
pak::pak("your-username/dftrack")
```

Use the script `example/data_tracking_standalone.R` .

## Quick Start

### Manual Function Wrapping

- `enable_pkg_data_tracking()`: Enable tracking for any package
- `disable_pkg_data_tracking()`: Disable tracking and restore original
  functions

``` r
# library(dftrack)
source("example/data_tracking_standalone.R")

enable_pkg_data_tracking(
  pkg = "dplyr",
  verbs = c("filter", "mutate"),
  what = c("rows", "cols")
)

df <- data.frame(x=1:3)
library(dplyr)
#> 
#> Attaching package: 'dplyr'
#> The following objects are masked from 'package:stats':
#> 
#>     filter, lag
#> The following objects are masked from 'package:base':
#> 
#>     intersect, setdiff, setequal, union
result <- df   |> 
  dplyr::filter(x == 2)   |> 
  dplyr::mutate(y=1, .before = 1L) 
#> [dplyr::filter(df, x == 2)] rows: 3 -> 1 (-2)
#> [dplyr::filter(df, x == 2)] cols: 1 -> 1 (0)
#> 
#> [dplyr::filter(df, x == 2)] rows: 3 -> 1 (-2)
#> [dplyr::filter(df, x == 2)] cols: 1 -> 1 (0)
#> 
#> [dplyr::mutate(dplyr::filter(df, x == 2), y = 1, .before = 1L)] rows: 1 -> 1 (0)
#> [dplyr::mutate(dplyr::filter(df, x == 2), y = 1, .before = 1L)] cols: 1 -> 2 (1)


result <- df   %>%
  dplyr::filter(x == 2)    %>%
  dplyr::mutate(y=1, .before = 1L) 
#> [dplyr::filter(., x == 2)] rows: 3 -> 1 (-2)
#> [dplyr::filter(., x == 2)] cols: 1 -> 1 (0)
#> 
#> [dplyr::mutate(., y = 1, .before = 1L)] rows: 1 -> 1 (0)
#> [dplyr::mutate(., y = 1, .before = 1L)] cols: 1 -> 2 (1)

disable_pkg_data_tracking(
  pkg = "dplyr",
  verbs = c("filter", "mutate")
)


disable_tracked_functions()
#> No functions are currently being tracked.
```

### `dplyr`

``` r


dftrack_dplyr_on(format = "full")

library(dplyr, warn.conflicts = FALSE)
result <- mtcars %>%
  filter(mpg > 15, cyl %in% c(4, 6)) %>%
  mutate(
    power_to_weight = hp / wt,
    efficiency_class = case_when(
      mpg > 25 ~ "High",
      mpg > 20 ~ "Medium",
      TRUE ~ "Low"
    )
  ) %>%
  group_by(cyl, efficiency_class) %>%
  summarise(
    count = n(),
    avg_mpg = mean(mpg),
    avg_power_to_weight = mean(power_to_weight),
    .groups = "drop"
  ) |>
  arrange(desc(avg_mpg))
#> [dplyr::filter(., mpg > 15, cyl %in% c(4, 6))] rows: 32 -> 18 (-14)
#> [dplyr::filter(., mpg > 15, cyl %in% c(4, 6))] cols: 11 -> 11 (0)
#> 
#> [dplyr::mutate(., power_to_weight = hp/wt, efficiency_class = case_when(mpg > 25 ~ "High", mpg > 20 ~ "Medium", TRUE ~ "Low"))] rows: 18 -> 18 (0)
#> [dplyr::mutate(., power_to_weight = hp/wt, efficiency_class = case_when(mpg > 25 ~ "High", mpg > 20 ~ "Medium", TRUE ~ "Low"))] cols: 11 -> 13 (2)
#> 
#> [dplyr::group_by(., cyl, efficiency_class)] rows: 18 -> 18 (0)
#> [dplyr::group_by(., cyl, efficiency_class)] cols: 13 -> 13 (0)
#> 
#> [dplyr::summarise(., count = n(), avg_mpg = mean(mpg), avg_power_to_weight = mean(power_to_weight), .groups = "drop")] rows: 18 -> 4 (-14)
#> [dplyr::summarise(., count = n(), avg_mpg = mean(mpg), avg_power_to_weight = mean(power_to_weight), .groups = "drop")] cols: 13 -> 5 (-8)
#> 
#> [dplyr::filter(., mpg > 15, cyl %in% c(4, 6))] rows: 32 -> 18 (-14)
#> [dplyr::filter(., mpg > 15, cyl %in% c(4, 6))] cols: 11 -> 11 (0)
#> 
#> [dplyr::mutate(., power_to_weight = hp/wt, efficiency_class = case_when(mpg > 25 ~ "High", mpg > 20 ~ "Medium", TRUE ~ "Low"))] rows: 18 -> 18 (0)
#> [dplyr::mutate(., power_to_weight = hp/wt, efficiency_class = case_when(mpg > 25 ~ "High", mpg > 20 ~ "Medium", TRUE ~ "Low"))] cols: 11 -> 13 (2)
#> 
#> [dplyr::group_by(., cyl, efficiency_class)] rows: 18 -> 18 (0)
#> [dplyr::group_by(., cyl, efficiency_class)] cols: 13 -> 13 (0)
#> 
#> [dplyr::summarise(., count = n(), avg_mpg = mean(mpg), avg_power_to_weight = mean(power_to_weight), .groups = "drop")] rows: 18 -> 4 (-14)
#> [dplyr::summarise(., count = n(), avg_mpg = mean(mpg), avg_power_to_weight = mean(power_to_weight), .groups = "drop")] cols: 13 -> 5 (-8)
#> 
#> [dplyr::mutate(data, `:=`("{name}", !!dot), .keep = "none")] rows: 4 -> 4 (0)
#> [dplyr::mutate(data, `:=`("{name}", !!dot), .keep = "none")] cols: 5 -> 1 (-4)
#> 
#> [dplyr::arrange(mtcars %>% filter(mpg > 15, cyl %in% c(4, 6)) %>% mutate(power_to_weight = hp/wt, efficiency_class = case_when(mpg > 25 ~ "High", mpg > 20 ~ "Medium", TRUE ~ "Low")) %>% group_by(cyl, efficiency_class) %>% summarise(count = n(), avg_mpg = mean(mpg), avg_power_to_weight = mean(power_to_weight), .groups = "drop"), desc(avg_mpg))] rows: 4 -> 4 (0)
#> [dplyr::arrange(mtcars %>% filter(mpg > 15, cyl %in% c(4, 6)) %>% mutate(power_to_weight = hp/wt, efficiency_class = case_when(mpg > 25 ~ "High", mpg > 20 ~ "Medium", TRUE ~ "Low")) %>% group_by(cyl, efficiency_class) %>% summarise(count = n(), avg_mpg = mean(mpg), avg_power_to_weight = mean(power_to_weight), .groups = "drop"), desc(avg_mpg))] cols: 5 -> 5 (0)

dftrack_dplyr_off()

result <- mtcars %>%
  filter(mpg > 15, cyl %in% c(4, 6))
```

### `tidyr`

``` r
dftrack_tidyr_on()

result <- mtcars |>
  tidyr::pivot_longer(
    cols = c(mpg, cyl, disp),
    names_to = "metric",
    values_to = "value"
  ) %>%
  tidyr::pivot_wider(
    names_from = metric,
    values_from = value
  )
#> [tidyr::pivot_longer(mtcars, cols = c(mpg, cyl, disp), names_to = "metric", values_to = "value")] rows: 32 -> 96 (64)
#> [tidyr::pivot_longer(mtcars, cols = c(mpg, cyl, disp), names_to = "metric", values_to = "value")] cols: 11 -> 10 (-1)
#> 
#> [tidyr::pivot_wider(., names_from = metric, values_from = value)] rows: 96 -> 32 (-64)
#> [tidyr::pivot_wider(., names_from = metric, values_from = value)] cols: 10 -> 11 (1)

dftrack_tidyr_off()
```

### `admiral`

``` r
dftrack_admiral_on()

df <- data.frame(DTC = "2025-08-24")
result <- df %>% admiral::derive_vars_dt(
  new_vars_prefix = "AST",
  dtc = DTC,
  flag_imputation = "none"
)
#> [admiral::derive_vars_dt(., new_vars_prefix = "AST", dtc = DTC, flag_imputation = "none")] rows: 1 -> 1 (0)
#> [admiral::derive_vars_dt(., new_vars_prefix = "AST", dtc = DTC, flag_imputation = "none")] cols: 1 -> 2 (1)

dftrack_admiral_off()
```
