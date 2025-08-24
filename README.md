
<!-- README.md is generated from README.Rmd. Please edit that file -->

# dftrack - Data Tracking Package

<!-- badges: start -->

<!-- badges: end -->

> **Note**: This project was developed with AI assistance.

These scripts track row and column changes in data manipulation
operations for R packages, e.g `dpylr` or `tidyr`.

- The tracking functions modify package namespaces temporarily
- Original function behavior is preserved
- Use `disable_*_data_tracking()` to restore original functions
- Tracking of data transformations by wrapping data manipulation
  functions to log:
  - Row count changes
  - Column count changes
  - Execution time
  - Function arguments

## Installation

You can install the development version of dftrack from GitHub:

``` r
# install.packages("devtools")
devtools::install_github("your-username/dftrack")

# Or install locally
devtools::install_local("path/to/dftrack")
```

## Quick Start

### `dplyr`

``` r
# library(dftrack)
devtools::load_all(".")
#> ℹ Loading dftrack

dftrack_dplyr_on(format = "short")

library(dplyr,warn.conflicts = FALSE)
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
#> [dplyr::filter] rows: 32 -> 18 (-14)
#> [dplyr::filter] cols: 11 -> 11 (0)
#> 
#> [dplyr::mutate] rows: 18 -> 18 (0)
#> [dplyr::mutate] cols: 11 -> 13 (2)
#> 
#> [dplyr::group_by] rows: 18 -> 18 (0)
#> [dplyr::group_by] cols: 13 -> 13 (0)
#> 
#> [dplyr::summarise] rows: 18 -> 4 (-14)
#> [dplyr::summarise] cols: 13 -> 5 (-8)
#> 
#> [dplyr::mutate] rows: 4 -> 4 (0)
#> [dplyr::mutate] cols: 5 -> 1 (-4)
#> 
#> [dplyr::arrange] rows: 4 -> 4 (0)
#> [dplyr::arrange] cols: 5 -> 5 (0)

dftrack_dplyr_off()

result <- mtcars |>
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
  ) |>
  tidyr::pivot_wider(
    names_from = metric,
    values_from = value
  )
#> [tidyr::pivot_longer(cols = c(mpg, cyl, disp), names_to = "metric", values_to = "value")] rows: 32 -> 96 (64)
#> [tidyr::pivot_longer(cols = c(mpg, cyl, disp), names_to = "metric", values_to = "value")] cols: 11 -> 10 (-1)
#> 
#> [tidyr::pivot_wider(names_from = metric, values_from = value)] rows: 96 -> 32 (-64)
#> [tidyr::pivot_wider(names_from = metric, values_from = value)] cols: 10 -> 11 (1)

dftrack_tidyr_off()
```

### Manual Function Wrapping

- `enable_pkg_data_tracking()`: Enable tracking for any package
- `disable_pkg_data_tracking()`: Disable tracking and restore original
  functions

``` r

enable_pkg_data_tracking(
  pkg = "dplyr",
  verbs = c("filter", "mutate"),
  what = c("rows", "cols")
)

result <- mtcars |>
  dplyr::filter(mpg > 20) |>
  dplyr::mutate(efficiency = mpg / hp) |>
  dplyr::select(mpg, hp, efficiency)
#> [dplyr::filter(mpg > 20)] rows: 32 -> 14 (-18)
#> [dplyr::filter(mpg > 20)] cols: 11 -> 11 (0)
#> 
#> [dplyr::mutate(efficiency = mpg/hp)] rows: 14 -> 14 (0)
#> [dplyr::mutate(efficiency = mpg/hp)] cols: 11 -> 12 (1)

disable_pkg_data_tracking(
  pkg = "dplyr",
  verbs = c("filter", "mutate")
)

result <- mtcars |>
  dplyr::filter(mpg > 20) |>
  dplyr::mutate(efficiency = mpg / hp) |>
  dplyr::select(mpg, hp, efficiency)
```
