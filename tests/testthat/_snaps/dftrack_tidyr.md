# tidyr::pivot_longer

    Code
      tidyr::pivot_longer(df, cols = everything(), names_to = "key", values_to = "value")
    Output
      [tidyr::pivot_longer(df, cols = everything(), names_to = "key", values_to = "value")] rows: 2 -> 4 (2)
      [tidyr::pivot_longer(df, cols = everything(), names_to = "key", values_to = "value")] cols: 2 -> 2 (0)
      
      # A tibble: 4 x 2
        key   value
        <chr> <int>
      1 x         1
      2 y         3
      3 x         2
      4 y         4

