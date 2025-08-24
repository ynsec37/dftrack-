# admiral::derive_vars_dt

    Code
      admiral::derive_vars_dt(df, new_vars_prefix = "AST", dtc = DTC,
        flag_imputation = "none")
    Output
      [admiral::convert_dtc_to_dt(dtc = DTC, highest_imputation = highest_imputation, date_imputation = date_imputation, min_dates = lapply(min_dates, eval_tidy, data = as_data_mask(.)), max_dates = lapply(max_dates, eval_tidy, data = as_data_mask(.)), preserve = preserve)] rows: 1 -> 1 (0)
      [admiral::convert_dtc_to_dt(dtc = DTC, highest_imputation = highest_imputation, date_imputation = date_imputation, min_dates = lapply(min_dates, eval_tidy, data = as_data_mask(.)), max_dates = lapply(max_dates, eval_tidy, data = as_data_mask(.)), preserve = preserve)] cols: 1 -> 1 (0)
      
      [admiral::derive_vars_dt(df, new_vars_prefix = "AST", dtc = DTC, flag_imputation = "none")] rows: 1 -> 1 (0)
      [admiral::derive_vars_dt(df, new_vars_prefix = "AST", dtc = DTC, flag_imputation = "none")] cols: 1 -> 2 (1)
      
               DTC      ASTDT
      1 2025-08-24 2025-08-24

