test_that("admiral::derive_vars_dt",{
  dftrack_admiral_on()
  df <-  data.frame(DTC = "2025-08-24")
  
  expect_snapshot(df |> admiral::derive_vars_dt(
    new_vars_prefix = "AST",
    dtc = DTC,
    flag_imputation = "none"
  ))
  
  dftrack_admiral_off()
})





