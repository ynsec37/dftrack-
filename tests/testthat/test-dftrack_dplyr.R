skip_if_not_installed("dplyr")

test_that("dplyr::filter", {
  dftrack_dplyr_on(verbs = "filter")
  df <- data.frame(x = 1:2)

  expect_snapshot(df |> dplyr::filter(x == 2))
  dftrack_dplyr_off()
  expect_silent(df |> dplyr::filter(x == 2))
  
  dftrack_dplyr_on(verbs = "filter", format = "short")
  df <- data.frame(x = 1:2)
  
  expect_snapshot(df |> dplyr::filter(x == 2))
  dftrack_dplyr_off()
  expect_silent(df |> dplyr::filter(x == 2))
})


