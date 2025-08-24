skip_if_not_installed("tidyr")

test_that("tidyr::pivot_longer", {
  dftrack_tidyr_on(verbs = "pivot_longer")
  df <- data.frame(x = 1:2, y = 3:4)

  expect_snapshot(
    df |>
      tidyr::pivot_longer(
        cols = everything(),
        names_to = "key",
        values_to = "value"
      )
  )
  dftrack_tidyr_off()
  expect_silent(
    df |>
      tidyr::pivot_longer(
        cols = everything(),
        names_to = "key",
        values_to = "value"
      )
  )
})
