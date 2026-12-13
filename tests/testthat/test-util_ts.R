test_that("get_break_lines_year works", {
  # TODO
})

test_that("filter_complete_series works", {

  # Test complete series.
  test_tb <- tibble::tibble(
    satelite_x = rep("satx", 12),
    satelite_y = rep("saty", 12),
    n_period = paste(
      "2030",
      stringr::str_pad(string = 1:12, width = 2, pad = "0")
    )
  )
  res <- filter_complete_series(x = test_tb, n_obs = 12)
  expect_equal(
    obj = nrow(res),
    expected = 12
  )
  expect_equal(
    obj = colnames(res),
    expected = c("satelite_x", "satelite_y", "n_period")
  )

  # Test incomplete series.
  test_tb <- tibble::tibble(
    satelite_x = rep("satx", 11),
    satelite_y = rep("saty", 11),
    n_period = paste(
      "2030",
      stringr::str_pad(string = 1:11, width = 2, pad = "0")
    )
  )
  res <- filter_complete_series(x = test_tb, n_obs = 12)
  expect_equal(
    obj = nrow(res),
    expected = 0
  )
  expect_equal(
    obj = colnames(res),
    expected = c("satelite_x", "satelite_y", "n_period")
  )

})

test_that("add_sat_family works", {
  #TODO:
})
