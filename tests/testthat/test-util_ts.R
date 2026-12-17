test_that("get_break_lines_year works", {

  y <- 2001:2004
  m <- 1:12
  data_tb <- 
    data.frame(
      period = create_period(years = y, months = m)
    )

  res <-
    get_break_lines_year(
      data_tb,
      period_col = "period",
      break_pattern = "-08$"
    )
  expect_equal(
    obj = res,
    expected = create_period(years = y, months = 8)
  )

  res <-
    get_break_lines_year(
      data_tb,
      period_col = "period",
      break_pattern = "-03$"
    )
  expect_equal(
    obj = res,
    expected = create_period(years = y, months = 3)
  )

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
