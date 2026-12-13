test_that("sp_join_month works", {
  #TODO:
})

test_that("save_forecast_plot works", {
  #TODO:
})

get_empty_plot <- function() {
  df <- data.frame()
  p <-
    ggplot2::ggplot(df) +
    ggplot2::geom_point() +
    ggplot2::xlim(0, 10) +
    ggplot2::ylim(0, 100)
}

test_that("save_plot_lm12_rsqr_grid works", {
  d <- tempdir(check = TRUE)
  # Create an empty, test plot.
  # NOTE: This function doesn't test wheter the plot is empty or not.
  res <- 
    save_plot_lm12_rsquared_grid(
      plot_lm12_rsqr_grid = get_empty_plot(),
      satelite_x = "satx",
      satelite_y = "saty",
      plot_size = get_paper_size(name = "A5", orientation = "ls"),
      out_dir = d
    ) 
  expect_equal(
    object = res,
    expected = file.path(d, "satx_xy_saty_plot_lm12_rsqr_grid.png") 
  )
})

test_that("save_plot_lm12_rsqr_hist works", {
  d <- tempdir(check = TRUE)
  # Create an empty, test plot.
  # NOTE: This function doesn't test wheter the plot is empty or not.
  res <- 
    save_plot_lm12_rsquared_hist(
      plot_lm12_rsqr_hist = get_empty_plot(),
      satelite_x = "satx",
      plot_size = get_paper_size(name = "A5", orientation = "ls"),
      satelite_y = "saty",
      out_dir = d
    ) 
  expect_equal(
    object = res,
    expected = file.path(d, "satx_xy_saty_plot_lm12_rsqr_hist.png") 
  )
})

test_that("save_plot_lm01_rsqr_grid works", {
  d <- tempdir(check = TRUE)
  # Create an empty, test plot.
  # NOTE: This function doesn't test wheter the plot is empty or not.
  res <- 
    save_plot_lm01_rsquared_grid(
      plot_lm01_rsqr_grid = get_empty_plot(),
      lm01_month = "07",
      satelite_x = "satx",
      plot_size = get_paper_size(name = "A5", orientation = "ls"),
      satelite_y = "saty",
      out_dir = d
    ) 
  expect_equal(
    object = res,
    expected = file.path(d, "satx_xy_saty_plot_lm01_07_rsqr_grid.png") 
  )
})

test_that("save_plot_lm01_rsqr_hist works", {
  d <- tempdir(check = TRUE)
  # Create an empty, test plot.
  # NOTE: This function doesn't test wheter the plot is empty or not.
  res <- 
    save_plot_lm01_rsquared_hist(
      plot_lm01_rsqr_hist = get_empty_plot(),
      lm01_month = "07",
      satelite_x = "satx",
      plot_size = get_paper_size(name = "A5", orientation = "ls"),
      satelite_y = "saty",
      out_dir = d
    ) 
  expect_equal(
    object = res,
    expected = file.path(d, "satx_xy_saty_plot_lm01_07_rsqr_hist.png") 
  )
})


test_that("save_plot_lm12_pvalue_intercept_hist works", {
  d <- tempdir(check = TRUE)
  res <-
  save_plot_lm12_pvalue_intercept_histogram(
    plot_lm12_pvalue_intercept_hist = get_empty_plot(),
    satelite_x = "satx",
    satelite_y = "saty",
    plot_size = get_paper_size(name = "A5", orientation = "ls"),
    out_dir = d
  )
  expect_equal(
    object = res,
    expected = file.path(d, "satx_xy_saty_plot_lm12_pvalue_intercept_hist.png")
  )
})

test_that("save_plot_lm01_pvalue_intercept_histogram works", {
  d <- tempdir(check = TRUE)
  res <-
  save_plot_lm01_pvalue_intercept_histogram(
    plot_lm01_pvalue_intercept_hist = get_empty_plot(),
    lm01_month = "07",
    satelite_x = "satx",
    satelite_y = "saty",
    plot_size = get_paper_size(name = "A5", orientation = "ls"),
    out_dir = d
  )
  expect_equal(
    object = res,
    expected = file.path(d, "satx_xy_saty_plot_lm01_07_pvalue_intercept_hist.png")
  )
})
