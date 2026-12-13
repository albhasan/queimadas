test_that("get_sat_data works", {

  expect_error(
    get_sat_data(
      sat_name = "fake_name",
      data_df = data.frame()
    )
  )

  p <- paste(1999:2003, sprintf("%02d", 1:7), sep = "-")
  data_df <- data.frame(
    satelite = "satx",
    period = p,
    n = rnorm(length(p)),
    p = rnorm(length(p))
  )
  res <- 
    get_sat_data(
      sat_name = "satx",
      data_df = data_df
    )
  expect_equal(nrow(res), 7)
  expect_equal(ncol(res), 2)

})

test_that("get_sat_data_cell works", {
  # TODO:
})

test_that("fit_lm_12_months works", {
  
  data_tb <- cell_224_065
  x_df = data_tb$x_df[[2]]
  y_df = data_tb$y_df[[2]]
  colnames(x_df) <- c("period", "x")
  colnames(y_df) <- c("period", "y")

  obj <-
    fit_lm_12_months (
      x_df = x_df,
      y_df = y_df,
      formula = "y ~ x",
      clevel = 0.95
    )
  obj_lm <- obj[["model"]]
  obj_data <- obj[["data"]]

  train_tb <-
    dplyr::inner_join(
      x = x_df,
      y = y_df,
      by = "period"
    )
  expected_lm <-
    lm(
      formula = "y ~ x",
      data = dplyr::select(train_tb, x, y)
    )
  expected_data <-
    predict.lm(
      object = expected_lm,
      newdata = obj_data["x"],
      interval = "confidence",
      level = 0.95
    )

  expect_equal(
    obj = broom::tidy(obj_lm),
    expected = broom::tidy(expected_lm)
  )
  expect_equal(
    obj = obj_data[c("fit", "lwr", "upr")],
    expected = as.data.frame(expected_data)
  )

  res =
    data_tb |>
    dplyr::filter(
      satelite_x == "AQUA_M-T",
      satelite_y == "NOAA-20"
    ) |>
    dplyr::select(satelite_x, satelite_y, x_df, y_df, forecast_12_df)

  nrow(res$forecast_12_df[[1]])
  nrow(res$x_df[[1]])

})

test_that(" fit_lm_01_months works", {
  # NOTE: fit_lm_01_months finds the overlapping y~x observations by itself.

  # Get test data.
  x_df <- test_ts[test_ts$satelite == "AQUA_M-T", c("period", "n")]
  y_df <- test_ts[test_ts$satelite == "NOAA-12", c("period", "n")]
  colnames(x_df) <- c("period", "x")
  colnames(y_df) <- c("period", "y")

  # NOTE: There are some month with just a few points for fitting a model.
  month_lm_ls <-
    fit_lm_01_months(
      x_df = x_df, 
      y_df = y_df,
      formula = "y ~ x",
      clevel = 0.95
    )

  # Expect NA when there ir no data, or not enough data to run a regression.
  expect_equal(
    object = month_lm_ls[[1]],
    expected = NA
  )
  expect_equal(
    object = month_lm_ls[[2]],
    expected = NA
  )
  expect_equal(
    object = month_lm_ls[[3]],
    expected = NA
  )
  expect_equal(
    object = month_lm_ls[[4]],
    expected = NA
  )
  expect_equal(
    object = month_lm_ls[[5]],
    expected = NA
  )
  expect_equal(
    object = month_lm_ls[[12]],
    expected = NA
  )

  # Expect one regression for each month of the year.
  expect_equal(
    object = length(month_lm_ls),
    expected = 12L
  )

  # Check the estructure of the list.
  expect_equal(
    object = names(month_lm_ls[[6]]),
    expected = c("model", "data")
  )
  expect_true(inherits(month_lm_ls[[6]][["model"]], what = "lm"))
  expect_true(inherits(month_lm_ls[[6]][["data"]], what = "data.frame"))

  # Check the column names of the data frame with the regression results.
  expect_equal(
    object = colnames(month_lm_ls[[6]][["data"]]),
    expected = c( "year", "m", "x", "y", "fit",
                 "lwr", "upr","residuals","is_outlier")
  )

})

test_that("fit_lm works", {
  # TODO:
})

test_that("overlap_len works", {
  
  x <- sample(x = 1:49, size = 1):sample(x = 51:99, size = 1)
  y <- sample(x = 1:49, size = 1):sample(x = 51:99, size = 1)
  x_df <- data.frame(period = x)
  y_df <- data.frame(period = y)
  expected_df <- get_ts_overlap(x_df = x_df, y_df = y_df, cname = "period")
  res <-
    overlap_len(
      x_df = x_df,
      y_df = y_df,
      cname = "period"
    )
  expect_equal(
    object = res,
    expected = nrow(expected_df)
  )

})

test_that("get_ts_overlap works", {
  # Overlap.
  x <- sample(x = 1:49, size = 1):sample(x = 51:99, size = 1)
  y <- sample(x = 1:49, size = 1):sample(x = 51:99, size = 1)
  x_df <- data.frame(period = x)
  y_df <- data.frame(period = y)
  res <- get_ts_overlap(x_df = x_df, y_df = y_df, cname = "period")
  minmax_df <- data.frame(period = max(min(x), min(y)):min(max(x), max(y)))
  expect_equal(
    object = res,
    expected = minmax_df
  )

  y_df <- data.frame(badcolname = y)
  expect_error(
    get_ts_overlap(x_df = x_df, y_df = y_df, cname = "period")
  )

  # No overlap.
  x <- sample(x =  1:20, size = 1):sample(x = 21:40, size = 1)
  y <- sample(x = 41:60, size = 1):sample(x = 61:99, size = 1)
  x_df <- data.frame(period = x)
  y_df <- data.frame(period = y)
  res <- get_ts_overlap(x_df = x_df, y_df = y_df, cname = "period")
  expect_equal(
    object = nrow(res),
    expected = 0
  )

  # Partial overlap.
  x <- 1:20
  y <- 11:30
  x_df <- data.frame(period = x)
  y_df <- data.frame(period = y)
  res <- get_ts_overlap(x_df = x_df, y_df = y_df, cname = "period")
  expect_equal(
    object = res[["period"]],
    expected = 11:20
  )

  expect_true(nrow(res) <= nrow(x_df))
  expect_true(nrow(res) <= nrow(y_df))

})

test_that("get_ts_overlap works with real data", {

  data_tb <- cell_224_065
  x_df <- data_tb[["x_df"]]
  y_df <- data_tb[["y_df"]]

  overlap <-
    data_tb |>
    dplyr::select(satelite_x, satelite_y, x_df, y_df) |>
    dplyr::mutate(
      obj = purrr::map2(
        .x = x_df,
        .y = y_df,
        .f = get_ts_overlap,
        cname = "period"
      )
    ) |>
    dplyr::mutate(
      expected = purrr::map2(
        .x = x_df,
        .y = y_df,
        .f = function(x_df, y_df) {
          dplyr::inner_join(
            x = x_df,
            y = y_df,
            by = "period"
          )
        }
      ) 
    ) |>
    dplyr::mutate(
      obj_nrow = purrr::map_int(
        .x = obj,
        .f = nrow
      ),
      expected_nrow = purrr::map_int(
        .x = expected,
        .f = nrow
      )
    ) |>
    dplyr::mutate(
      obj_ncol = purrr::map_int(
        .x = obj,
        .f = ncol
      ),
      expected_ncol= purrr::map_int(
        .x = expected,
        .f = ncol
      ),
      nrow_x = purrr::map_int(
        .x = x_df,
        .f = nrow
      ),
      nrow_y = purrr::map_int(
        .x = y_df,
        .f = nrow
      )
    )

  expect_equal(
    object = overlap[["obj_nrow"]],
    expected = overlap[["expected_nrow"]]
  )
  expect_equal(
    object = overlap[["obj_ncol"]],
    expected = overlap[["expected_ncol"]]
  )

  expect_true(all(nrow(overlap[["expected_ncol"]]) <= nrow(overlap[["nrow_x"]])))
  expect_true(all(nrow(overlap[["expected_ncol"]]) <= nrow(overlap[["nrow_y"]])))

})

test_that("predict_ci_01 works", {
  lm_ls <- test_lm[["lm_01_models"]][[1]]
  x_df <- test_lm[["x_df"]][[1]]
  #NOTE: Some models are missing. There wasn't enough data to produce a model
  #      for each month.
  #NOTE: These tests failed after updating the test data!
  #expect_true(length(lm_ls) == 10)
  #expect_true(sum(is.na(lm_ls)) == 0)
  expect_equal(
    object = length(lm_ls),
    expected = 12
  )
  expect_equal(
    object = sum(is.na(lm_ls)),
    expected = 6
  )
  expect_error(
    predict_ci_01(
      lm_ls = lm_ls,
      new_data = x_df,
      clevel = 0.95
    )
  )

  lm_ls <- test_lm[["lm_01_models"]][[2]]
  x_df <- test_lm[["x_df"]][[2]]
  expect_true(length(lm_ls) == 12)
  expect_true(sum(is.na(lm_ls)) == 0)
  res <-
    predict_ci_01(
      lm_ls = lm_ls,
      new_data = x_df,
      clevel = 0.95
    )
  expect_true(inherits(x = res, what = "list"))
  expect_true(length(res) == 12)
  expect_true(sum(is.na(res)) == 0)
  expect_true(all(vapply(
    X = res,
    FUN = inherits,
    FUN.VALUE = logical(1),
    what = "data.frame"
  )))

  lm_ls <- test_lm[["lm_01_models"]][[2]]
  lm_ls[[1]] <- NA
  x_df <- test_lm[["x_df"]][[2]]
  expect_true(length(lm_ls) == 12)
  expect_true(sum(is.na(lm_ls)) == 1)
  expect_error(
    predict_ci_01(
      lm_ls = lm_ls,
      new_data = x_df,
      clevel = 0.95
    )
  )
})
