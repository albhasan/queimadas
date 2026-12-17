test_that("get_rsquared_breaks works", {
  obj <- get_rsquared_breaks()
  expect_true(inherits(x = obj, what = "tbl_df"))
  expect_equal(
    object = dim(obj),
    expected = c(14, 3)
  )
  expect_equal(
    object = colnames(obj),
    expected = c("rbreaks", "rcolors", "rnames")
  )
  expect_equal(
    object = sum(is.na(obj)),
    expected = 2
  )
})

test_that("classify_rsquared works", {
  n_rsquared <- 15
  dat_tb <- tibble::tibble(rsquared = rnorm(n_rsquared))
  breaks_tb <- get_rsquared_breaks()

  obj <-
    classify_rsquared(
      data_tb = dat_tb,
      breaks_tb = breaks_tb,
      rsquared_col= rsquared
    )

  expect_equal(
    obj = dim(obj),
    expected = c(n_rsquared, 3)
  )

  expect_equal(
    obj = obj[["rsquared"]],
    expected = dat_tb[["rsquared"]]
  )

  obj_intervals <- obj[["rinterval"]]
  obj_intervals <- sort(unique(as.character(obj_intervals)))
  exp_intervals <- breaks_tb[["rnames"]]
  ext_intervals <- sort(unique(as.character(exp_intervals)))

  expect_true(
    all(obj_intervals %in% ext_intervals)
  )
})
