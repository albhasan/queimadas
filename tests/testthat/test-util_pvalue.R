test_that("get_pvalues_from_lm12_params works", {
  #TODO:
})
test_that("get_pvalues_from_lm01_params works", {
  #TODO:
})

test_that("get_pvalue_breaks works", {
  obj <- get_pvalue_breaks()
  expect_true(inherits(x = obj, what = "tbl_df"))
  expect_equal(
    object = dim(obj),
    expected = c(10, 3)
  )
  expect_equal(
    object = colnames(obj),
    expected = c("pbreaks", "pcolors", "pnames")
  )
  expect_equal(
    object = sum(is.na(obj)),
    expected = 2
  )
})

test_that("classify_pvalues works", {

  n_pvalues <- 15
  dat_tb <- tibble::tibble(pvalue = rnorm(n_pvalues))
  breaks_tb <- get_pvalue_breaks()

  obj <-
    classify_pvalues(
      dat_tb = dat_tb,
      breaks_tb = breaks_tb,
      pvalue_col = pvalue
    )

  expect_equal(
    obj = dim(obj),
    expected = c(n_pvalues, 3)
  )

  expect_equal(
    obj = obj[["pvalue"]],
    expected = dat_tb[["pvalue"]]
  )

  obj_intervals <- obj[["pinterval"]]
  obj_intervals <- sort(unique(as.character(obj_intervals)))
  exp_intervals <- breaks_tb[["pnames"]]
  ext_intervals <- sort(unique(as.character(exp_intervals)))

  expect_true(
    all(obj_intervals %in% ext_intervals)
  )

})
