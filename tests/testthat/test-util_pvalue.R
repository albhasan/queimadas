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
