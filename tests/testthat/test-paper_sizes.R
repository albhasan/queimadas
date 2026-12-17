test_that("get_paper_size works", {
  expect_error(
    get_paper_size(name = "FAKE_SIZE", orientation = "ls")
  )
  expect_error(
    get_paper_size(name = "A4", orientation = "FAKE")
  )
  a4 <- get_paper_size (name = "A4", orientation = "ls")
  expect_equal(
    object = a4,
    expected = list(
        name = "A4",
        width = 297,
        height = 210,
        orientation = "ls",
        units = "mm"
      )
  )
  a4 <- get_paper_size (name = "A4", orientation = "pt")
  expect_equal(
    object = a4,
    expected = list(
        name = "A4",
        width = 210,
        height = 297,
        orientation = "pt",
        units = "mm"
      )
  )
})
