test_that("get_base_file_name works", {
  fnames <- 
    c(
      "/home/alber/Documents/results/r_packages/queimadas/cell_ts/active-fires_233_067.RDS",
      "~/Documents/results/r_packages/queimadas/cell_ts/active-fires_233_067.RDS",
      "~/Documents/results/r_packages/queimadas/cell_ts/active-fires_233_067"
    )
  exp <- c("active-fires_233_067", "active-fires_233_067", "active-fires_233_067")
  res <- character(length = length(fnames))
  for (i in seq_along(fnames)) {
    res[i] <- get_base_file_name(fnames[i])
  }

  expect_equal(
    object = res,
    expected = exp
  )
})

test_that("find_interval_name works", {

  #NOTE: Breaks points MUST be non-decreasing!
  expect_equal(
    obj = get_pvalue_breaks()[["pbreaks"]],
    expected = sort(get_pvalue_breaks()[["pbreaks"]])
  )
  expect_equal(
    obj = get_rsquared_breaks()[["pbreaks"]],
    expected = sort(get_rsquared_breaks()[["pbreaks"]])
  )

  b_tb <- get_pvalue_breaks()
  x <- b_tb[["pbreaks"]]
  breaks <- b_tb[["pbreaks"]]
  bnames <- b_tb[["pnames"]]
  res <- find_interval_name(x, breaks, bnames)

  expect_equal(
    object = length(res),
    expected = length(x)
  )
  expect_equal(
    object = res,
    expected = bnames
  )

  #NOTE: Remove a bit starting at the 2nd limit of the interval and go on.
  x <- c(-1.1, -0.2, -0.06, -0.02, 0.009, 0.04, 0.09, 0.9, 99999999)
  expect_equal(
    obj = findInterval(x = x, vec = b_tb[["pbreaks"]]),
    expected = 1:9
  )
  res <- find_interval_name(x, breaks, bnames)
  expect_equal(
    obj = res,
    expected = b_tb[["pnames"]][1:9]
  )

  #NOTE: Add a bit starting at the 1st limit of the interval and go on.
  x <- c(-9999, -0.99, -0.09, -0.04, -0.009, 0.011, 0.051, 0.11, 1.1)
  expect_equal(
    obj = findInterval(x = x, vec = b_tb[["pbreaks"]]),
    expected = 1:9
  )
  res <- find_interval_name(x, breaks, bnames)
  expect_equal(
    obj = res,
    expected = b_tb[["pnames"]][1:9]
  )

  x <- rnorm(17)
  res <- find_interval_name(x, breaks, bnames)
  expect_equal(
    object = length(res),
    expected = length(x)
  )

  x <- c(Inf, -Inf)
  res <- find_interval_name(x, breaks, bnames)
  expect_equal(
    object = res,
    expected = rep(NA_character_, times = length(x))
  )

})

test_that("is_made_of_na works", {
  expect_true(is_made_of_na(NA))
  expect_true(is_made_of_na(c(NA, NA, NA, NA, NA)))

  x = list(one = NA, two = NA, three = NA)
  expect_true(is_made_of_na(x))

  x = data.frame(one = NA, two = NA, three = NA)
  expect_true(is_made_of_na(x))

  expect_false(is_made_of_na(1))
  expect_false(is_made_of_na(c(1, NA)))
  expect_false(is_made_of_na(c(NA, 1, NA)))
  expect_false(is_made_of_na(list(1, list(NA))))
  expect_false(is_made_of_na(list(1, list(1, NA))))

  expect_false(is_made_of_na(data.frame(NA, 1, NA)))
  expect_false(is_made_of_na(data.frame(1, list(NA))))
  expect_false(is_made_of_na(data.frame(1, list(1, NA))))

  x = list(
    anlm = lm(formula = "x ~ y", data = data.frame(x = rnorm(10), y = rnorm(10))),
    another = NA
  )
  expect_false(is_made_of_na(x))
})
