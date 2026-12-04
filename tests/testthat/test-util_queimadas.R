test_that("get_queimadas_dates works", {
  #TODO:
})

test_that("get_modis_collections_dates works", {
  #TODO:
})

test_that("get_queimadas_web_table works", {
  m <- sprintf(fmt = "%02d" , 1:12)
  y <- 2001:2020
  p <- expand.grid(y, m)
  p["period"] <- paste(p[["Var1"]], p[["Var2"]], sep = "-")
  p <- sort(p[["period"]])

  fc_df <-
    data.frame(
      satelitex = rnorm(length(p)),
      satelitey = rnorm(length(p)),
      period = p,
      obs = rnorm(length(p)), 
      fit = rnorm(length(p)),
      lwr = rnorm(length(p)),
      upr = rnorm(length(p))
    )

  q_tb <- get_queimadas_web_table(fc_df)

  expect_true(inherits(x = q_tb, what = "tbl_df"))
  cnames <- c("year", paste0("m", m), "total")
  expect_equal(object = colnames(q_tb), expected = cnames)
  cyear <- c(y, "max", "mean", "min")
  expect_equal(object = q_tb[["year"]], expected = cyear)
  expect_equal(
    object = as.vector(vapply(X = q_tb, FUN = class, FUN.VALUE = character(1))),
    expected = c("character", rep("numeric", times = 13))
  )

})

test_that("get_queimadas_web_table_latex works", {
  #TODO:
})

test_that("get_file_path_row works", {
  #TODO:
})

test_that("ymv2yrmc works", {

  #---- Normal use case ----

  m <- sprintf(fmt = "%02d" , 1:12)
  y <- 2001:2020
  p <- expand.grid(y, m)
  v <- rnorm(nrow(p))
  ymv_df <- data.frame(
    y = p[["Var1"]],
    m = p[["Var2"]],
    v = v
  )
  ymv_df <- ymv_df[sample(nrow(ymv_df)), ]

  cyear <- "y"
  cmonth <- "m"
  cvalue <- "v"

  yrmc_df <-
    ymv2yrmc(
      data_df = ymv_df,
      cyear = cyear,
      cmonth = cmonth,
      cvalue = cvalue
    )

  expect_true(inherits(x = yrmc_df, what = "data.frame"))
  cnames <- c(cyear, paste0("m", m))
  expect_equal(object = colnames(yrmc_df), expected = cnames)
  expect_equal(object = yrmc_df[[cyear]], expected = y)
  expect_equal(
    object = as.vector(vapply(X = yrmc_df, FUN = class, FUN.VALUE = character(1))),
    expected = c(class(y), rep("numeric", times = length(m)))
  )

  # Test the order of the years. 
  expect_equal(
    object = yrmc_df[[cyear]],
    expected = y
  )

  # Test the order of the values.
  res <- as.vector(as.matrix(yrmc_df)[, 2:ncol(yrmc_df)])
  expect_equal(
    object = res,
    expected = v
  )



  #---- Test using character instead of numeric for the data column ----
  
  ymv_df["v"] = paste(round(ymv_df[["v"]], digits = 2), "+/-3")
  yrmc_df <-
    ymv2yrmc(
      data_df = ymv_df,
      cyear = cyear,
      cmonth = cmonth,
      cvalue = cvalue
    )
  cnames <- c(cyear, paste0("m", m))
  expect_equal(object = colnames(yrmc_df), expected = cnames)
  expect_equal(object = yrmc_df[[cyear]], expected = y)
  expect_equal(
    object = as.vector(vapply(X = yrmc_df, FUN = class, FUN.VALUE = character(1))),
    expected = c("integer", rep(x = "character", times = length(m)))
  )



  #---- Are there less 12-montsh of data? Then fill in the missing months! ----

  m <- sprintf(fmt = "%02d" , 1:7)
  y <- 2001:2020
  p <- expand.grid(y, m)
  v <- rnorm(nrow(p))
  ymv_df <- data.frame(
    y = p[["Var1"]],
    m = p[["Var2"]],
    v = v
  )

  cyear <- "y"
  cmonth <- "m"
  cvalue <- "v"

  yrmc_df <-
    ymv2yrmc(
      data_df = ymv_df,
      cyear = cyear,
      cmonth = cmonth,
      cvalue = cvalue
    )

  expect_true(inherits(x = yrmc_df, what = "data.frame"))
  expected_months <- sprintf("%02d", 1:12)
  expected_cnames <- c(cyear, paste0("m", expected_months))
  expect_equal(object = colnames(yrmc_df), expected = expected_cnames)
  expect_equal(object = yrmc_df[[cyear]], expected = y)
  expect_equal(
    object = unique(as.vector(vapply(X = yrmc_df, FUN = class, FUN.VALUE = character(1)))),
    expected = unique(c(class(y), rep("numeric", times = length(m))))
  )

  # Test the order of the values.
  res <- as.vector(as.matrix(yrmc_df)[, 2:8])
  expect_equal(
    object = res,
    expected = v
  )

})

test_that("get_queimadas_web_table2 works", {

  fc_ts <-
    data.frame(
      path_row = character(),
      overlap_ts = integer(),
      plot_lm01_data = integer()
    )

  expect_equal(
    object = get_queimadas_web_table2(fc_ts),
    expected = NA
  )

})
