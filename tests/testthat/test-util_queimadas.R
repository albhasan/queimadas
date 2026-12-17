test_that("get_queimadas_dates works", {
  #TODO:
})

test_that("get_modis_collections_dates works", {
  #TODO:
})



test_that("get_queimadas_web_table works", {
  m <- 1:12
  y <- 2001:2020
  p <- create_period(years = y, months = m)
  m <- sprintf(fmt = "%02d" , 1:12)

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
 
  realpath <- "/mnt/data/data_alber/data/shared/treeslabhpz840/figures_R/s11/cell_lm/active-fires_224_065_lm.RDS"
  expect_equal(
    object = get_file_path_row(realpath),
    expected = "224_065"
  )

  realpath <- "/mnt/data/data_alber/data/shared/treeslabhpz840/figures_R/s11/cell_lm/active-fires_224_065.RDS"
  expect_equal(
    object = get_file_path_row(realpath),
    expected = "224_065"
  )

  fakepath <- "/fake_path/active-fires_224_065_lm.RDS"
  expect_equal(
    object = get_file_path_row(fakepath),
    expected = "224_065"
  )

  fakepath <- "/fake_path/active-fires_2240_0650lm.RDS"
  expect_warning(get_file_path_row(fakepath))
  suppressWarnings(
    expect_equal(
      object = get_file_path_row(fakepath),
      expected = NA_character_
    )
  )

  fakepath <- "/fake_path/active-fires_XXX_XXX_lm.RDS"
  expect_warning(get_file_path_row(fakepath))
  suppressWarnings(
    expect_equal(
      object = get_file_path_row(fakepath),
      expected = NA_character_
    )
  )

  fakepath <- "/fake_path/active-fires_lm.RDS"
  expect_warning(get_file_path_row(fakepath))
  suppressWarnings(
    expect_equal(
      object = get_file_path_row(fakepath),
      expected = NA_character_
    )
  )

  fakepath <- "/fake_path/active-fires_NA_lm.RDS"
  expect_warning(get_file_path_row(fakepath))
  suppressWarnings(
    expect_equal(
      object = get_file_path_row(fakepath),
      expected = NA_character_
    )
  )

})



test_that("get_file_state works", {

  realpath <- "/mnt/data/data_alber/data/shared/treeslabhpz840/figures_R/s11/cell_lm/active-fires_SP_lm.RDS"
  expect_equal(
    object = get_file_state(realpath),
    expected = "SP"
  )

  realpath <- "/mnt/data/data_alber/data/shared/treeslabhpz840/figures_R/s11/cell_lm/active-fires_SP.RDS"
  expect_equal(
    object = get_file_state(realpath),
    expected = "SP"
  )

  realpath <- "/mnt/data/data_alber/data/shared/treeslabhpz840/figures_R/s11/cell_lm/active-fires_224_065_lm.RDS"
  expect_warning(get_file_state(realpath))
  suppressWarnings(
    expect_equal(
      object = get_file_state(realpath),
      expected = NA_character_
    )
  )

  # NOTE: Fake state doesn't raise a warning.
  fakepath <- "/fake_path/active-fires_NA_lm.RDS"
  expect_equal(
    object = get_file_state(fakepath),
    expected = "NA"
  )

  # NOTE: Double state only returns the first one.
  fakepath <- "/fake_path/active-fires_SP_AM_lm.RDS"
  expect_equal(
    object = get_file_state(fakepath),
    expected = "SP"
  )

  # NOTE: Funtiosn return only first two letter of state's name.
  fakepath <- "/fake_path/active-fires_SPX_lm.RDS"
  expect_equal(
    object = get_file_state(fakepath),
    expected = "SP"
  )

  fakepath <- "/fake_path/active-fires_S_lm.RDS"
  expect_warning(get_file_state(fakepath))
  suppressWarnings(
    expect_equal(
      object = get_file_state(fakepath),
      expected = NA_character_
    )
  )

})

test_that("get_file_biome works", {

  realpath <- "/mnt/data/data_alber/data/shared/treeslabhpz840/figures_R/s11/cell_lm/active-fires_AA_lm.RDS"
  expect_equal(
    object = get_file_biome(realpath),
    expected = "AA"
  )

  realpath <- "/mnt/data/data_alber/data/shared/treeslabhpz840/figures_R/s11/cell_lm/active-fires_AA.RDS"
  expect_equal(
    object = get_file_biome(realpath),
    expected = "AA"
  )

  realpath <- "/mnt/data/data_alber/data/shared/treeslabhpz840/figures_R/s11/cell_lm/active-fires_224_065_lm.RDS"
  expect_warning(get_file_biome(realpath))
  suppressWarnings(
    expect_equal(
      object = get_file_biome(realpath),
      expected = NA_character_
    )
  )

  # NOTE: Fake biome doesn't raise a warning.
  fakepath <- "/fake_path/active-fires_NA_lm.RDS"
  expect_equal(
    object = get_file_biome(fakepath),
    expected = "NA"
  )

  # NOTE: Double biome only returns the first one.
  fakepath <- "/fake_path/active-fires_AA_MC_lm.RDS"
  expect_equal(
    object = get_file_biome(fakepath),
    expected = "AA"
  )

  # NOTE: Funtiosn return only first two letter of biome's name.
  fakepath <- "/fake_path/active-fires_AAA_lm.RDS"
  expect_equal(
    object = get_file_biome(fakepath),
    expected = "AA"
  )

  fakepath <- "/fake_path/active-fires_S_lm.RDS"
  expect_warning(get_file_biome(fakepath))
  suppressWarnings(
    expect_equal(
      object = get_file_biome(fakepath),
      expected = NA_character_
    )
  )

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

  y <- 2019:2022
  m <- 1:12
  lett <- letters[1:5]
  period <- 
    sort(
      apply(
        X = expand.grid(y, sprintf("%02d", m)),
        MARGIN = 1,
        FUN = paste,
        collapse="-"
      )
    )
  fc_ts <-
    tibble::tibble(expand.grid(
      pr = lett,
      per = period
    ))
  fc_ts <-
    fc_ts |>
    dplyr::mutate(
      satx = "satelite_x",
      saty = "satelite_y"
    )
  fc_ts["obs"] <- round(100 + (10 * rnorm(n = nrow(fc_ts), sd = 3)))
  fc_ts["prd"] <- fc_ts[["obs"]] + (5 * rnorm(n = nrow(fc_ts), sd = 1))
  res <-
    get_queimadas_web_table2(
      fc_ts = fc_ts,
      path_row = pr,
      period = per,
      ts_value = obs,
      ts_upr = prd
    )

  expect_equal(
    obj = ncol(res),
    expected = 14
  )
  expect_equal(
    obj = colnames(res),
    expected = c("pr", "y", paste0("m", sprintf("%02d", 1:12)))
  )
  expect_equal(
    obj = nrow(res),
    expected = length(y) * length(lett)
  )

  fc_ts <- dplyr::arrange(fc_ts, pr, per, satx, saty)
  fc_ts_january <-
    fc_ts |>
    dplyr::filter(per %in% paste0(y, "-01")) |>
    dplyr::pull(obs)
  expect_equal(
    obj = as.integer(stringr::str_sub(res[["m01"]], start = 1L, end = 3L)),
    expected = fc_ts_january
  )

  fc_ts_december <-
    fc_ts |>
    dplyr::filter(per %in% paste0(y, "-12")) |>
    dplyr::pull(obs)
  expect_equal(
    obj = as.integer(stringr::str_sub(res[["m12"]], start = 1L, end = 3L)),
    expected = fc_ts_december
  )

  fc_ts_august <-
    fc_ts |>
    dplyr::filter(per %in% paste0(y, "-08")) |>
    dplyr::pull(obs)
  expect_equal(
    obj = as.integer(stringr::str_sub(res[["m08"]], start = 1L, end = 3L)),
    expected = fc_ts_august
  )

})


test_that("creaste_period works", {

  p2001 <- paste(2001, sprintf("%02d", 1:12), sep = "-")
  p2002 <- paste(2002, sprintf("%02d", 1:12), sep = "-")
  p2003 <- paste(2003, sprintf("%02d", 1:12), sep = "-")

  expect_equal(
    obj = create_period( years = 2001, months = 1:12),
    expected = p2001
  )
  expect_equal(
    obj = create_period( years = 2001:2003, months = 1:12),
    expected = c(p2001, p2002, p2003)
  )
  expect_equal(
    obj = create_period( years = c(2001, 2003), months = 1:12),
    expected = c(p2001, p2003)
  )
  expect_equal(
    obj = create_period( years = c(2001, 2003), months = 1:8),
    expected = c(p2001[1:8], p2003[1:8])
  )

})
