
test_that("get_brazil works", {

  table_name <- "fire_foci"
  test_dir <- tempdir()
  test_db <- tempfile(
    pattern = "fake-queimadas1_",
    tmpdir = test_dir,
    fileext = ".sqlite"
  )
  csv_dir <- system.file("extdata", "sample_csv", package = "queimadas")
  csv_files <-
    list.files(
      path = csv_dir,
      pattern = "*csv",
      recursive = TRUE,
      full.names = TRUE
    )
  db_con <- DBI::dbConnect(drv = RSQLite::SQLite(), dbname = test_db)
  suppressWarnings(
    suppressMessages(
      load_to_database(
        db_con = db_con,
        file_paths = csv_files,
        c_types = "ddTcccccdnncd",
        table_name = table_name,
        disconnect = TRUE
      )
    )
  )

  db_con <- DBI::dbConnect(drv = RSQLite::SQLite(), dbname = test_db)
  res <- 
    get_brazil(
      db_con = db_con,
      table_name = table_name
    ) |>
    dplyr::collect()
  DBI::dbDisconnect(db_con)
  db_con <- DBI::dbConnect(drv = RSQLite::SQLite(), dbname = test_db)
  area_industrial_tb <-
    db_con |>
    dplyr::tbl(table_name) |>
    dplyr::collect() |>
    dplyr::filter(id_area_industrial != 0)
  DBI::dbDisconnect(db_con)

  expect_equal(
    object = nrow(res),
    #NOTE: There is one area industrial in the data.
    expected = 198 - nrow(area_industrial_tb)
  )

  rm(test_db)
})

test_that("get_brazil_year_month works", {
  # TODO:
})

test_that("get_brazil_month works", {
  # TODO:
})

test_that("get_sat_pairs works", {

  data_tb <-
    tibble::tribble(
      ~period, ~satelite, ~n,
      "1998-06", "ATSR",    444,
      "1998-06", "NOAA-12", 3551,
      "1998-07", "ATSR",    870,
      "1998-07", "NOAA-12", 8067,
      "1998-08", "ATSR",    5545,
      "1998-08", "NOAA-12", 35551,
      "1998-09", "ATSR",    5220,
      "1998-09", "NOAA-12", 41976,
      "1998-10", "ATSR",    2602,
      "1998-10", "NOAA-12", 23499
    )

  ref_satellite <- c(
    previous  = "NOAA-12",
    current   = "AQUA_M-T",
    candidate = "NPP-375-M",
    candidate = "NPP-375-T",
    candidate = "NPP-375-PM",
    candidate = "NPP-375",
    candidate = "ATSR"
  )

  expected_tb <-
    tibble::tribble(
      ~satelite_x, ~satelite_y,
      "NOAA-12", "ATSR"
    )

  expect_equal(
    object = get_sat_pairs(data_tb = data_tb, satellites = ref_satellite),
    expected = expected_tb
  )

})

test_that("get_brazil_year_month_cell works", {
  # TODO:
  # NOTE: This test would required a db connection. The actual DB is large.
})
test_that("get_brazil_year_month_state works", {
  # TODO:
  # NOTE: This test would required a db connection. The actual DB is large.
})
test_that("get_brazil_year_month_biome works", {
  # TODO:
  # NOTE: This test would required a db connection. The actual DB is large.
})
