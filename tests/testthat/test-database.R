test_that("load_to_database works", {
  table_name <- "fire_foci"
  test_dir <- tempdir()
  test_db <- tempfile(
    pattern = "fake-queimadas_",
    tmpdir = test_dir,
    fileext = ".sqlite"
  )
  test_file <- tempfile(
    pattern = "fake-queimadas_",
    tmpdir = test_dir,
    fileext = ".csv"
  )

  #NOTE: The given file is not a CSV.
  expect_error(
    load_to_database(
      db_con = DBI::dbConnect(
        drv = RSQLite::SQLite(),
        dbname = test_db
      ),
      file_paths = "/fake-directory/file.wrongext",
      c_types = "ddTcccccdnncd",
      table_name = table_name,
      disconnect = TRUE
    )
  )

  # An empty CSV if given, the database is created.
  file.create(test_file)
  suppressMessages(
    res <- load_to_database(
      db_con = DBI::dbConnect(
        drv = RSQLite::SQLite(),
        dbname = test_db
      ),
      file_paths = test_file,
      c_types = "ddTcccccdnncd",
      table_name = "fire_foci",
      disconnect = TRUE
    )
  )
  expect_true(file.exists(test_db))

  #NOTE: The database already exists because of the test above.
  if (file.exists(test_db)) {
    expect_error(
      suppressWarning(
        load_to_database(
          db_con = DBI::dbConnect(
            drv = RSQLite::SQLite(),
            dbname = test_db
          ),
          file_paths = test_file,
          c_types = "ddTcccccdnncd",
          table_name = table_name,
          disconnect = TRUE
        )
      )
    )
  }

  rm(test_db)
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
        table_name = "fire_foci",
        disconnect = TRUE
      )
    )
  )
  db_con <- DBI::dbConnect(drv = RSQLite::SQLite(), dbname = test_db)
  query <- paste0("SELECT COUNT(*) FROM ", table_name)
  result <- DBI::dbGetQuery(db_con, query)
  #NOTE: Count the number of lines in each CSV, remember to discount the title row.
  # find  /home/alber/Documents/github/queimadas/inst/extdata/sample_csv -type f -iname "*.csv" -exec wc -l {} \;
  expected_results <- as.integer((22 * 10) - 22)

  expect_equal(
    object = result[1, 1],
    expected = expected_results
  )
  rm(test_db)

})
