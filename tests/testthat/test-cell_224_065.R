test_that("Test data from cell_224_065", {
  #TODO: Why are there NAs in the predictions for 224_065 for february and march of 2017?

  data_tb <- cell_224_065

  # Test the number of overlaps between obsevations.
  overlap_tb <- 
    data_tb |>
    dplyr::select(satelite_x, satelite_y, x_df, y_df) |>
    dplyr::mutate(
      new_overlap = purrr::map2_int(
        .x = x_df,
        .y = y_df,
        .f = function(x_df, y_df) {
          nrow(dplyr::inner_join(
            x = x_df,
            y = y_df,
            by = "period"
          ))
        }
      )  
    )
  expect_equal(
    object = data_tb[["overlap_ts"]],
    expected = overlap_tb[["new_overlap"]]
  )

  # Test the number of monthly models.
  n_lm01 <- purrr::map_int(
    .x = data_tb[["lm_01_models"]],
    .f = length
  )
  expect_equal(
    object = n_lm01,
    expected = rep(x = 12, times = nrow(data_tb))
  )

  sat_x <- "AQUA_M-T"
  sat_y <- "NOAA-20"
  #path_row <- "224_065"
  #year <- 2017

  res <- 
    data_tb |>
    dplyr::filter(
      satelite_x == sat_x,
      satelite_y == sat_y
    ) |>
    dplyr::mutate(
      x_df = purrr::map(
        .x = x_df,
        .f = function(x_df) {
          colnames(x_df) <- c("period", "x")
          return(x_df)
        }
      ),
      y_df = purrr::map(
        .x = y_df,
        .f = function(y_df) {
          colnames(y_df) <- c("period", "y")
          return(y_df)
        }
      )
    ) |>
    dplyr::mutate(
      train_data = purrr::map2(
        .x = x_df,
        .y = y_df,
        .f = function(x_df, y_df){
          train_tb <-
            dplyr::inner_join(
              x = x_df,
              y = y_df,
              by = "period"
            )
          return(train_tb)
        }
      )
    ) |>
    dplyr::mutate(
      lm_obj = purrr::map(
        .x = train_data,
        .f = function(train_data) {
          lm_obj <-
            lm(
              formula = "y ~ x",
              data = dplyr::select(train_data, x, y)
            )
          return(lm_obj)
        }
      )
    ) |>
    dplyr::mutate(
      pred_tb = purrr::pmap(
        .l = list(lm_obj, x_df, y_df),
        .f = function(lm_obj, x_df, y_df) {
          period <- sort(unique(c(x_df[["period"]], y_df[["period"]])))
          pred_tb <- tibble::tibble(period = period)
          pred_tb <- 
            pred_tb |>
            dplyr::left_join(
              y = x_df,
              by = "period"
            ) |>
            dplyr::left_join(
              y = y_df,
              by = "period"
            )
          pred_tb["fit"] <- 
            predict(
              object = lm_obj,
              newdata = pred_tb["x"]
            )
          return(pred_tb)
        }
      )
    )

# TODO: Why don't they match?
#   res$pred_tb[[1]]
#   data_tb$forecast_12_df[[1]]

})
