#' Read the results of each spatial unit
#'
#' @description
#' Read the aggredated data from the results for each spatial unit (grid cell,
#' biome, state).
#'
#' @param rds_dir a directory with the results (RDS files).
#' @param old_cname a character(1). Name of the column with the spatial
#' identifier (that will renamed to path_row for legacy reasons).
#'
#' @return a tibble.
#'
#' @export
#'
read_aggregated_data <- function(rds_dir, old_cname) {
  filepath <- NULL
  # Read the aggregated data for each cell in the grid.
  data_tb <-
    rds_dir |>
    list.files(
      pattern = "*.RDS$",
      full.names = TRUE
    ) |>
    tibble::as_tibble() |>
    dplyr::rename(filepath = "value") |>
    dplyr::mutate(
      data_tb = purrr::map(
        .x = filepath,
        .f = readRDS
      )
    ) |>
    tidyr::unnest(data_tb)

  stopifnot("No aggredated data was found!" = nrow(data_tb) > 0)

  stopifnot("Column name not found in data!" =
    any(old_cname %in% colnames(data_tb)))

  data_tb <- 
    data_tb |>
    #dplyr::rename(path_row = "biome")
    dplyr::rename(path_row = old_cname)

  return(data_tb)
}



#' Process lm12 data
#'
#' @description
#' Utilitray function. Process result data obtained from
#' `read_aggregated_data()`.
#'
#' @param data_tb a tibble.
#' @param grid_sf an sf object. Spatial units used during analysis.
#'
#' @return a tibble.
#'
#' @export
#'
process_lm12_data <- function(data_tb, grid_sf) {
  lm12 <- lm_12_model_param <- lm12_sp <- path_row <- NULL
  pvalue_tb <- rsquared_12 <- satelite_x <- satelite_y <- NULL

  data_lm12_tb <-
    data_tb |>
    dplyr::select(
      path_row, satelite_x, satelite_y,
      lm12 = rsquared_12,
      lm_12_model_param
    ) |>
    tidyr::unnest(lm12, names_sep = "_") |>
    dplyr::mutate(
    pvalue_tb = purrr::map(
        .x = lm_12_model_param,
        .f = get_pvalues_from_lm12_params,
        prefix = "lm12_"
      )
    ) |>
    tidyr::unnest(pvalue_tb) |>
    tidyr::nest(
      .by = tidyselect::all_of(x = c("satelite_x", "satelite_y")),
      .key = "lm12_sp",
    ) |>
    dplyr::mutate(
      lm12_sp = purrr::map(
        .x = lm12_sp,
        .f = function(lm12_sp, grid_sf) {
          dplyr::left_join(
            x = grid_sf,
            y = lm12_sp,
            by = "path_row"
          )
        },
        grid_sf = grid_sf
      )
    )

  return(data_lm12_tb)
}



#' @rdname process_lm12_data
#' @export
process_lm01_data <- function(data_tb, grid_sf) {

  lm01 <- lm_01_model_param <- lm01_month <- lm01_sp <- NULL
  month <- path_row <- pvalue_tb <- rsquared_01 <- NULL
  satelite_x <- satelite_y <- NULL
  data_lm01_tb <-
    data_tb |>
    dplyr::select(
      path_row, satelite_x, satelite_y,
      lm01 = rsquared_01,
      lm_01_model_param
    ) |>
    # Get the pvalues.
    dplyr::mutate(
    pvalue_tb = purrr::map(
        .x=  lm_01_model_param,
        .f = get_pvalues_from_lm01_params,
        prefix = "lm01_"
      )
    ) |>
    dplyr::mutate(
      lm01 = purrr::map(
        .x = lm01,
        .f = tibble::as_tibble
      )
    ) |>
    # Join the data in lm01 and pvalue_tb.
    dplyr::mutate(
      lm01 = purrr::map2(
        .x = lm01,
        .y = pvalue_tb,
        .f = function(lm01, pvalue_tb){
          if (nrow(pvalue_tb) == 0) {
            return(lm01)
          }
          return(dplyr::left_join(
            x = lm01,
            y = pvalue_tb,
            by = dplyr::join_by(month == month)
          ))
        }
      )
    ) |>
    dplyr::select(-pvalue_tb) |>
    tidyr::unnest(lm01, names_sep = "_") |>
    dplyr::mutate(
      lm01_month = stringr::str_sub(
        string = lm01_month,
        start = 7L,
        end = -1L
      )
    ) |>
    tidyr::nest(
      .by = tidyselect::all_of(x = c("satelite_x", "satelite_y")),
      .key = "lm01_sp",
    ) |>
    dplyr::mutate(
      lm01_sp = purrr::map(
        .x = lm01_sp,
        .f = sp_join_month,
        grid_sf = grid_sf
      )
    )

  return(data_lm01_tb)
}



#' Get and save r-squared figures 
#'
#' @description
#' Utilitary function. Produce and save the figures, both grids and histograms,
#' of the results.
#'
#' @param data_1201_tb a tibble. The results of joining the results from
#' `process_lm12_data` and `process_lm01_data`.
#' @param plot_size a list of plot parameters.
#' @param out_dir_figures a character(1). Path to a directory.
#'
#' @return a tibble.
#'
#' @export
#'
get_save_lm12_rsquared_grid_hist <- function(data_1201_tb, plot_size,
                                             out_dir_figures) {
  brstate_sf <- lm12_rsqr_adj <- lm12_sp <- satelite_x <- satelite_y <- NULL
  plot_lm12_rsqr_hist <- plot_lm12_rsqr_grid <- NULL
  data_lm12_rsqr_tb <-
    data_1201_tb |>
    dplyr::select(satelite_x, satelite_y, lm12_sp) |>
    # Plot lm12 r-squared grid.
    dplyr::mutate(
      plot_lm12_rsqr_grid = purrr::map(
        .x = lm12_sp,
        .f = get_plot_lm12_rsquared_grid,
        breaks_tb = get_rsquared_breaks(),
        var_rsquared = lm12_rsqr_adj,
        polygons_sf = brstate_sf,
        leg = FALSE
      )
    ) |>
    # Save lm12 r-squared grid.
    dplyr::mutate(
      path_plot_lm12_rsqr_grid = purrr::pmap_chr(
        .l = list(plot_lm12_rsqr_grid, satelite_x, satelite_y),
        .f = save_plot_lm12_rsquared_grid,
        #plot_size = plot_size_a5_ls,
        plot_size = plot_size,
        out_dir = out_dir_figures
      )
    ) |>
    # Plot lm12 r-squared histogram.
    dplyr::mutate(
      plot_lm12_rsqr_hist = purrr::map(
        .x = lm12_sp,
        .f = get_plot_lm12_rsquared_hist,
        breaks_tb = get_rsquared_breaks(),
        var_rsquared = lm12_rsqr_adj
      )
    ) |>
    # Save lm12 r-squared histogram.
    dplyr::mutate(
      path_plot_lm12_rsqr_grid = purrr::pmap_chr(
        .l = list(plot_lm12_rsqr_hist, satelite_x, satelite_y),
        .f = save_plot_lm12_rsquared_hist,
        #plot_size = plot_size_a5_ls,
        plot_size = plot_size,
        out_dir = out_dir_figures
      )
    )
  return(data_lm12_rsqr_tb)
}



#' @rdname get_save_lm12_rsquared_grid_hist
#' @export
get_save_lm01_rsquared_grid <- function(data_1201_tb, plot_size,
                                        out_dir_figures) {
  brstate_sf <- lm01_month <- lm01_rsqr_adj <- lm01_sp <- NULL
  plot_lm01_rsqr_grid <- satelite_x <- satelite_y <- NULL
  data_lm01_rsqr_grid_tb <-
    data_1201_tb |>
    dplyr::select(satelite_x, satelite_y, lm01_sp) |>
    # Plot lm01 r-squared grid.
    dplyr::mutate(
      plot_lm01_rsqr_grid = purrr::map(
        .x = lm01_sp,
        .f = get_plot_lm01_rsquared_grid,
        breaks_tb = get_rsquared_breaks(),
        var_rsquared = lm01_rsqr_adj,
        polygons_sf = brstate_sf,
        leg = FALSE
      )
    ) |>
    dplyr::select(satelite_x, satelite_y, plot_lm01_rsqr_grid) |>
    tidyr::unnest(plot_lm01_rsqr_grid) |>
    dplyr::select(satelite_x, satelite_y, plot_lm01_rsqr_grid, lm01_month) |>
    # Save lm01 r-squared grid.
    dplyr::mutate(
      path_plot_lm01_rsqr_grid = purrr::pmap_chr(
        .l = list(plot_lm01_rsqr_grid, lm01_month, satelite_x, satelite_y),
        .f = save_plot_lm01_rsquared_grid,
        #plot_size = plot_size_a5_ls,
        plot_size = plot_size,
        out_dir = out_dir_figures
      )
    )
  return(data_lm01_rsqr_grid_tb)
}




#' @rdname get_save_lm12_rsquared_grid_hist
#' @export
get_save_lm01_rsquared_hist <- function(data_1201_tb, plot_size,
                                        out_dir_figures) {

  lm01_month <- lm01_rsqr_adj <- lm01_sp <- NULL
  plot_lm01_rsqr_hist <- plot_lm01_rsquared_hist <- NULL
  satelite_x <- satelite_y <- NULL

  data_lm01_rsqr_hist_tb <-
    data_1201_tb |>
    dplyr::select(satelite_x, satelite_y, lm01_sp) |>
    # Plot the histogram of r-squared of lm01.
    dplyr::mutate(
      plot_lm01_rsqr_hist = purrr::map(
        .x = lm01_sp,
        .f = get_plot_lm01_rsquared_hist,
        breaks_tb = get_rsquared_breaks(),
        var_rsquared = lm01_rsqr_adj
      )
    ) |>
    dplyr::select(satelite_x, satelite_y, plot_lm01_rsqr_hist) |>
    tidyr::unnest(plot_lm01_rsqr_hist) |>
    dplyr::select(satelite_x, satelite_y, plot_lm01_rsquared_hist, lm01_month) |>
    # Save the histogram of r-squared of lm01.
    dplyr::mutate(
      path_plot_lm01_rsqr_hist = purrr::pmap_chr(
        .l = list(plot_lm01_rsquared_hist, lm01_month , satelite_x, satelite_y),
        .f = save_plot_lm01_rsquared_hist,
        #plot_size = plot_size_a5_ls,
        plot_size = plot_size,
        out_dir = out_dir_figures
      )
    )
  return(data_lm01_rsqr_hist_tb)
}



#' @rdname get_save_lm12_rsquared_grid_hist
#' @export
get_save_lm12_pvalue_intercept_grid_hist <- function(data_1201_tb, plot_size,
                                                     out_dir_figures) {
  brstate_sf <- lm12_pvalue_intercept <- lm12_sp <- pvalue_breaks_tb <- NULL
  plot_lm12_pvalue_intercept_hist <- plot_lm12_pvalue_intercept_grid <- NULL
  satelite_x <- satelite_y <- NULL
  data_lm12_pvalue_intercept_tb <-
    data_1201_tb |>
    dplyr::select(satelite_x, satelite_y, lm12_sp) |>
    dplyr::mutate(
      plot_lm12_pvalue_intercept_grid = purrr::map(
        .x = lm12_sp,
        .f = get_plot_lm12_pvalues_grid,
        breaks_tb = pvalue_breaks_tb,
        var_pvalue = lm12_pvalue_intercept,
        polygons_sf = brstate_sf,
        leg = FALSE
      ),
      plot_lm12_pvalue_intercept_hist = purrr::map(
        .x = lm12_sp,
        .f = get_plot_lm12_pvalues_hist,
        breaks_tb = pvalue_breaks_tb,
        var_pvalue = lm12_pvalue_intercept
      )
    ) |>
    dplyr::mutate(
      path_plot_lm12_pvalue_intercept_grid = purrr::pmap_chr(
        .l = list(plot_lm12_pvalue_intercept_grid, satelite_x, satelite_y),
        .f = save_plot_lm12_pvalue_intercept_grid,
        #plot_size = plot_size_a5_ls,
        plot_size = plot_size,
        out_dir = out_dir_figures
      ),
      path_plot_lm12_pvalue_intercept_hist = purrr::pmap_chr(
        .l = list(plot_lm12_pvalue_intercept_hist, satelite_x, satelite_y),
        .f = save_plot_lm12_pvalue_intercept_histogram,
        #plot_size = plot_size_a5_ls,
        plot_size = plot_size,
        out_dir = out_dir_figures
      )
    )
  return(data_lm12_pvalue_intercept_tb)
}


#' @rdname get_save_lm12_rsquared_grid_hist
#' @export
get_save_lm12_pvalue_slope_grid_hist <- function(data_1201_tb, plot_size,
                                                 out_dir_figures) {
  brstate_sf <- lm12_pvalue_slope <- lm12_sp <- NULL
  plot_lm12_pvalue_slope_hist <- plot_lm12_pvalue_slope_grid <- NULL
  pvalue_breaks_tb <- satelite_x <- satelite_y <- NULL
  # Plot pvalues lm12 slope.
  data_lm12_pvalue_slope_tb <-
    data_1201_tb |>
    dplyr::select(satelite_x, satelite_y, lm12_sp) |>
    dplyr::mutate(
      plot_lm12_pvalue_slope_grid = purrr::map(
        .x = lm12_sp,
        .f = get_plot_lm12_pvalues_grid,
        breaks_tb = pvalue_breaks_tb,
        var_pvalue = lm12_pvalue_slope,
        polygons_sf = brstate_sf,
        leg = FALSE
      ),
      plot_lm12_pvalue_slope_hist = purrr::map(
        .x = lm12_sp,
        .f = get_plot_lm12_pvalues_hist,
        breaks_tb = pvalue_breaks_tb,
        var_pvalue = lm12_pvalue_slope
      )
    ) |>
    dplyr::mutate(
      path_plot_lm12_pvalue_slope_grid = purrr::pmap_chr(
        .l = list(plot_lm12_pvalue_slope_grid, satelite_x, satelite_y),
        .f = save_plot_lm12_pvalue_slope_grid,
        #plot_size = plot_size_a5_ls,
        plot_size = plot_size,
        out_dir = out_dir_figures
      ),
      path_plot_lm12_pvalue_slope_hist = purrr::pmap_chr(
        .l = list(plot_lm12_pvalue_slope_hist, satelite_x, satelite_y),
        .f = save_plot_lm12_pvalue_slope_histogram,
        #plot_size = plot_size_a5_ls,
        plot_size = plot_size,
        out_dir = out_dir_figures
      )
    )
  return(data_lm12_pvalue_slope_tb)
}



#' Get a linear model equation as text
#'
#' @param data_tb a tibble with 3 columns: two for x and y satellite names and 
#' another for lm objects.
#'
#' @return tibble the input column with the required 3 columns and a new one
#' (character(1)) with the model equation.
#'
#' @export
#'
get_lm12_equations <- function(data_tb) {
  lm12_eq <- lm_12_models <- path_row <- satelite_x <- satelite_y <- NULL
  stopifnot(
    "Required columns are missing from data frame!" = 
    all(c("satelite_x", "satelite_y", "path_row", "lm_12_models") %in%
      colnames(data_tb))
  )
  res <-
    data_tb |>
    dplyr::select(satelite_x, satelite_y, path_row, lm_12_models) |>
    dplyr::mutate(
      lm12_eq = purrr::map_chr(
        .x = lm_12_models,
        .f = get_lm_equation,
        dig = 3
      )
    ) |>
    dplyr::select(satelite_x, satelite_y, path_row, lm12_eq)
  return(res)
}



#' Build a forecast time series.
#'
#' @description
#' Given tibbles for the observations and their forecast, prepare a new data
#' frame on which the original observations are preserved and the empty ones
#' are filled with forecasted values.
#'
#' @param x_df,y_df a data frame with observations.
#' @param forecast_df a data frame with the results of fitting a linear
#' model `y ~ x` and use it to forecast the x values.
#'
#' @return a tibble with the x & y observations with additional columns
#' (prefixed with `ts`).
#'
#' @export
#'
build_forecast_ts <- function(x_df, y_df, forecast_df) {
  period <- n.x <- n.y <- fit <- lwr <- upr <- y <- NULL
  stopifnot("Data mismatch!" = nrow(x_df) == nrow(forecast_df))
  plot_data_tb <-
    tibble::tibble(
      period  = sort(unique(c(x_df[["period"]], y_df[["period"]])))
    ) |>
    dplyr::left_join(
      y = dplyr::bind_cols(x_df, forecast_df),
      by = dplyr::join_by(period)
    ) |>
    dplyr::left_join(
      y = y_df ,
      by = dplyr::join_by(period)
    ) |>
    dplyr::select(period, x = n.x, y = n.y, fit, lwr, upr) |> 
    dplyr::mutate(
      ts_value = dplyr::if_else(
        condition = is.na(y),
        # Avoid negative predictions.
        true = pmax(0, fit, na.rm = TRUE),
        false = y
      )
    ) |>
    dplyr::mutate(
      ts_type = dplyr::if_else(
        condition = is.na(y),
        true = "Forecasted",
        false = "Observed"
      )
    ) |>
    dplyr::mutate(
      ts_lwr = dplyr::if_else(
        condition = is.na(y),
        # Avoid negative confidence intervals.
        # NOTE: pmax is the vectorized version of max.
        true = pmax(0, lwr, na.rm = TRUE),
        false = y
      )
    ) |>
    dplyr::mutate(
      ts_upr = dplyr::if_else(
        condition = is.na(y),
        # Avoid negative confidence intervals.
        # NOTE: pmax is the vectorized version of max.
        true = pmax(0, upr, na.rm = TRUE),
        false = y
      )
    )
  return(plot_data_tb)
}

