###############################################################################
# PROCESS THE RESULTS OF THE REGRESSIONS BY BIOME.
# CRATE PLOTS AND TABLES.
# EXTRACT THE R2 AND PLOT THEM.
###############################################################################
library(dplyr)
library(ggplot2)
library(purrr)
library(sf)
library(stringr)
library(tidyr)

library(queimadas)



#---- Configuration ----

rds_dir <-
  "/home/alber/Documents/github/slides/queimadas/slides/figures_R/s14/cell_lm"
stopifnot("Directory with RDS files not found!" = dir.exists(rds_dir))

# grid_gpkg <-
#   "/home/alber/Documents/data/r_packages/queimadas/grade_tm_util.gpkg"
# stopifnot("Grid geopackages file not found!" = file.exists(grid_gpkg))

out_dir <- "/home/alber/Documents/github/slides/queimadas/slides/figures_R/s15"
stopifnot("Output directory not found!" = dir.exists(out_dir))

plot_size_a5_ls <- get_paper_size(name = "A5", orientation = "ls")

# Breaks used for ploting data.
pvalue_breaks_tb <- get_pvalue_breaks() 


#---- Script ----

# Ensure directories  exist.
out_dir_figures <- file.path(out_dir, "figures")
out_dir_tables <- file.path(out_dir, "tables")
if (dir.exists(out_dir_figures) == FALSE){
  dir.create(out_dir_figures)
}
if (dir.exists(out_dir_tables) == FALSE){
  dir.create(out_dir_tables)
}

# Read the spatial grid.
# NOTE: workaround!
grid_sf <-
  queimadas::biomes_sf |>
  dplyr::select(path_row = abbrev_biome)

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
  tidyr::unnest(data_tb) |>
  #NOTE: workaround!
  dplyr::rename(path_row = "biome")

# Process the lm12 data.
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

# Process the lm01 data.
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

# Merge lm12 & lm01 tibbles.
data_1201_tb <-
  dplyr::left_join(
    x = data_lm01_tb,
    y = data_lm12_tb,
    by = dplyr::join_by(satelite_x == satelite_x, satelite_y == satelite_y)
  )
rm(data_lm01_tb)
rm(data_lm12_tb)
rm(data_tb)

# Recode the r-squared and p-values into classes.

brstate_sf <- queimadas::brstate_sf

#---- Plot r-squared lm12 ----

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
      plot_size = plot_size_a5_ls,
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
      plot_size = plot_size_a5_ls,
      out_dir = out_dir_figures
    )
   )

#---- Plot r-squared lm01 ----

# Plot r-squared grid lm01.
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
      plot_size = plot_size_a5_ls,
      out_dir = out_dir_figures
    )
  )

# Plot r-squared hist lm01.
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
      plot_size = plot_size_a5_ls,
      out_dir = out_dir_figures
    )
  )

#---- Plot pvalues lm12 ----

# Plot pvalues lm12 intercept.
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
       plot_size = plot_size_a5_ls,
       out_dir = out_dir_figures
     ),
     path_plot_lm12_pvalue_intercept_hist = purrr::pmap_chr(
       .l = list(plot_lm12_pvalue_intercept_hist, satelite_x, satelite_y),
       .f = save_plot_lm12_pvalue_intercept_histogram,
       plot_size = plot_size_a5_ls,
       out_dir = out_dir_figures
     )
  )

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
       plot_size = plot_size_a5_ls,
       out_dir = out_dir_figures
     ),
     path_plot_lm12_pvalue_slope_hist = purrr::pmap_chr(
       .l = list(plot_lm12_pvalue_slope_hist, satelite_x, satelite_y),
       .f = save_plot_lm12_pvalue_slope_histogram,
       plot_size = plot_size_a5_ls,
       out_dir = out_dir_figures
     )
  )


#---- Plot pvalues lm01 ----


data_lm01_pvalue <-
  data_1201_tb |>
  dplyr::select(satelite_x, satelite_y, lm01_sp) |>
  dplyr::mutate(
    plot_lm01_pvalue_grid = purrr::map(
      .x = lm01_sp,
      .f = get_plot_lm01_pvalues_grid,
      breaks_tb = pvalue_breaks_tb,
      var_pvalue_intercept = lm01_lm01_pvalue_intercept,
      var_pvalue_slope = lm01_lm01_pvalue_slope,
      polygons_sf = brstate_sf,
      leg = FALSE
    )
  ) |>
  dplyr::mutate(
    plot_lm01_pvalue_hist = purrr::map(
      .x = lm01_sp,
      .f = get_plot_lm01_pvalues_hist,
      breaks_tb = pvalue_breaks_tb,
      var_pvalue_intercept = lm01_lm01_pvalue_intercept,
      var_pvalue_slope = lm01_lm01_pvalue_slope
    )
  )


# Plot the grid of the pvalues (intercept & slope) for the lm12 models.
data_lm01_pvalue_grid_tb <-
  data_lm01_pvalue |>
  dplyr::select(satelite_x, satelite_y, plot_lm01_pvalue_grid) |>
  tidyr::unnest(plot_lm01_pvalue_grid) |>
  #TODO: check why the plot column doesn't have the "_grid"" suffix.
  dplyr::rename(
      plot_lm01_pvalue_intercept_grid = plot_lm01_pvalue_intercept,
      plot_lm01_pvalue_slope_grid = plot_lm01_pvalue_slope
  ) |>
  dplyr::mutate(
    path_plot_lm01_pvalue_intercept_grid = purrr::pmap_chr(
      .l = list(plot_lm01_pvalue_intercept_grid, lm01_month,
          satelite_x, satelite_y),
      .f = save_plot_lm01_pvalue_intercept_grid,
      plot_size = plot_size_a5_ls,
      out_dir = out_dir_figures
    ),
    path_plot_lm01_pvalue_slope_grid = purrr::pmap_chr(
      .l = list(plot_lm01_pvalue_slope_grid, lm01_month,
          satelite_x, satelite_y),
      .f = save_plot_lm01_pvalue_slope_grid,
      plot_size = plot_size_a5_ls,
      out_dir = out_dir_figures
    )
  )


# Plot the histograms of the pvalues (intercept & slope) for the lm12 models.
data_lm01_pvalue_hist_tb <-
  data_lm01_pvalue |>
  dplyr::select(satelite_x, satelite_y, plot_lm01_pvalue_hist) |>
  tidyr::unnest(plot_lm01_pvalue_hist) |>
  dplyr::mutate(
    path_plot_lm01_pvalue_intercept_hist = purrr::pmap_chr(
      .l = list(plot_lm01_pvalue_intercept_hist, lm01_month,
          satelite_x, satelite_y),
      .f = save_plot_lm01_pvalue_intercept_histogram,
      plot_size = plot_size_a5_ls,
      out_dir = out_dir_figures
    ) ,
    path_plot_lm01_pvalue_slope_hist = purrr::pmap_chr(
      .l = list(plot_lm01_pvalue_slope_hist, lm01_month,
          satelite_x, satelite_y),
      .f = save_plot_lm01_pvalue_slope_histogram,
      plot_size = plot_size_a5_ls,
      out_dir = out_dir_figures
    )
  )



stop("AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAaa")

# data_lm01_pvalue_hist_tb <-
# res =
#   data_1201_tb |>
#   dplyr::select(satelite_x, satelite_y, lm01_sp) |>
#   dplyr::mutate(
#     plot_lm01_pvalue_hist = purrr::map(
#       .x = lm01_sp,
#       .f = get_plot_lm01_pvalues_hist,
#       breaks_tb = pvalue_breaks_tb,
#       var_pvalue_intercept = lm01_lm01_pvalue_intercept,
#       var_pvalue_slope = lm01_lm01_pvalue_slope
#     )
#   ) |>
#   dplyr::rename(plot_lm01_pvalue_grid_tb = plot_lm01_pvalue_grid) |>
#   #
#   dplyr::mutate(
#     plot_lm01_pvalue_intercept_grid = purrr::pmap(
#       .l = list(plot_lm01_pvalue_grid_tb, satelite_x, satelite_y),
#       .f = save_plot_lm01_pvalue_intercept_grid,
#       plot_size = plot_size_a5_ls,
#       out_dir = out_dir_figures
#     ),
#     plot_lm01_pvalue_slope = purrr::pmap(
#       .l = list(plot_lm01_pvalue_grid_tb, satelite_x, satelite_y),
#       .f = save_plot_lm01_pvalue_slope_grid,
#       plot_size = plot_size_a5_ls,
#       out_dir = out_dir_figures
#     )
#   )

# stop("BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB")


#|>
   # Write lm12 p.value maps to disc!
   #dplyr::mutate(
     # path_plot_lm12_pvalue_intercept_grid = purrr::pmap_chr(
     #   .l = list(plot_lm12_pvalue_intercept_grid, satelite_x, satelite_y),
     #   .f = save_plot_lm12_pvalue_intercept_grid,
     #   plot_size = plot_size_a5_ls,
     #   out_dir = out_dir_figures
     # ),
     # path_plot_lm12_pvalue_intercept_hist = purrr::pmap_chr(
     #   .l = list(plot_lm12_pvalue_intercept_hist, satelite_x, satelite_y),
     #   .f = save_plot_lm12_pvalue_intercept_hist,
     #   plot_size = plot_size_a5_ls,
     #   out_dir = out_dir_figures
     # ),
     # path_plot_lm12_pvalue_slope_grid = purrr::pmap_chr(
     #   .l = list(plot_lm12_pvalue_slope_grid, satelite_x, satelite_y),
     #   .f = save_plot_lm12_pvalue_slope_grid,
     #   plot_size = plot_size_a5_ls,
     #   out_dir = out_dir_figures
     # ),
     # path_plot_lm12_pvalue_slope_hist= purrr::pmap_chr(
     #   .l = list(plot_lm12_pvalue_slope_hist, satelite_x, satelite_y),
     #   .f = save_plot_lm12_pvalue_slope_hist,
     #   plot_size = plot_size_a5_ls,
     #   out_dir = out_dir_figures
     # )
   #) |>
   # # Write lm01 rsqr grids to disc!
   # # NOTE: The file paths are inside plot_lm01_rsqr_tb.
   # dplyr::rename(plot_lm01_rsqr_tb = plot_lm01_rsqr) |>
   # dplyr::mutate(
   #   plot_lm01_rsqr_tb = purrr::pmap(
   #     .l = list(plot_lm01_rsqr_tb, satelite_x, satelite_y),
   #     .f = save_plot_lm01_rsqr,
   #     plot_size = plot_size_a5_ls,
   #     out_dir = out_dir_figures
   #   )
   # ) |>
   # Write lm01 pvalue (intercept and slope) to disc!
   # NOTE: The file paths are inside plot_lm01_rsqr_tb.
   # dplyr::rename(plot_lm01_pvalue_grid_tb = plot_lm01_pvalue_grid) |>
   # dplyr::mutate(
   #   plot_lm01_pvalue_intercept_grid = purrr::pmap(
   #     .l = list(plot_lm01_pvalue_grid_tb, satelite_x, satelite_y),
   #     .f = save_plot_lm01_pvalue_intercept_grid,
   #     plot_size = plot_size_a5_ls,
   #     out_dir = out_dir_figures
   #   ),
   #   plot_lm01_pvalue_slope = purrr::pmap(
   #     .l = list(plot_lm01_pvalue_grid_tb, satelite_x, satelite_y),
   #     .f = save_plot_lm01_pvalue_slope_grid,
   #     plot_size = plot_size_a5_ls,
   #     out_dir = out_dir_figures
   #   )
   # )

 # Get r-squared and p.value tables ready for exporting to CSV.

 export_lm12_rsquared_tb <-
   data_1201_tb |>
   dplyr::select(satelite_x, satelite_y, lm12_sp) |>
   dplyr::mutate(
     lm12_tb = purrr::map(
       .x = lm12_sp,
       .f = sf::st_drop_geometry
     ),
     lm12_tb = purrr::map(
       .x = lm12_tb,
       .f = function(lm12_tb) {
         res <-
           lm12_tb |>
           dplyr::select(path_row, lm12_rsqr, lm12_rsqr_adj,
             lm12_pvalue_intercept, lm12_pvalue_slope)
         return(res)
       }
     )
   ) |>
   dplyr::select(-lm12_sp) |>
   unnest(lm12_tb) |>
   dplyr::select(satelite_x, satelite_y, path_row, lm12_rsqr, lm12_rsqr_adj,
       lm12_pvalue_intercept, lm12_pvalue_slope) |>
   readr::write_csv(
     file = file.path(out_dir_tables, "lm12_rsquared_tb.csv"),
     progress = FALSE
   )

 export_lm01_rsquared_tb <-
   data_1201_tb |>
   dplyr::select(satelite_x, satelite_y, lm01_sp) |>
   dplyr::mutate(
     lm01_tb = purrr::map(
       .x = lm01_sp,
       .f = sf::st_drop_geometry
     )
   ) |>
   dplyr::select(-lm01_sp) |>
   tidyr::unnest(lm01_tb) |>
   tidyr::unnest(plot_data) |>
   dplyr::select(satelite_x, satelite_y, path_row, lm01_month, lm01_rsqr,
       lm01_rsqr_adj,
       lm01_pvalue_intercept = lm01_lm01_pvalue_intercept,
       lm01_pvalue_slope = lm01_lm01_pvalue_slope) |>
   readr::write_csv(
     file = file.path(out_dir_tables, "lm01_rsquared_tb.csv"),
     progress = FALSE
   )

 fit_tb <-
   data_tb |>
   dplyr::select(
       satelite_x, satelite_y, path_row,
       x_df, y_df,
       overlap_ts,
       forecast_12_df, forecast_01_df
   )|>
   tidyr::nest(
     .by = tidyselect::all_of(c("satelite_x", "satelite_y")),
     .key = "forecast_tb"
   ) |>
   # Get the data and the plots for the lm12 and lm01 forecast.
   dplyr::mutate(
     plot_tb = purrr::map(
       .x = forecast_tb,
       .f = get_plot_forecast
     )
   ) |>
   # Save the plots and the data!
   dplyr::mutate(
     plot_data_files = purrr::pmap(
       .l = list(satelite_x, satelite_y, plot_tb),
       .f = save_forecast_data,
       out_dir_tables = out_dir_tables
     )
   ) |>
   dplyr::mutate(
     plot_ts_files = purrr::pmap(
       .l = list(satelite_x, satelite_y, plot_tb),
       .f = save_forecast_plot,
       out_dir_figures = out_dir_figures
     )
   )
