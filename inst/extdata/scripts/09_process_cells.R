###############################################################################
# PROCESS THE RESULTS OF THE REGRESSIONS BY GRIDS' CELL.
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
  "/home/alber/Documents/github/slides/queimadas/slides/figures_R/s08/cell_lm"
stopifnot("Directory with RDS files not found!" = dir.exists(rds_dir))

out_dir <- "/home/alber/Documents/github/slides/queimadas/slides/figures_R/s09"
stopifnot("Output directory not found!" = dir.exists(out_dir))

# Breaks used for ploting data.
pvalue_breaks_tb <- get_pvalue_breaks() 



#---- Script ----

out_dir_tables <- file.path(out_dir, "tables")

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
  queimadas::grid_sf|>
  dplyr::select(path_row = path_row)

# Read the aggregated data for each cell in the grid.
# NOTE: workaround!
data_tb <- read_aggregated_data(
  rds_dir = rds_dir,
  old_cname = "path_row"
)

# Process the lm12 data.
data_lm12_tb <- process_lm12_data(data_tb = data_tb, grid_sf = grid_sf)
data_lm01_tb <- process_lm01_data(data_tb = data_tb, grid_sf = grid_sf) 

# Merge lm12 & lm01 tibbles.
data_1201_tb <-
  dplyr::left_join(
    x = data_lm01_tb,
    y = data_lm12_tb,
    by = dplyr::join_by(satelite_x == satelite_x, satelite_y == satelite_y)
  )

rm(data_lm01_tb)
rm(data_lm12_tb)








# Get the equation of each spatial division
lm12_equations_tb <- 
  data_tb |>
  get_lm12_equations() |>
  dplyr::select(satelite_x, satelite_y, path_row, lm12_eq) |>
  dplyr::filter(
    satelite_x %in% c("NOAA-20"),
    satelite_y %in% c("AQUA_M-T")
  ) |>
  #NOTE: No spatial unit.
  dplyr::arrange(satelite_x, satelite_y, path_row) |>
  dplyr::select(
    Satelite_x = satelite_x,
    Satelite_y = satelite_y,
    #NOTE: The spatial unit.
    Path_Row = path_row,
    Equacao = lm12_eq
  )
readr::write_csv(
  x = lm12_equations_tb,
  file = file.path(out_dir_tables, "lm12_equations_tb.csv")
)





# Get the predictions of each spatial division.
lm12_predictions_tb <-
  data_tb |>
  dplyr::select(satelite_x, satelite_y, path_row, x_df, y_df, 
      forecast_df = forecast_12_df) |>
  dplyr::mutate(
    forecast_12_ts = purrr::pmap(
      .l = list(x_df, y_df, forecast_df),
      .f = build_forecast_ts
    )
  ) |>
  dplyr::select(satelite_x, satelite_y, path_row, forecast_12_ts) |>
  tidyr::unnest(forecast_12_ts) |>
  dplyr::filter(
    satelite_x %in% c("NOAA-20"),
    satelite_y %in% c("AQUA_M-T")
  ) |>
  # dplyr::left_join(
  #   y = spdivision_tb,
  #   by = "path_row"
  # ) |>
  dplyr::arrange(
    satelite_x, satelite_y,
#   #NOTE: The spatial unit.
    path_row,
    period
  ) |>
  dplyr::filter(
    is.na(x) == FALSE,
    is.na(y) == FALSE
  ) |>
  dplyr::select(
    Satelite_x = satelite_x,
    Satelite_y = satelite_y,
    #NOTE: The spatial unit.
    Path_Row = path_row,
    Periodo = period,
    Obs = y,
    Prev= fit,
    #Tipo = ts_type,
    Prev_inf = lwr,
    Prev_sup = upr
  ) |>
  dplyr::mutate(
    Prev_inf = dplyr::if_else(
      condition = Prev_inf >= 0,
      true = Prev_inf, 
      false = 0
    )
  )

readr::write_csv(
  x = lm12_predictions_tb,
  file = file.path(out_dir_tables, "lm12_predictions_tb.csv")
)

lm12_predictions_plot <-
  get_plot_forecast_vs_obs(
    plot_data = lm12_predictions_tb,
    period = Periodo,
    observation = Obs,
    ts_value = Prev,
    ts_lwr = Prev_inf,
    ts_upr = Prev_sup,
    #NOTE: The spatial unit.
    sp_unit = Path_Row,
    x_lab = "",
    y_lab = ""
  )

plot_size <- get_paper_size(name = "A0", orientation = "ls")
ggplot2::ggsave(
  filename = file.path(out_dir_figures, "lm12_predictions_plot.png"),
  plot = lm12_predictions_plot,
  width = plot_size[["width"]],
  height = plot_size[["height"]],
  units = plot_size[["units"]]
)

lm12_predictions_web_tb <-
  get_queimadas_web_table2(
    fc_ts = lm12_predictions_tb,
    #NOTE: The spatial unit.
    path_row = Path_Row,
    period = Periodo,
    ts_value = Prev,
    ts_upr = Prev_sup
  ) |>
  dplyr::rename(
    Ano = y
  )

readr::write_csv(
  x = lm12_predictions_web_tb,
  file = file.path(out_dir_tables, "lm12_predictions_web_tb.csv")
)

#NOTE: The greater the rsquared, the better (unlike the p-values!).
lm12_rsquared_tb <-
  data_1201_tb |>
  dplyr::select(satelite_x, satelite_y, lm12_sp) |>
  dplyr::filter(
    satelite_x %in% c("NOAA-20"),
    satelite_y %in% c("AQUA_M-T")
  ) |>
  dplyr::mutate(
    plot_lm12_rsquared_adj_grid = purrr::map(
      .x = lm12_sp,
      .f = get_plot_lm12_rsquared_grid,
      breaks_tb = get_rsquared_breaks(),
      var_rsquared = lm12_rsqr_adj,
      polygons_sf = brstate_sf,
      leg = FALSE
    ),
    plot_lm12_rsquared_adj_hist = purrr::map(
      .x = lm12_sp,
      .f = get_plot_lm12_rsquared_hist,
      breaks_tb = get_rsquared_breaks(),
      var_rsquared = lm12_rsqr_adj,
      x_lab = ""
    )
  )

plot_size <- get_paper_size(name = "A5", orientation = "ls")
ggplot2::ggsave(
  filename = file.path(out_dir_figures, "plot_lm12_rsquared_adj_grid.png"),
  plot = lm12_rsquared_tb[["plot_lm12_rsquared_adj_grid"]],
  width = plot_size[["width"]],
  height = plot_size[["height"]],
  units = plot_size[["units"]]
)
ggplot2::ggsave(
  filename = file.path(out_dir_figures, "plot_lm12_rsquared_adj_hist.png"),
  plot = lm12_rsquared_tb[["plot_lm12_rsquared_adj_hist"]],
  width = plot_size[["width"]],
  height = plot_size[["height"]],
  units = plot_size[["units"]]
)

lm12_pvalues_tb <-
  data_1201_tb |>
  dplyr::select(satelite_x, satelite_y, lm12_sp) |>
  dplyr::filter(
    satelite_x %in% c("NOAA-20"),
    satelite_y %in% c("AQUA_M-T")
  ) |>
  dplyr::mutate(
    plot_lm12_pvalues_slope_grid = purrr::map(
      .x = lm12_sp,
      .f = get_plot_lm12_pvalues_grid,
      breaks_tb = get_pvalue_breaks(),
      var_pvalue = lm12_pvalue_slope,
      polygons_sf = brstate_sf,
      leg = FALSE
    ),
    plot_lm12_pvalues_intercept_grid = purrr::map(
      .x = lm12_sp,
      .f = get_plot_lm12_pvalues_grid,
      breaks_tb = get_pvalue_breaks(),
      var_pvalue = lm12_pvalue_intercept,
      polygons_sf = brstate_sf,
      leg = FALSE
    )
  ) |> 
  dplyr::mutate(
    plot_lm12_pvalues_slope_hist = purrr::map(
      .x = lm12_sp,
      .f = get_plot_lm12_pvalues_hist,
      breaks_tb = get_pvalue_breaks(),
      var_pvalue = lm12_pvalue_slope,
      x_lab = ""
    ),
    plot_lm12_pvalues_intercept_hist = purrr::map(
      .x = lm12_sp,
      .f = get_plot_lm12_pvalues_hist,
      breaks_tb = get_pvalue_breaks(),
      var_pvalue = lm12_pvalue_intercept,
      x_lab = ""
    )
)

plot_size <- get_paper_size(name = "A5", orientation = "ls")
ggplot2::ggsave(
  filename = file.path(out_dir_figures, "plot_lm12_pvalues_slope_grid.png"),
  plot = lm12_pvalues_tb[["plot_lm12_pvalues_slope_grid"]],
  width = plot_size[["width"]],
  height = plot_size[["height"]],
  units = plot_size[["units"]]
)
ggplot2::ggsave(
  filename = file.path(out_dir_figures, "plot_lm12_pvalues_slope_hist.png"),
  plot = lm12_pvalues_tb[["plot_lm12_pvalues_slope_hist"]],
  width = plot_size[["width"]],
  height = plot_size[["height"]],
  units = plot_size[["units"]]
)
ggplot2::ggsave(
  filename = file.path(out_dir_figures, "plot_lm12_pvalues_intercept_grid.png"),
  plot = lm12_pvalues_tb[["plot_lm12_pvalues_intercept_grid"]],
  width = plot_size[["width"]],
  height = plot_size[["height"]],
  units = plot_size[["units"]]
)
ggplot2::ggsave(
  filename = file.path(out_dir_figures, "plot_lm12_pvalues_intercept_hist.png"),
  plot = lm12_pvalues_tb[["plot_lm12_pvalues_intercept_hist"]],
  width = plot_size[["width"]],
  height = plot_size[["height"]],
  units = plot_size[["units"]]
)

# Compare forecast and observations.
break_lines <-
  get_break_lines_year(
    data_tb = dplyr::select(lm12_predictions_tb, period = "Periodo"),
    period_col = "period",
    break_pattern = "-08$"
  ) |>
  period_to_date()

plot_lm12_predictions_vs_obs_percent <-
  lm12_predictions_tb |>
  dplyr::mutate(
    Prev     = (Prev - Obs) / Obs,
    Prev_inf = (Prev_inf - Obs) / Obs,
    Prev_sup = (Prev_sup - Obs) / Obs,
    #NOTE: Obs must be the last column updated.
    Obs = 0 # (Obs - Obs) / Obs
  ) |>
  get_plot_forecast_vs_obs(
    period = Periodo,
    observation = Obs,
    ts_value = Prev,
    ts_lwr = Prev_inf,
    ts_upr = Prev_sup,
    #NOTE: The spatial unit.
    sp_unit = Path_Row,
    x_lab = "",
    y_lab = ""
  ) +
  ggplot2::scale_x_continuous(breaks = break_lines) +
  ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 90))

plot_size <- get_paper_size(name = "A-1", orientation = "ls")
ggplot2::ggsave(
  filename = file.path(out_dir_figures,
    "plot_lm12_predictions_vs_obs_percent.png"),
  plot = plot_lm12_predictions_vs_obs_percent,
  width = plot_size[["width"]],
  height = plot_size[["height"]],
  units = plot_size[["units"]],
  limitsize = FALSE
)

plot_total_ts <-
  lm12_predictions_tb |>
  dplyr::group_by(Periodo) |>
  dplyr::summarize(
    Total_obs = sum(Obs, na.rm = TRUE),
    Total_prev =sum(Prev, na.rm = TRUE)
  ) |>
  #NOTE: The spatial unit.
  dplyr::mutate(Path_Row = "") |>
  get_plot_forecast_vs_obs(
    period = Periodo,
    observation = Total_obs,
    ts_value = Total_prev,
    ts_lwr = Total_prev,
    ts_upr = Total_prev,
    #NOTE: The spatial unit.
    sp_unit = Path_Row,
    x_lab = "",
    y_lab = ""
  ) +
  ggplot2::scale_x_continuous(breaks = break_lines) +
  ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 90))

plot_size <- get_paper_size(name = "A5", orientation = "ls")
ggplot2::ggsave(
  filename = file.path(out_dir_figures, "plot_total_ts.png"),
  plot = plot_total_ts,
  width = plot_size[["width"]],
  height = plot_size[["height"]],
  units = plot_size[["units"]],
  limitsize = FALSE
)



































#################################################################################
###stop("AAAAAAAAAAAAAAA   You have reachec DEPRECTED code!")
###
#### Read the aggregated data for each cell in the grid.
###data_tb <-
###  rds_dir |>
###  list.files(
###    pattern = "*.RDS$",
###    full.names = TRUE
###  ) |>
###  tibble::as_tibble() |>
###  dplyr::rename(filepath = "value") |>
###  dplyr::mutate(
###    data_tb = purrr::map(
###      .x = filepath,
###      .f = readRDS
###    )
###  ) |>
###  tidyr::unnest(data_tb)
###
###
#### Process the lm12 r-squared data.
###rsquared_lm12_tb <-
###  data_tb |>
###  dplyr::select(
###    path_row, satelite_x, satelite_y,
###    lm12 = rsquared_12,
###    lm_12_model_param
###  ) |>
###  tidyr::unnest(lm12, names_sep = "_") |>
###  dplyr::mutate(
###   pvalue_tb = purrr::map(
###      .x = lm_12_model_param,
###      .f = get_pvalues_from_lm12_params,
###      prefix = "lm12_"
###    )
###  ) |>
###  tidyr::unnest(pvalue_tb) |>
###  tidyr::nest(
###    .by = tidyselect::all_of(x = c("satelite_x", "satelite_y")),
###    .key = "lm12_sp",
###  ) |>
###  dplyr::mutate(
###    lm12_sp = purrr::map(
###      .x = lm12_sp,
###      .f = function(lm12_sp, grid_sf) {
###        dplyr::left_join(
###          x = grid_sf,
###          y = lm12_sp,
###          by = "path_row"
###        )
###      },
###      grid_sf = grid_sf
###    )
###  )
###
#### Process the lm01 r-squared data.
###rsquared_lm01_tb <-
###  data_tb |>
###  dplyr::select(
###    path_row, satelite_x, satelite_y,
###    lm01 = rsquared_01,
###    lm_01_model_param
###  ) |>
###  # Get the pvalues.
###  dplyr::mutate(
###   pvalue_tb = purrr::map(
###      .x=  lm_01_model_param,
###      .f = get_pvalues_from_lm01_params,
###      prefix = "lm01_"
###    )
###  ) |>
###  dplyr::mutate(
###    lm01 = purrr::map(
###      .x = lm01,
###      .f = tibble::as_tibble
###    )
###  ) |>
###  # Join the data in lm01 and pvalue_tb.
###  dplyr::mutate(
###    lm01 = purrr::map2(
###      .x = lm01,
###      .y = pvalue_tb,
###      .f = function(lm01, pvalue_tb){
###        if (nrow(pvalue_tb) == 0) {
###          return(lm01)
###        }
###        return(dplyr::left_join(
###          x = lm01,
###          y = pvalue_tb,
###          by = dplyr::join_by(month == month)
###        ))
###      }
###    )
###  ) |>
###  dplyr::select(-pvalue_tb) |>
###  tidyr::unnest(lm01, names_sep = "_") |>
###  dplyr::mutate(
###    lm01_month = stringr::str_sub(
###      string = lm01_month,
###      start = 7L,
###      end = -1L
###    )
###  ) |>
###  tidyr::nest(
###    .by = tidyselect::all_of(x = c("satelite_x", "satelite_y")),
###    .key = "lm01_sp",
###  ) |>
###  dplyr::mutate(
###    lm01_sp = purrr::map(
###      .x = lm01_sp,
###      .f = sp_join_month,
###      grid_sf = grid_sf
###    )
###  )
###
#### Merge lm12 & lm01 tibbles.
###rsquared_tb <-
###  dplyr::left_join(
###    x = rsquared_lm01_tb,
###    y = rsquared_lm12_tb,
###    by = dplyr::join_by(satelite_x == satelite_x, satelite_y == satelite_y)
###  )
###rm(rsquared_lm01_tb)
###rm(rsquared_lm12_tb)
###
#### Recode the p-values into classes.
###
###brstate_sf <- queimadas::brstate_sf
###
###rsquared_tb <-
###  rsquared_tb |>
###  # Plot rsquared grid.
###  dplyr::mutate(
###    plot_lm12_rsqr = purrr::map(
###      .x = lm12_sp,
###      .f = get_plot_sf,
###      var = lm12_rsqr_adj,
###      polygons_sf = brstate_sf,
###      leg = TRUE
###    )
###  ) |>
###  dplyr::mutate(
###    plot_lm01_rsqr = purrr::map(
###      .x = lm01_sp,
###      .f = get_plot_lm01_rsqr,
###      var = lm01_rsqr_adj,
###      polygons_sf = brstate_sf,
###      leg = TRUE
###    )
###  ) |>
###  # Plot pvalues.
###  dplyr::mutate(
###    plot_lm12_pvalue_intercept_grid = purrr::map(
###      .x = lm12_sp,
###      .f = get_plot_lm_pvalues_grid,
###      breaks_tb = pvalue_breaks_tb,
###      var_pvalue = lm12_pvalue_intercept,
###      polygons_sf = brstate_sf,
###      leg = FALSE
###    ),
###    plot_lm12_pvalue_slope_grid = purrr::map(
###      .x = lm12_sp,
###      .f = get_plot_lm_pvalues_grid,
###      breaks_tb = pvalue_breaks_tb,
###      var_pvalue = lm12_pvalue_slope,
###      polygons_sf = brstate_sf,
###      leg = FALSE
###    ),
###    plot_lm12_pvalue_intercept_hist = purrr::map(
###      .x = lm12_sp,
###      .f = get_plot_lm_pvalues_hist,
###      breaks_tb = pvalue_breaks_tb,
###      var_pvalue = lm12_pvalue_intercept
###    ),
###    plot_lm12_pvalue_slope_hist = purrr::map(
###      .x = lm12_sp,
###      .f = get_plot_lm_pvalues_hist,
###      breaks_tb = pvalue_breaks_tb,
###      var_pvalue = lm12_pvalue_slope
###    )
###  ) |>
###  dplyr::mutate(
###    plot_lm01_pvalue_grid = purrr::map(
###      .x = lm01_sp,
###      .f = get_plot_lm01_pvalues_grid,
###      breaks_tb = pvalue_breaks_tb,
###      var_pvalue_intercept = lm01_lm01_pvalue_intercept,
###      var_pvalue_slope = lm01_lm01_pvalue_slope,
###      polygons_sf = brstate_sf,
###      leg = FALSE
###    ),
###    plot_lm01_pvalue_hist = purrr::map(
###      .x = lm01_sp,
###      .f = get_plot_lm01_pvalues_hist,
###      breaks_tb = pvalue_breaks_tb,
###      var_pvalue_intercept = lm01_lm01_pvalue_intercept,
###      var_pvalue_slope = lm01_lm01_pvalue_slope
###    )    
###  ) |>
###  # Write lm12 rsqr maps to disc!
###  dplyr::mutate(
###    path_plot_lm12_rsqr = purrr::pmap_chr(
###      .l = list(plot_lm12_rsqr, satelite_x, satelite_y),
###      .f = save_plot_lm12_rsqr,
###      plot_size = plot_size_a5_ls,
###      out_dir = out_dir_figures
###    )
###  ) |>
###  # Write lm12 p.value maps to disc!
###  dplyr::mutate(
###    path_plot_lm12_pvalue_intercept_grid = purrr::pmap_chr(
###      .l = list(plot_lm12_pvalue_intercept_grid, satelite_x, satelite_y),
###      .f = save_plot_lm12_pvalue_intercept_grid,
###      plot_size = plot_size_a5_ls,
###      out_dir = out_dir_figures
###    ),
###    path_plot_lm12_pvalue_slope_grid = purrr::pmap_chr(
###      .l = list(plot_lm12_pvalue_slope_grid, satelite_x, satelite_y),
###      .f = save_plot_lm12_pvalue_slope_grid,
###      plot_size = plot_size_a5_ls,
###      out_dir = out_dir_figures
###    ),
###    path_plot_lm12_pvalue_intercept_hist = purrr::pmap_chr(
###      .l = list(plot_lm12_pvalue_intercept_hist, satelite_x, satelite_y),
###      .f = save_plot_lm12_pvalue_intercept_hist,
###      plot_size = plot_size_a5_ls,
###      out_dir = out_dir_figures
###    ),
###    path_plot_lm12_pvalue_slope_hist= purrr::pmap_chr(
###      .l = list(plot_lm12_pvalue_slope_hist, satelite_x, satelite_y),
###      .f = save_plot_lm12_pvalue_slope_hist,
###      plot_size = plot_size_a5_ls,
###      out_dir = out_dir_figures
###    )
###  ) |>
###  # Write lm01 rsqr grids to disc!
###  # NOTE: The file paths are inside plot_lm01_rsqr_tb.
###  dplyr::rename(plot_lm01_rsqr_tb = plot_lm01_rsqr) |>
###  dplyr::mutate(
###    plot_lm01_rsqr_tb = purrr::pmap(
###      .l = list(plot_lm01_rsqr_tb, satelite_x, satelite_y),
###      .f = save_plot_lm01_rsqr,
###      plot_size = plot_size_a5_ls,
###      out_dir = out_dir_figures
###    )
###  ) |>
###  # Write lm01 pvalue (intercept and slope) to disc!
###  # NOTE: The file paths are inside plot_lm01_rsqr_tb.
###  dplyr::rename(plot_lm01_pvalue_grid_tb = plot_lm01_pvalue_grid) |>
###  dplyr::mutate(
###    plot_lm01_pvalue_intercept_grid = purrr::pmap(
###      .l = list(plot_lm01_pvalue_grid_tb, satelite_x, satelite_y),
###      .f = save_plot_lm01_pvalue_intercept_grid,
###      plot_size = plot_size_a5_ls,
###      out_dir = out_dir_figures
###    ),
###    plot_lm01_pvalue_slope = purrr::pmap(
###      .l = list(plot_lm01_pvalue_grid_tb, satelite_x, satelite_y),
###      .f = save_plot_lm01_pvalue_slope_grid,
###      plot_size = plot_size_a5_ls,
###      out_dir = out_dir_figures
###    )
###  )
###
#### Get r-squared and p.value tables ready for exporting to CSV.
###
###export_lm12_rsquared_tb <-
###  rsquared_tb |>
###  dplyr::select(satelite_x, satelite_y, lm12_sp) |>
###  dplyr::mutate(
###    lm12_tb = purrr::map(
###      .x = lm12_sp,
###      .f = sf::st_drop_geometry
###    ),
###    lm12_tb = purrr::map(
###      .x = lm12_tb,
###      .f = function(lm12_tb) {
###        res <-
###          lm12_tb |>
###          dplyr::select(path_row, lm12_rsqr, lm12_rsqr_adj,
###            lm12_pvalue_intercept, lm12_pvalue_slope)
###        return(res)
###      }
###    )
###  ) |>
###  dplyr::select(-lm12_sp) |>
###  unnest(lm12_tb) |>
###  dplyr::select(satelite_x, satelite_y, path_row, lm12_rsqr, lm12_rsqr_adj,
###      lm12_pvalue_intercept, lm12_pvalue_slope) |>
###  readr::write_csv(
###    file = file.path(out_dir_tables, "lm12_rsquared_tb.csv"),
###    progress = FALSE
###  )
###
###export_lm01_rsquared_tb <-
###  rsquared_tb |>
###  dplyr::select(satelite_x, satelite_y, lm01_sp) |>
###  dplyr::mutate(
###    lm01_tb = purrr::map(
###      .x = lm01_sp,
###      .f = sf::st_drop_geometry
###    )
###  ) |>
###  dplyr::select(-lm01_sp) |>
###  tidyr::unnest(lm01_tb) |>
###  tidyr::unnest(plot_data) |>
###  dplyr::select(satelite_x, satelite_y, path_row, lm01_month, lm01_rsqr,
###      lm01_rsqr_adj,
###      lm01_pvalue_intercept = lm01_lm01_pvalue_intercept,
###      lm01_pvalue_slope = lm01_lm01_pvalue_slope) |>
###  readr::write_csv(
###    file = file.path(out_dir_tables, "lm01_rsquared_tb.csv"),
###    progress = FALSE
###  )
###
###fit_tb <-
###  data_tb |>
###  dplyr::select(
###      satelite_x, satelite_y, path_row,
###      x_df, y_df,
###      overlap_ts,
###      forecast_12_df, forecast_01_df
###  )|>
###  tidyr::nest(
###    .by = tidyselect::all_of(c("satelite_x", "satelite_y")),
###    .key = "forecast_tb"
###  ) |>
###  # Get the data and the plots for the lm12 and lm01 forecast.
###  dplyr::mutate(
###    plot_tb = purrr::map(
###      .x = forecast_tb,
###      .f = get_plot_forecast
###    )
###  ) |>
###  # Save the plots and the data!
###  dplyr::mutate(
###    plot_data_files = purrr::pmap(
###      .l = list(satelite_x, satelite_y, plot_tb),
###      .f = save_forecast_data,
###      out_dir_tables = out_dir_tables
###    )
###  ) |>
###  dplyr::mutate(
###    plot_ts_files = purrr::pmap(
###      .l = list(satelite_x, satelite_y, plot_tb),
###      .f = save_forecast_plot,
###      out_dir_figures = out_dir_figures
###    )
###  )
