###############################################################################
# Further explore the data in the database, produce plots to visually inspect
# trends and seasonalities, analyse time series components, residuals
# distribution, autocorrelations, and finally do forecast, and compare results,
# using a statistical (time series) forecasting.
###############################################################################

library(dplyr)
library(forecast)
library(logger)
library(purrr)
library(tibble)
library(lubridate)

library(queimadas)

logger::log_threshold(INFO)

logger::log_info("Script 03_time_series_forescast.R staring...")


#---- Configuration ----

logger::log_info("Reading configuration...")

sqlite_file <- "~/Documents/data/r_packages/queimadas/fire.sqlite"
table_name <- "fire_foci"
out_dir <- "/home/alber/Documents/github/slides/queimadas/slides/figures_R/s03"

ref_satellite <- c(
  previous = "NOAA-12",
  current = "AQUA_M-T",
  candidate = "NPP-375-PM",
  candidate = "NPP-375D",
  candidate = "NOAA-20",
  candidate = "NOAA-21"
)

stopifnot(
  "There is a missmatch in the list of reference satellites!" = 
  all(ref_satellite %in% get_satellites())
)

stopifnot("Database file not found!" = file.exists(sqlite_file))
stopifnot("Directory not found!" = dir.exists(out_dir))

plot_size_a5_ls <- queimadas::get_paper_size(name = "A5", orientation = "ls")
plot_size_a4_ls <- queimadas::get_paper_size(name = "A4", orientation = "ls")


#---- Utilitary functions ----


#---- Database connection ----

logger::log_info("Connecting to the database...")

db_con <- DBI::dbConnect(RSQLite::SQLite(), dbname = sqlite_file)

logger::log_info("Aggregating fire data by year and month...")

brazil_ym_tb <-
  db_con |>
  get_brazil_year_month(table_name = table_name) |>
  dplyr::filter(satelite %in% ref_satellite) |>
  dplyr::collect()

logger::log_info("Closing database connection...")

DBI::dbDisconnect(conn = db_con)
rm(db_con)

logger::log_info("Casting data to well-formed dates...")

brazil_ym_tb <-
  brazil_ym_tb |>
  dplyr::mutate(
    date = paste0(period, "-15"),
    date = lubridate::as_date(date)
  ) |>
  dplyr::select(ds = date, satelite, y = n)

time_points <-
  brazil_ym_tb |>
  dplyr::select(ds)

logger::log_info("Splitting data by satelite...")

data_tb_ls <-
  brazil_ym_tb |>
  dplyr::arrange(ds) |>
  dplyr::group_split(satelite)

sat_names <-
  sapply(data_tb_ls, FUN = function(x) {
    return(unique(x$satelite)[1])
  })

satellite_tb <-
  tibble::tibble(
    name = sat_names,
    data = data_tb_ls
  )

rm(sat_names)
rm(data_tb_ls)


#---- Test for trend and seasonality ----

logger::log_info("Testing for trends and seasonalities...")

# Visual test
for (x in satellite_tb[["data"]]) {
  x_satellite <- paste(unique(x[["satelite"]]), collapse = "-")
  plot_ls <- visual_test_ts(train_tb = x)
  for (p_name in names(plot_ls)) {
    print(plot_ls[[p_name]])
    ggplot2::ggsave(
      filename = file.path(
        out_dir,
        "figures",
        paste0(p_name, "_", x_satellite, ".png")
      ),
      plot = plot_ls[[p_name]],
      width = plot_size_a5_ls[["width"]],
      height = plot_size_a5_ls[["height"]],
      units = plot_size_a5_ls[["units"]]
    )
  }
}


#---- Component analysis ----

logger::log_info("Running component analysis...")

for (x in satellite_tb[["data"]]) {
  x_satellite <- paste(unique(x[["satelite"]]), collapse = "-")
  plot_ls <- component_analysis(train_tb = x)
  for (p_name in names(plot_ls)) {
    ggplot2::ggsave(
      filename = file.path(
        out_dir,
        "figures",
        paste0(p_name, "_", x_satellite, ".png")
      ),
      plot = plot_ls[[p_name]],
      width = plot_size_a5_ls[["width"]],
      height = plot_size_a5_ls[["height"]],
      units = plot_size_a5_ls[["units"]]
    )
  }
}


#---- Test if the residuals have a normal distribution ----

logger::log_info("Testing if residuals have a normal distribution...")

for (x in satellite_tb[["data"]]) {
  plot_ls <- test_normal_residuals(train_tb = x)
  x_satellite <- paste(unique(x[["satelite"]]), collapse = "-")
  for (p_name in names(plot_ls)) {
    plot_res_file <-
      file.path(
        out_dir,
        "figures", 
        paste0(p_name, "_", x_satellite, ".png")
      )
    logger::log_info("Writing residual plot ", plot_res_file)
    ggplot2::ggsave(
      filename = plot_res_file,
      plot = plot_ls[[p_name]],
      width = plot_size_a5_ls[["width"]],
      height = plot_size_a5_ls[["height"]],
      units = plot_size_a5_ls[["units"]]
    )
  }
}


#---- Autocorrelation ----

logger::log_info("Estimating autocorrelations...")

for (x in satellite_tb[["data"]]) {
  x_satellite <- paste(unique(x[["satelite"]]), collapse = "-")
  p <-
    forecast::ggAcf(
      x = x[["y"]],
      lag.max = NULL,
      type = "correlation",
      plot = TRUE,
      na.action = na.contiguous,
      demean = TRUE
    ) +
    ggplot2::labs(
      title = x_satellite,
      subtitle = "Is the time series autocorrelated?",
      x = "Time",
      y = "Number of events"
    )
  plot_atc_file <-
    file.path(
      out_dir,
      "figures",
      paste0("plot_autocorrelation", "_", x_satellite, ".png")
    )
  logger::log_info("Saving autocorrelation plot to: ", plot_atc_file)
  ggplot2::ggsave(
    filename = plot_atc_file,
    plot = p,
    width = plot_size_a5_ls[["width"]],
    height = plot_size_a5_ls[["height"]],
    units = plot_size_a5_ls[["units"]]
  )
}


#---- Forecast ----

logger::log_info("Forecasting...")

satellite_tb <-
  satellite_tb |>
  dplyr::mutate(
    fire_model = purrr::map(
      .x = data,
      .f = fit_prophet_model
    )
  )

satellite_tb <-
  satellite_tb |>
  dplyr::mutate(
    fire_prediction = purrr::map(
      .x = fire_model,
      .f = stats::predict,
      time_points
    )
  )

for (r in seq_len(nrow(satellite_tb))) {
  x_satellite <- satellite_tb[[r, "name"]]
  p <-
    plot(
      satellite_tb$fire_model[[r]],
      satellite_tb$fire_prediction[[r]]
    ) +
    ggplot2::labs(
      title = x_satellite,
      subtitle = "Model (lines) for the whole time length",
      x = "Time",
      y = "Number of events"
    )
  print(p)
  plot_file <-
    file.path(
      out_dir,
      "figures",
      paste0("plot_forecast", "_", x_satellite, ".png")
    )
  logger::log_info("Saving forescast plot to: ", plot_file)
  ggplot2::ggsave(
    filename = plot_file,
    plot = p,
    width = plot_size_a5_ls[["width"]],
    height = plot_size_a5_ls[["height"]],
    units = plot_size_a5_ls[["units"]]
  )
}


#---- Compare ----

logger::log_info("Comparing forecasts...")

# NOTE: The best looking forecast belongs to NPP-375-PM!

#ref_fc <- "NPP-375-PM"
ref_fc <- "NOAA-20"

forecast_tb <-
  satellite_tb |>
  dplyr::filter(name == ref_fc) |>
  dplyr::pull(fire_prediction) |>
  dplyr::first() |>
  dplyr::select(ds, yhat, yhat_upper, yhat_lower)

obs_tb <-
  satellite_tb |>
  dplyr::select(data) |>
  tidyr::unnest(data)

plot_fc_vs_obs <-
  get_plot_forecast_vs_obs_legacy(
    obs_tb = obs_tb,
    forecast_tb = forecast_tb
  ) +
  ggplot2::labs(
    title = "Forescast versus Observations",
    subtitle = paste(
      "Forecast of",
      ref_fc,
      "(line) versus observations (points)"
    ),
    x = "Time",
    y = "Number of events"
  )

plot_file <-
  file.path(
    out_dir,
    "figures",
    paste0("plot_fc_", ref_fc, "_vs_obs.png")
  )
logger::log_info("Saving forecast-versus-observations plot to: ", plot_file)
ggplot2::ggsave(
  filename = plot_file,
  plot = plot_fc_vs_obs,
  width = plot_size_a5_ls[["width"]],
  height = plot_size_a5_ls[["height"]],
  units = plot_size_a5_ls[["units"]]
)

satellite_tb <-
  satellite_tb |>
  dplyr::mutate(
    plot_fc_vs_obs = purrr::map(
      .x = data,
      .f = get_plot_forecast_vs_obs_legacy,
      forecast_tb = forecast_tb
    )
  )

for (x_satellite in satellite_tb[["name"]]) {
  plot_fc_vs_obs <-
    satellite_tb |>
    dplyr::filter(name == x_satellite) |>
    dplyr::pull(plot_fc_vs_obs) |>
    dplyr::first()
  plot_fc_vs_obs <-
    plot_fc_vs_obs +
    ggplot2::labs(
      title = "Forescast versus Observations",
      subtitle = paste(
        "Forecast of",
        ref_fc,
        "(line) versus observations ",
        x_satellite,
        "(points)"
      ),
      x = "Time",
      y = "Number of events"
    )
  plot_file <-
    file.path(
      out_dir,
      "figures",
      paste0("plot_fc_", ref_fc, "_vs_obs_", x_satellite, ".png"
    )
  )
  logger::log_info("Saving forecast-versus-observations plot to: ", plot_file)
  ggplot2::ggsave(
    filename = plot_file,
    plot = plot_fc_vs_obs,
    width = plot_size_a5_ls[["width"]],
    height = plot_size_a5_ls[["height"]],
    units = plot_size_a5_ls[["units"]]
  )
}

get_fc_obs_residual <- function(obs_tb, forecast_tb) {
  ds <- residual <- y <- yhat <- NULL
  res <-
    obs_tb |>
    dplyr::left_join(
      y = forecast_tb,
      by = "ds"
    ) |>
    dplyr::mutate(
      residual = y - yhat
    ) |>
    dplyr::select(ds, residual)
  return(res)
}

satellite_tb <-
  satellite_tb |>
  dplyr::mutate(
    fc_obs_residual = purrr::map(
      .x = data,
      .f = get_fc_obs_residual,
      forecast_tb = forecast_tb
    )
  )

for (x_satellite in satellite_tb[["name"]]) {
  plot_res_obs_fc <-
    satellite_tb |>
    dplyr::filter(name == x_satellite) |>
    dplyr::pull(fc_obs_residual) |>
    dplyr::first() |>
    ggplot2::ggplot() +
    ggplot2::geom_line(
      mapping = ggplot2::aes(
        x = ds,
        y = residual
      )
    ) +
    ggplot2::geom_point(
      mapping = ggplot2::aes(
        x = ds,
        y = residual
      )
    ) +
    ggplot2::labs(
      title = "Forescast versus Observations (residuals)",
      subtitle = paste(
        "Residuals of",
        x_satellite,
        "minus the forecast of",
        ref_fc
      ),
      x = "Time",
      y = "Residual"
    )
  plot_file <-
    file.path(
      out_dir,
      "figures",
      paste0("plot_res_obs_", x_satellite, "_vs_fc_", ref_fc, ".png")
    )
  logger::log_info("Saving residuals-versus-forecast plot to: ", plot_file)
  ggplot2::ggsave(
    filename = plot_file,
    plot = plot_res_obs_fc,
    width = plot_size_a5_ls[["width"]],
    height = plot_size_a5_ls[["height"]],
    units = plot_size_a5_ls[["units"]]
  )
}
