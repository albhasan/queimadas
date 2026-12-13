###############################################################################
# USE THE QUEIMADAS METHOD FOR THE WHOLE BRAZIL.
# Fit a regression model y ~ x where x & y are monthly-aggregated active fire 
# observations. Using the fitted model, we can estimate the approximated value
# of y for the time span where x has observations but y doesn't.
###############################################################################

library(broom)
library(dplyr)
library(ggplot2)
library(kableExtra)
library(Hmisc)
library(janitor)
library(logger)
library(purrr)
library(tibble)
library(tidyr)
library(tidyselect)

library(queimadas)

#---- Configuration ----

sqlite_file <- "~/Documents/data/r_packages/queimadas/fire.sqlite"
table_name <- "fire_foci"
out_dir <- "/home/alber/Documents/github/slides/queimadas/slides/figures_R/s04"


plot_size_a5_ls <- get_paper_size(name = "A5", orientation = "ls")
plot_size_a4_ls <- get_paper_size(name = "A4", orientation = "ls")

confidence_level <- 0.95

#---- Get data from the database ----

db_con <- DBI::dbConnect(RSQLite::SQLite(), dbname = sqlite_file)

brazil_ym_tb <-
  db_con |>
  get_brazil_year_month(table_name = table_name) |>
  dplyr::collect()

DBI::dbDisconnect(conn = db_con)
rm(db_con)


#---- Util ----

#---- Forecast using the queimadas approach ----

sat_char <- c(
  "AQUA_M-T",
  "NOAA-12",
  "NOAA-20",
  "NOAA-21",
  "NPP-375-PM",
  "NPP-375D"
)

stopifnot(
  "There is a missmatch in the list of reference satellites!" = 
  all(sat_char %in% get_satellites())
)

stopifnot(
  "Reference satellite not found in data!" =
    all(sat_char %in% unique(brazil_ym_tb[["satelite"]]))
)

sat_tb <-
  sat_char |>
  tidyr::expand_grid(sat_char) |>
  magrittr::set_colnames(c("satelite_x", "satelite_y")) |>
  dplyr::filter(satelite_x != satelite_y)

stopifnot("Invalid number of columns!" = ncol(sat_tb) == 2)

# Get a tibble with the combinatory of satellites and their data sets.
sat_tb <-
  sat_tb |>
  # Get x & y data.
  dplyr::mutate(
    x_df = purrr::map(
      .x = satelite_x,
      .f = get_sat_data,
      data_df = brazil_ym_tb
    ),
    y_df = purrr::map(
      .x = satelite_y,
      .f = get_sat_data,
      data_df = brazil_ym_tb
    )
  ) |>
  # Remove non-overlaping satellites.
  dplyr::mutate(
    overlap_ts = purrr::map2_int(
      .x = x_df,
      .y = y_df,
      .f = overlap_len,
      cname = "period"
    )
  ) |>
  dplyr::filter(overlap_ts > 0) |>
  dplyr::select(-overlap_ts)

# Fit a model using 12-months of observations.
sat_12_tb <-
  sat_tb |>
  # Fit a linear model using overlapping x & y data.
  dplyr::mutate(
    lm_12_data = purrr::map2(
      .x = x_df,
      .y = y_df,
      .f = fit_lm_12_months,
      formula = "y ~ x",
      clevel = confidence_level
    ),
    # Get the model.
    lm_12 = purrr::map(
      .x = lm_12_data,
      .f = get_cdata,
      cname = "model"
    ),
    # Get the overlaping data.
    lm_12_data = purrr::map(
      .x = lm_12_data,
      .f = get_cdata,
      cname = "data"
    )
  ) |>
  # Estimate the continuity of time series using the fitted models.
  dplyr::mutate(
    forecast_12_df = purrr::map2(
      .x = lm_12,
      .y = x_df,
      .f = function(lm_obj, data_vec) {
        pred_df <- predict_ci(
          lm_obj = lm_obj,
          new_data = data_vec[["n"]],
          clevel = confidence_level
        )
        pred_df <- cbind(data_vec["period"], pred_df)
        return(pred_df)
      }
    )
  ) |>
  # Plot the linear model between two reference satellites.
  dplyr::mutate(
    plot_lm_12 = purrr::pmap(
      .l = list(
        x = satelite_x,
        y = satelite_y,
        data_df = lm_12_data,
        lm_obj = lm_12
      ),
      .f = get_plot_ref_sats,
      use_adj_rsqr = TRUE
    )
  ) |>
  # Plot model prediction using the queimadas method.
  dplyr::mutate(
    plot_queimadas_12 = purrr::pmap(
      .l = list(
        x_df = x_df,
        y_df = y_df,
        forecast_df = forecast_12_df
      ),
      .f = get_plot_queimadas_forecast
    )
  )

# NOTE: Extract some test some data.
if (FAlSE) {
  test <-
    sat_12_tb |>
    dplyr::filter(
      satelite_x == "AQUA_M-T",
      satelite_y == "NOAA-20"
    )
  readr::write_csv(x = test[["x_df"]][[1]], file = "~/Downloads/test_x_lm12.csv")
  readr::write_csv(x = test[["y_df"]][[1]], file = "~/Downloads/test_y_lm12.csv")
  rm(test)
  #NOTE: This checks against a model fitted using spread sheet software.
# >   test$forecast_12_df[[1]] |> filter(period %in% c("2019-01", "2023-05", "2025-12"))
#      period      fit      lwr      upr
# 199 2019-01 19796.17 14819.76 24772.59
# 251 2023-05 28938.78 24111.63 33765.93
# 282 2025-12 68122.40 63792.67 72452.13
}

sat_01_tb <-
  sat_tb |>
  # Fit a linear model using overlapping x & y data.
  dplyr::mutate(
    # Fit a model for each month.
    lm_data_month = purrr::map2(
      .x = x_df,
      .y = y_df,
      .f = fit_lm_01_months,
      formula = "y ~ x",
      clevel = confidence_level
    )
  ) |>
  dplyr::mutate(
    # Get the fitted models in their own column.
    lm_01_models = purrr::map(
      .x = lm_data_month,
      .f = function(data_ls) {
        data_tb_ls <- lapply(X = data_ls, FUN = function(a) {
          if(length(a) == 1 && is.na(a)) {return(NA)} 
          return(a[["model"]])
        })
      }
    )
  ) |>
  dplyr::mutate(
    # Get the fitted model data in a column.
    lm_01_data = purrr::map(
      .x = lm_data_month,
      .f = function(data_ls) {
        data_tb_ls <-
          lapply(
            X = data_ls,
            FUN = function(a) {
              if(length(a) == 1 && is.na(a)) {return(NA)} 
              data_tb <- tibble::as_tibble(a[["data"]])
            }
          )
        return(
          dplyr::bind_rows(lnames2df(df_ls = data_tb_ls, cname = "month"))
        )
      }
    )
  ) |>
  dplyr::select(-lm_data_month) |>
  # Get the models parameters as a tibble.
  dplyr::mutate(
    lm_01_model_param = purrr::map(
      .x = lm_01_models,
      .f = function(models_ls) {
        purrr::map(
          .x = models_ls,
          .f = broom::tidy,
          # NOTE: broom::tidy just convert outputs into tibbles. It doesn't
          # make computations.
          conf.int = TRUE,
          conf.level = confidence_level
        ) |>
          purrr::list_rbind(names_to = "month")
      }
    )
  ) |>
  # Create plots for the 12 models of each row.
  dplyr::mutate(
    plot_lm_01 = purrr::pmap(
      .l = list(
        x = satelite_x,
        y = satelite_y,
        data_df = lm_01_data
      ),
      .f = get_plot_ref_sats_01
    )
  ) |>
  # Predict future and past using the fitted models.
  dplyr::mutate(
    forecast_01_df = purrr::map2(
      .x = lm_01_models,
      .y = x_df,
      .f = function(lm_ls, x_df) {
        pred_ls <- predict_ci_01(
          lm_ls = lm_ls,
          new_data = x_df,
          clevel = confidence_level
        )
        pred_df <- do.call(rbind, pred_ls)
        rownames(pred_df) <- NULL
        return(pred_df)
      }
    )
  ) |>
  # Plot forecast month by month.
  dplyr::mutate(
    plot_queimadas_01 = purrr::pmap(
      .l = list(
        x_df = x_df,
        y_df = y_df,
        forecast_df = forecast_01_df
      ),
      .f = get_plot_queimadas_forecast
    )
  )

# NOTE: Extract some test some data.
if (FAlSE) {
  test <-
    sat_01_tb |>
    dplyr::filter(
      satelite_x == "AQUA_M-T",
      satelite_y == "NOAA-20"
    )
  readr::write_csv(x = test[["x_df"]][[1]], file = "~/Downloads/test_x_lm01.csv")
  readr::write_csv(x = test[["y_df"]][[1]], file = "~/Downloads/test_y_lm01.csv")
  rm(test)
  #NOTE: This checks against a model fitted using spread sheet software.
  # > test$forecast_01_df[[1]] |> filter(period %in% c("2019-08", "2022-08", "2025-08"))
  #    period     n  m      fit       lwr      upr
  # 1 2019-08 51935 08 360042.7 322937.06 397148.3
  # 2 2022-08 47507 08 327338.1 292890.08 361786.1
  # 3 2025-08 18451 08 112734.5  44565.19 180903.9
}


sat_12_01_diff <-
  sat_01_tb |>
  dplyr::left_join(sat_12_tb, by = c("satelite_x", "satelite_y")) |>
  # Estimate differeces between the queimadas methods' forecast.
  dplyr::mutate(
    forecast_diff = purrr::map2(
      .x = forecast_12_df,
      .y = forecast_01_df,
      .f = function(forecast_12_df, forecast_01_df) {
        if(is_made_of_na(forecast_12_df) || is_made_of_na(forecast_01_df)) {
          return(NA)
        }
        cnames <- c("fit", "lwr", "upr")
        res <- forecast_12_df[, cnames] - forecast_01_df[, cnames]
        per <- forecast_12_df["period"]
        res <- cbind(per, res)
        colnames(res) <- c(
          colnames(res)[1],
          paste0(colnames(res)[-1], "_diff")
        )
        return(res)
      }
    )
  ) |>
  dplyr::mutate(
    plot_forecast_diff = purrr::map(
      .x = forecast_diff,
      .f = function(forecast_diff) {
        if(is_made_of_na(forecast_diff)) {
          return(NA)
        }
        forecast_diff["period_date"] <- paste0(forecast_diff[["period"]], "-15")
        forecast_diff["period_date"] <- as.Date(forecast_diff[["period_date"]])
        ggplot2::ggplot(data = forecast_diff) +
          ggplot2::geom_ribbon(
            mapping = ggplot2::aes(
              x = period_date,
              ymin = lwr_diff,
              ymax = upr_diff
            ),
            fill = "gray80"
          ) +
          ggplot2::geom_line(
            mapping = ggplot2::aes(
              x = period_date,
              y = fit_diff
            )
          ) +
          ggplot2::geom_point(
            mapping = ggplot2::aes(
              x = period_date,
              y = fit_diff
            )
          ) +
          ggplot2::xlab("Time") +
          ggplot2::ylab("Difference")
      }
    )
  )

logger::log_info("Creating regression plots of the reference satellites...")

for (i in seq_len(nrow(sat_12_tb))) {
  sat_x <- sat_12_tb[["satelite_x"]][[i]]
  sat_y <- sat_12_tb[["satelite_y"]][[i]]
  lm_obj <- sat_12_tb[["lm"]][[i]]
  p <- sat_12_tb[["plot_lm_12"]][[i]]
  plot_file <- file.path(
    out_dir,
    "figures",
    paste0("plot_queimadas_lm_12_", sat_y, "_along_", sat_x, ".png")
  )
  logger::log_info("Saving linear model plot to file: ", plot_file)
  ggplot2::ggsave(
    filename = plot_file,
    plot = p,
    width = plot_size_a5_ls[["width"]],
    height = plot_size_a5_ls[["height"]],
    units = plot_size_a5_ls[["units"]]
  )
}

logger::log_info(
  "Creating regression plots (month-by-month) of the reference satellites..."
)

for (i in seq_len(nrow(sat_01_tb))) {
  sat_x <- sat_01_tb[["satelite_x"]][[i]]
  sat_y <- sat_01_tb[["satelite_y"]][[i]]
  p <- sat_01_tb[["plot_lm_01"]][[i]]
  plot_file <- file.path(
    out_dir,
    "figures",
    paste0("plot_queimadas_lm_01_", sat_y, "_along_", sat_x, ".png")
  )
  if (is.na(p)) {
    logger::log_info(
      "Skipping empty plot (NA): ",
      basename(plot_file)
    )
    next()
  }
  logger::log_info(
    "Saving linear model 01 plot to file: ",
    plot_file
  )
  ggplot2::ggsave(
    filename = plot_file,
    plot = p,
    width = plot_size_a5_ls[["width"]],
    height = plot_size_a5_ls[["height"]],
    units = plot_size_a5_ls[["units"]]
  )
}

logger::log_info("Writting lm 01 regression parameters to CSV and LATEX...")

lm_01_param_tb <-
  sat_01_tb |>
  dplyr::select(satelite_x, satelite_y, lm_01_model_param) |>
  tidyr::unnest(lm_01_model_param) |>
  # NOTE: Avoid CSV problems in LaTeX caused by underscores in column names.
  dplyr::rename(
    satelitex = satelite_x,
    satelitey = satelite_y,
    month = month,
    term = term,
    estimate = estimate,
    stderror = std.error,
    statistic = statistic,
    pvalue = p.value,
    conflow = conf.low,
    confhigh = conf.high
  ) |>
  dplyr::group_split(satelitex, satelitey) |>
  purrr::map(
    .f = function(x) {
      sat_x <- unique(x[["satelitex"]])
      sat_y <- unique(x[["satelitey"]])
      out_file <-
        file.path(
          out_dir,
          "tables",
          paste0("queimadas_method_lm_01_param_x_", sat_x, "_y_", sat_y)
        )
      x |>
        janitor::clean_names() |>
        get_latex_char() |>
        readr::write_csv(
          file = paste0(out_file, ".csv")
        )
      x |>
        dplyr::select(
          month, term, estimate, stderror,
          pvalue, conflow, confhigh
        ) |>
        dplyr::mutate(
          month = stringr::str_sub(month, start = 7, end = 9)
        ) |>
        kableExtra::kbl(
          format = "latex",
          digits = 2,
          booktabs = TRUE,
          longtable = TRUE,
          linesep = "",
          align = "ccrrrrr",
          caption = sprintf(
            "Parameters of the monthly linear regressions of %s as a function of %s. Each monthly regression is determined by two parameters, its intercept and its slope (\\textit{x}).",
            Hmisc::latexTranslate(sat_y),
            Hmisc::latexTranslate(sat_x)
          ),
          label = basename(out_file),
          col.names = c(
            "Month", "Term", "Estimate", "Std. Error",
            "P Value", "Lower", "Upper"
          )
        ) |>
        kableExtra::kable_styling(
          latex_options = c("striped", "repeat_header", "hold_position"),
          position = "center"
        ) |>
        readr::write_lines(
          file = paste0(out_file, ".tex")
        )
    }
  )

logger::log_info("Writting lm 01 regression forecast to CSV and LATEX...")

lm_01_forecast_tb <-
  sat_01_tb |>
  dplyr::select(satelite_x, satelite_y, forecast_01_df) |>
  dplyr::mutate(
    is_forecast_na = purrr::map_lgl(
      .x = forecast_01_df,
      .f = is_made_of_na
    )
  ) |>
  dplyr::filter(is_forecast_na == FALSE) |>
  dplyr::select(-is_forecast_na) |>
  tidyr::unnest(forecast_01_df) |>
  dplyr::select(satelite_x, satelite_y, period, n, fit, lwr, upr) |>
  # NOTE: Avoid CSV problems in LaTeX caused by underscores in column names.
  dplyr::rename(
    satelitex = satelite_x,
    satelitey = satelite_y,
    obs = n
  ) |>
  dplyr::group_split(satelitex, satelitey) |>
  purrr::map(
    .f = function(x) {
      sat_x <- unique(x[["satelitex"]])
      sat_y <- unique(x[["satelitey"]])
      out_file <-
        file.path(
          out_dir,
          "tables",
          paste0(
            "queimadas_method_lm_01_forecast_x_", sat_x, "_y_", sat_y
          )
        )
      x <-
        x |>
        dplyr::arrange(period, satelitex, satelitey)
      # NOTE: Write the raw data to CSV with LaTeX's character escape.
      x |>
        janitor::clean_names() |>
        get_latex_char() |>
        readr::write_csv(
          file = paste0(out_file, ".csv")
        )
      # NOTE: Write straight to LaTeX's table.
      x |>
        dplyr::select(period, obs, fit, lwr, upr) |>
        kableExtra::kbl(
          format = "latex",
          digits = 2,
          booktabs = TRUE,
          longtable = TRUE,
          linesep = "",
          align = "crrrr",
          caption = sprintf(
            "Monthly continuity of aggregated %s fire data estimated from %s.",
            Hmisc::latexTranslate(sat_y),
            Hmisc::latexTranslate(sat_x)
          ),
          label = basename(out_file),
          col.names = c("Period", "Obs.", "Fit", "Lower", "Upper")
        ) |>
        kableExtra::kable_styling(
          latex_options = c("striped", "repeat_header", "hold_position")
        ) |>
        readr::write_lines(
          file = paste0(out_file, ".tex")
        )
      # Format the table using the Queimadas' style.
      table_tb <- get_queimadas_web_table(data_tb = x)
      out_file_con <- paste0(out_file, "_continuity")
      table_tb |>
        get_queimadas_web_table_latex(
          tab_label = out_file_con,
          caption = sprintf(
            "Monthly continuity of %s fire data estimated from %s.",
            Hmisc::latexTranslate(sat_y),
            Hmisc::latexTranslate(sat_x)
          )
        ) |>
        readr::write_lines(
          file = paste0(out_file_con, ".tex")
        )
    }
  )

logger::log_info("Writing lm equations to CSV...")

lm_12_param_tb <-
  sat_12_tb |>
  dplyr::mutate(
    equation = purrr::map_chr(
      .x = lm_12,
      .f = get_lm_equation
    ),
    r2 = purrr::map_chr(
      .x = lm_12,
      .f = function(x) {
        sprintf("%.2f", get_lm_r2(lm_obj = x, adjusted = TRUE))
      }
    )
  ) |>
  dplyr::select(satelite_x, satelite_y, equation, r2) |>
  get_latex_char() |>
  readr::write_csv(
    file = file.path(
      out_dir,
      "tables",
      "queimadas_method_lm_equation.csv"
    )
  )

logger::log_info("Writing lm outliers to CSV...")

lm_12_outliers_tb <-
  sat_12_tb |>
  dplyr::mutate(
    outliers_file = file.path(
      out_dir,
      "tables",
      paste0(
        "outliers_queimadas_lm_12_", satelite_y, "_along_", satelite_x, ".csv"
      )
    )
  ) |>
  dplyr::mutate(
    write_csv_file = purrr::map2_chr(
      .x = lm_12_data,
      .y = outliers_file,
      .f = function(lm_data, outliers_file) {
        lm_data |>
          dplyr::rename(outlier = is_outlier) |>
          dplyr::filter(outlier == TRUE) |>
          get_latex_char() |>
          readr::write_csv(
            file = outliers_file
          )
        return(outliers_file)
      }
    )
  )

logger::log_info("Creating break lines on August of each year...")

break_lines <-
  get_break_lines_year(
    data_tb = brazil_ym_tb,
    period_col = "period",
    break_pattern = "-08$"
  ) |>
  period_to_date()

logger::log_info("Plot forecast using queimadas method...")

for (i in seq_len(nrow(sat_12_tb))) {
  sat_x <- sat_12_tb[["satelite_x"]][[i]]
  sat_y <- sat_12_tb[["satelite_y"]][[i]]
  p <-
    sat_12_tb[["plot_queimadas_12"]][[i]] +
    ggplot2::scale_x_continuous(breaks = break_lines) +
    ggplot2::xlab("Time") +
    ggplot2::ylab("Number of events") +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(
        angle = 90,
        vjust = 0.5,
        hjust = 1
      )
    ) +
    ggplot2::labs(
      title = sprintf("Transformation of %s into %s", sat_x, sat_y),
      subtitle = sprintf(
        "Forecast (blue line) versus observations (%s red crosses, %s black plusses)",
        sat_y, sat_x
      )
    )
  plot_file <- file.path(
    out_dir,
    "figures",
    paste0("plot_forecast_12_", sat_y, "_along_", sat_x, ".png")
  )
  logger::log_info("Saving plot to file: ", basename(plot_file))
  ggplot2::ggsave(
    filename = plot_file,
    plot = p,
    width = plot_size_a5_ls[["width"]],
    height = plot_size_a5_ls[["height"]],
    units = plot_size_a5_ls[["units"]]
  )
}

logger::log_info("Plot forecast using queimadas (1-month) method...")

for (i in seq_len(nrow(sat_01_tb))) {
  sat_x <- sat_01_tb[["satelite_x"]][[i]]
  sat_y <- sat_01_tb[["satelite_y"]][[i]]
  p <-
    sat_01_tb[["plot_queimadas_01"]][[i]] +
    ggplot2::scale_x_continuous(breaks = break_lines) +
    ggplot2::xlab("Time") +
    ggplot2::ylab("Number of events") +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(
        angle = 90,
        vjust = 0.5,
        hjust = 1
      )
    ) +
    ggplot2::labs(
      title = sprintf("Transformation of %s into %s", sat_x, sat_y),
      subtitle = sprintf(
        "Forecast (blue line) versus observations (%s red crosses, %s black plusses)",
        sat_y, sat_x
      )
    )
  plot_file <- file.path(
    out_dir,
    "figures",
    paste0("plot_forecast_01_", sat_y, "_along_", sat_x, ".png")
  )
  logger::log_info("Saving plot to file: ", basename(plot_file))
  ggplot2::ggsave(
    filename = plot_file,
    plot = p,
    width = plot_size_a5_ls[["width"]],
    height = plot_size_a5_ls[["height"]],
    units = plot_size_a5_ls[["units"]]
  )
}

logger::log_info(
  "Plot differences between queimadas methods (12 and 1 month)..."
)

for (i in seq_len(nrow(sat_tb))) {
  sat_x <- sat_tb[["satelite_x"]][[i]]
  sat_y <- sat_tb[["satelite_y"]][[i]]
  p <-
    sat_12_01_diff[["plot_forecast_diff"]][[i]] +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(
        angle = 90,
        vjust = 0.5,
        hjust = 1
      )
    ) +
    ggplot2::scale_x_continuous(breaks = break_lines) +
    ggplot2::labs(
      title = "Forecast differences using the Queimadas method 12 versus 1 month",
      subtitle = sprintf(
        "Differences in forecasts of %s using %s",
        sat_y,
        sat_x
      ),
      x = "Time",
      y = "Differentec in number of events"
    )
  plot_file <- file.path(
    out_dir,
    "figures",
    paste0(
      "plot_forecast_differences_12_vs_1_",
      sat_y,
      "_along_",
      sat_x,
      ".png"
    )
  )
  logger::log_info("Saving plot to file: ", basename(plot_file))
  ggplot2::ggsave(
    filename = plot_file,
    plot = p,
    width = plot_size_a5_ls[["width"]],
    height = plot_size_a5_ls[["height"]],
    units = plot_size_a5_ls[["units"]]
  )
}

logger::log_info("Finished!")
