#' Get the dates of usage of the reference satellites
#'
#' @description
#' This function returns the time interval in which the Queimadas program used
#' each of the reference satellites.
#'
#' @returns a data frame (tibble) with data about the time intervals of the
#' reference satellites in the Queimadas program:
#'
#' * id an integer(1).
#' * satellite a character(1). Satellite's name.
#' * sensor a character(1). Name of the sensor on board of the satellite.
#' * launch_date a Date(1) object.
#' * from,to a Date(1). Date from which the reference satellite is (or was)
#' used as reference satellite by the Queimadas program.
#'
#' @seealso
#' Queimadas program, frequently asked questions, questions 7, 38, and 39
#' `https://terrabrasilis.dpi.inpe.br/queimadas/portal/pages/secao_informacoes/faq/index.html`
#'
#' @export
#'
get_queimadas_dates <- function() {
  from <- to <- NULL
  res <-
    tibble::tribble(
      ~id, ~satellite, ~sensor, ~launch_date, ~from, ~to,
      1L, "NOAA-12", "AVHRR", "1991-05-14", "1998-06-01", "2002-07-03",
      2L, "AQUA_M-T", "MODIS", "2002-05-04", "2002-07-07", NA,
      3L, "SUOMI-NPP", "VIIRS", "2011-10-28", NA, NA,
    ) |>
    dplyr::mutate(
      from = lubridate::as_date(from),
      to = lubridate::as_date(to)
    )

  return(res)
}

#' Get the MODIS collections
#'
#' @description
#' This function returns a data frame (tibble) with data regarding MODIS
#' collections.
#'
#' @returns a data frame (tibble) with the following columns:
#'
#' * id an integer.
#' * satellite a character(1). Satellite (or platform) name.
#' * sensor a character(1). Sensor's name.
#' * collection a character(1). MODIS collection number.
#' * from,to a Date(1) object. The dates of start and end of temporal coverage
#' of the collection.
#'
#' @seealso
#' Summary of the differences between various versions of MODIS data
#' `https://nsidc.org/data/modis/version-history`.
#'
#' @export
#'
get_modis_collections_dates <- function() {
  from <- to <- NULL
  res <-
    tibble::tribble(
      ~id, ~satellite, ~sensor, ~collection, ~from, ~to,
      1L, "AQUA", "MODIS", "V61", "2002-07-04", NA,
      2L, "TERRA", "MODIS", "V61", "2000-02-24", NA,
      3L, "AQUA", "MODIS", "V6", "2002-07-04", "2023-02-25",
      4L, "TERRA", "MODIS", "V6", "2000-02-24", "2022-02-17",
      5L, "AQUA", "MODIS", "V5", "2002-07-04", "2017-01-02",
      6L, "TERRA", "MODIS", "V5", "2000-02-24", "2017-01-02",
      7L, "AQUA", "MODIS", "V4", "2002-07-04", "2007-01-03",
      8L, "TERRA", "MODIS", "V4", "2000-02-24", "2007-01-03",
    ) |>
    dplyr::mutate(
      from = lubridate::as_date(from),
      to = lubridate::as_date(to)
    )
  return(res)
}

#
# @description
# Given a forecast data frame, format it to look like the the tables used in
# the Queimadas web page.
#
#
# @return a data frame where each year correspond to a row and each column to
# a month.
#
# @export




#' Format a forecast to look like Programa Queimadas web table
#'
#' @description
#' Format a tibble (year, month, forecast, etc) into one with years in the rows
#' and months in the columns. Version 2 can deal with forecast values 
#' represented by characters.
#'
#' @param data_tb a data frame representing a Queimadas forecast.
#'
#' @return a tibble (or NA). The tibble contains year data in the rows and
#' month data in the columns.
#'
#' @export
#'
get_queimadas_web_table <- function(data_tb) {
  f <- fit <- month <- period <- r <- year <- NULL
  stopifnot(
    "Missing columns in forecast data frame!" =
      c("period", "fit") %in% colnames(data_tb)
  )
  # Split the period into year and mont and then organize years into rows
  # months into columns.
  yxm_tb <-
    data_tb |>
    dplyr::select(period, fit) |>
    tidyr::separate(
      col = period,
      into = c("year", "month"),
      sep = "-"
    ) |>
    ymv2yrmc(
        cyear = "year",
        cmonth = "month",
        cvalue = "fit"
    )
  # Add the total of each year (rows).
  yxm_yt_tb <-
    yxm_tb |>
    dplyr::mutate(
      total = rowSums(
        dplyr::across(tidyselect::where(is.numeric)),
        na.rm = TRUE
      )
    )
  # Get the column totals (month and year total).
  ct_tb <-
    tibble::tribble(
      ~fname, ~f,
      "max", max,
      "mean", mean,
      "min", min
    ) |>
    dplyr::mutate(
      r = purrr::map(
        .x = f,
        .f = function(f, data_tb) {
          get_bottom_row(
            data_tb = data_tb,
            f = f,
            na_rm = TRUE
          )
        },
        data_tb = yxm_yt_tb
      )
    ) |>
    dplyr::select(-f) |>
    tidyr::unnest(r)
  # Merge the data and the bottom columns.
  res <-
    yxm_yt_tb |>
    dplyr::bind_rows(
      dplyr::rename(ct_tb, year = "fname")
    )
  return(res)
}

#' Get a LaTeX table code from a Queimadas web styled table
#'
#' @description
#' Take a data frame in the Queimadas web style and convert it the LaTeX code of
#' a simililar table.
#'
#' @param data_tb a data frame in the Queimadas style. Possibly resulting from
#' a call to `get_queimadas_web_table()`.
#' @param tab_label a character(1). Label for the LaTeX's reference.
#' @param caption a character(1).
#'
#' @return a character.
#'
#' @export
#'
get_queimadas_web_table_latex <- function(data_tb, tab_label, caption) {
  # Get the positions of the min and maximum values for each column.
  Year <- NULL

  # Format character into camel case.
  # Adapted from
  # https://stackoverflow.com/questions/11672050/how-to-convert-not-camel-case-to-camelcase-in-r
  camel <- function(x) {
    capit <- function(x) {
      paste0(toupper(substring(x, 1, 1)), substring(x, 2, nchar(x)))
    }
    return(
      sapply(
        X = strsplit(x, "\\."),
        FUN = function(x) paste(capit(x), collapse = "")
      )
    )
  }

  # Convert data frame to character.
  table_tex <-
    data_tb |>
    janitor::clean_names(case = "title") |>
    # NOTE: janitor::clean_names changes from "year" to "Year".
    dplyr::mutate(
      Year = camel(Year)
    ) |>
    dplyr::mutate(
      dplyr::across(
        tidyselect::where(is.numeric),
        ~ round(.x, digits = 1)
      )
    ) |>
    dplyr::mutate(
      dplyr::across(
        tidyselect::where(is.numeric),
        as.character
      )
    ) |>
    dplyr::mutate(dplyr::across(
      tidyselect::everything(),
      ~ replace(., is.na(.), "")
    ))

  # Get, for each column, the positions of the minimum and maximum values.
  pos_min <- c(NA, apply(X = data_tb[-1], FUN = which.min, MARGIN = 2))
  pos_max <- c(NA, apply(X = data_tb[-1], FUN = which.max, MARGIN = 2))
  stopifnot(length(pos_min) == ncol(data_tb))
  stopifnot(length(pos_max) == ncol(data_tb))

  # Color the maximum and mininum values by column.
  for (i in seq_along(pos_min)) {
    if (i == 1) next()
    table_tex[[pos_min[i], i]] <- kableExtra::cell_spec(
      table_tex[[pos_min[i], i]],
      format = "latex",
      background = "green"
    )
    table_tex[[pos_max[i], i]] <- kableExtra::cell_spec(
      table_tex[[pos_max[i], i]],
      format = "latex",
      background = "red"
    )
  }

  # Write to LaTeX's table using the Queimadas' webpage format.
  res <-
    table_tex |>
    kableExtra::kbl(
      digits = 1,
      row.names = FALSE,
      escape = FALSE,
      format = "latex",
      booktabs = TRUE,
      longtable = TRUE,
      linesep = "",
      align = "crrrrrrrrrrrrrr",
      caption = caption,
      label = tab_label
      # col.names = lapply(X = seq_along(.), FUN = function(x) {
      #   names <- paste("Var", x, sep = " ")
      # })
    ) |>
    kableExtra::kable_styling(
      latex_options = c("repeat_header", "hold_position")
    ) |>
    kableExtra::row_spec(
      row = nrow(data_tb) - 3,
      hline_after = TRUE
    ) |>
    kableExtra::row_spec(
      row = nrow(data_tb),
      background = "green"
    ) |>
    kableExtra::row_spec(
      row = nrow(data_tb) - 2,
      background = "red"
    )

  return(res)
}



#' Get the path and row in the given file name
#'
#' @description
#' Given a file path, return the path and row embedded in it.
#'
#' @param file_path a character(1). A path to a file (e.g.
#' "active-fires_233_067.RDS").
#'
#' @return a character(1). The path and row in the file name (e.g. "233_067").
#'
#' @export
#'
get_file_path_row <- function(file_path) {
  pr <-
    file_path |>
    basename() |>
    tools::file_path_sans_ext() |>
    stringr::str_match(
      pattern = "_[0-9]{3}_[0-9]{3}"
    ) |>
    stringr::str_sub(start = 2L)
  if(is.na(pr)) {
    warning(sprintf("No path_row found in file's name %s", basename(file_path)))
  }
  return(pr)
}



#' Get the state name abbrevaition in the given file name
#'
#' @description
#' Given a file path, return the state abbreviation embedded in it. The states'
#' abbreviations are available in the table `queimadas::brstate_tb`.
#'
#' @param file_path a character(1). A path to a file (e.g.
#' "active-fires_SP.RDS").
#'
#' @return a character(1). The state abbreviation in the file name (e.g. "SP").
#'
#' @export
#'
get_file_state <- function(file_path) {
  st <-
    file_path |>
    basename() |>
    tools::file_path_sans_ext() |>
    stringr::str_match(
      pattern = "_[A-Z]{2}"
    ) |>
    stringr::str_sub(start = 2L)
  if(is.na(st)) {
    warning(sprintf("No state found in file's name %s", basename(file_path)))
  }
  return(st)
}



#' Get the biome name abbrevaition in the given file name
#'
#' @description
#' Given a file path, return the biome abbreviation embedded in it. The biomes'
#' abbrevaitions are available in the table `queimadas::biomes_tb`.
#'
#' @param file_path a character(1). A path to a file (e.g.
#' "active-fires_AA.RDS").
#'
#' @return a character(1). The biome abbrevaition in the file name (e.g. "AA").
#'
#' @export
#'
get_file_biome <- function(file_path) {
  bm <- get_file_state(file_path)
  return(bm)
}



#' Transform a year-month-table into a year-row and month-column one
#'
#' @description
#' Given a 3-column data frame (year, month, value ), get a new data frame 
#' where the years are in the rows and the months in the columns.
#'
#' @param data_df a data frame.
#' @param cyear,cmonth,cvalue a character(1). Column names in `data_df`.
#'
#' @return a tibble 
#'
#' @export
#'
ymv2yrmc <- function(data_df, cyear, cmonth, cvalue) {
  .data <- month_names <- NULL
  stopifnot("Columns not found!" =
      all(c(cyear, cmonth, cvalue) %in% colnames(data_df)))
  expected_months <- sprintf("%02d", 1:12)
  stopifnot(
    "No valid month found in data!" = 
    any(expected_months %in% unique(as.character(data_df[[cmonth]])))
  )

  my_na <- NA_real_
  if (inherits(x = data_df[[cvalue]], what = "character") ||
    inherits(x = data_df[[cvalue]], what = "factor")) {
    my_na <- NA_character_
  }

  # Are months complete?
  months_found <-
    data_df |>
    dplyr::pull(.data[[cmonth]]) |>
    as.character() |>
    unique() |>
    sort()
  months_missing <- setdiff(expected_months, months_found)

  # Re-shape the given data.
  yrmc_df <-
    data_df |>
    dplyr::mutate(
      month_names = stringr::str_c("m", .data[[cmonth]])
    ) |>
    tidyr::pivot_wider(
      id_cols = tidyselect::all_of(cyear),
      names_from = month_names,
      values_from = tidyselect::all_of(cvalue)
    ) |>
    dplyr::arrange(.data[[cyear]])

  # Add the missing months.
  if (length(months_missing) > 0) {
    yrmc_df[paste0("m", months_missing)] <- my_na
  }
 
  # Sort columns.
  yrmc_df <- yrmc_df[unique(c(cyear, sort(colnames(yrmc_df))))]

  return(yrmc_df)
}



#' @rdname get_queimadas_web_table
#'
#' @param fc_ts A tibble with a forecast.
#' @param path_row a varible with the spatial units of analysis.
#' @param period a variable with the time period of aggregation.
#' @param ts_value a variable with predictions.
#' @param ts_upr a variable with the upper bound of the prediciton. This is
#' used to value of the confidence interval.
#'
#' @export
#'
get_queimadas_web_table2 <- function(fc_ts, path_row, period, ts_value, ts_upr) {
  ci <- data_ts <- data_ts_web <- m <- y <- NULL
  if (nrow(fc_ts) == 0) {
    return(NA)
  }
  res <- 
    fc_ts |>
    dplyr::select({{path_row}}, {{period}}, {{ts_value}}, {{ts_upr}}) |>
  #   # Merge forecast and confidence intervals into a single column.
  #   # NOTE: Assume the same absolute differente between both, the lower and
      #   upper CI, to the forecast. That way, we just need the upper CI to
      #   estimate the difference.
  dplyr::mutate(
    ci = stringr::str_c("+/-", round({{ts_upr}} - {{ts_value}}, digits = 1), sep = ""),
    {{ts_value}} := stringr::str_c(round({{ts_value}}, digits = 1), ci, sep = " ")
  ) |>
  dplyr::select({{path_row}}, {{period}}, {{ts_value}}) |>
  tidyr::nest(
    .by = {{path_row}},
    .key = "data_ts"
  ) |>
  dplyr::mutate(
    data_ts_web = purrr::map(
      .x = data_ts,
      #.f = function(data_ts, path_row, filepath) {
      .f = function(data_ts) {
        ymrc_tb <-
          data_ts |>
          tidyr::separate(
            col = {{period}},
            into = c("y", "m"),
            sep = "-"
          ) |>
          dplyr::select(y, m, {{ts_value}}) |>
          #NOTE: Workaround convert the data-masking ts_value into a fixed
          # column (tmp_val) in order to use the known character name in a call
          # to ymv2yrmc.
          dplyr::mutate(
            tmp_val = {{ts_value}}
          ) |>
          ymv2yrmc(
            cyear = "y",
            cmonth = "m",
            cvalue = "tmp_val"
          )
        return(ymrc_tb)
      }
    )
  ) |>
  dplyr::select(-data_ts) |>
  tidyr::unnest(data_ts_web)

  return(res)
}



#' Create a period
#'
#' @description
#' Create a period vector using the given information.
#'
#' @param years an integer. The years to include.
#' @param months an integer. The months to include.
#'
#' @return a character with periods covering the combination of the given years
#' and months.
#'
#' @export
#'
#'
create_period <- function(years, months) {
  m <- sprintf(fmt = "%02d" , months)
  y <- years
  p <- expand.grid(y, m)
  p["period"] <- paste(p[["Var1"]], p[["Var2"]], sep = "-")
  p <- sort(p[["period"]])
  return(p)
}
