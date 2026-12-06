library(DBI)
library(dplyr)
library(tidyr)

library(queimadas)

sqlite_file <-
    "/home/alber/Documents/data/r_packages/queimadas/fire_grid.sqlite"
table_name <- "fire_foci_grid"

out_dir <- "/home/alber/Documents/github/slides/queimadas/slides/figures_R/s10"


stopifnot("Database file not found!" = file.exists(sqlite_file))
stopifnot("Output directory not found!" = dir.exists(out_dir))

#---- Get data from the database ----

db_con <- DBI::dbConnect(RSQLite::SQLite(), dbname = sqlite_file)

brazil_yms_tb <-
  db_con |>
  get_brazil_year_month_state(table_name = table_name) |>
  dplyr::collect()

DBI::dbDisconnect(conn = db_con)
rm(db_con)



#---- Split data by state ----

sat_char <- c(
  "AQUA_M-T",
  "NOAA-12",
  "NPP-375-PM",
  "NPP-375D",
  "NOAA-20",
  "NOAA-21"
)

stopifnot(
  "There is a missmatch in the list of reference satellites!" = 
  all(sat_char %in% get_satellites())
)

stopifnot(
  "Reference satellite not found in data!" =
    all(sat_char %in% unique(brazil_yms_tb[["satelite"]]))
)

sat_tb <-
  sat_char |>
  tidyr::expand_grid(sat_char) |>
  magrittr::set_colnames(c("satelite_x", "satelite_y")) |>
  dplyr::filter(satelite_x != satelite_y)

stopifnot("Invalid number of columns!" = ncol(sat_tb) == 2)


# TODO: Use states abbreviations instead of names.
brstate_tb <-
  queimadas::brstate_tb |>
  dplyr::select(abbrev_state, estado = name_state) |>
  dplyr::mutate(estado = toupper(estado))

stopifnot(
  "Missmatch in states' names" =
  all(unique(brstate_tb[["estado"]]) %in% unique(brazil_yms_tb[["estado"]]))
    &&
  all(unique(brazil_yms_tb[["estado"]]) %in% unique(brstate_tb[["estado"]]))
)

# Split data by state and write them to disc.
state_tb <-
  brazil_yms_tb |>
  dplyr::left_join(
    y = brstate_tb,
    by = "estado"
  ) |>
  dplyr::mutate(estado = abbrev_state) |>
  dplyr::select(period, satelite, estado, n) |>
  tidyr::nest(
    data = tidyselect::everything(),
    .by = estado
  ) |>
  dplyr::mutate(
    out_file = purrr::map2_chr(
      .x = data,
      .y = estado,
      .f = function(data, estado, out_dir) {
        # TODO: check if directory exists!
        out_file <- file.path(
          out_dir,
          "cell_ts",
          paste0("active-fires_", estado, ".RDS")
        )
        saveRDS(
          object = data,
          file = out_file
        )
        return(out_file)
      },
      out_dir = out_dir
    )
  )
