library(DBI)
library(dplyr)
library(tidyr)

library(queimadas)

sqlite_file <-
    "/home/alber/Documents/data/r_packages/queimadas/fire_grid.sqlite"
table_name <- "fire_foci_grid"

out_dir <- "/home/alber/Documents/github/slides/queimadas/slides/figures_R/s13"


stopifnot("Database file not found!" = file.exists(sqlite_file))
stopifnot("Output directory not found!" = dir.exists(out_dir))

#---- Get data from the database ----

db_con <- DBI::dbConnect(RSQLite::SQLite(), dbname = sqlite_file)

brazil_ymb_tb <-
  db_con |>
  get_brazil_year_month_biome(table_name = table_name) |>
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
    all(sat_char %in% unique(brazil_ymb_tb[["satelite"]]))
)

sat_tb <-
  sat_char |>
  tidyr::expand_grid(sat_char) |>
  magrittr::set_colnames(c("satelite_x", "satelite_y")) |>
  dplyr::filter(satelite_x != satelite_y)

stopifnot("Invalid number of columns!" = ncol(sat_tb) == 2)


# Use biomes abbreviations instead of names.
biomes_tb <-
  queimadas::biomes_tb |>
  dplyr::select(abbrev_biome, bioma = name_biome)

# Remove NA from the vector of biomes in the data before check.
found_biomes <- unique(brazil_ymb_tb[["bioma"]])
found_biomes <- found_biomes[is.na(found_biomes) == FALSE]
stopifnot(
  "Missmatch in biomes' names" =
  all(unique(biomes_tb[["bioma"]]) %in% found_biomes)
    &&
  all(found_biomes %in% unique(biomes_tb[["bioma"]]))
)

# Split data by state and write them to disc.
biome_tb <-
  brazil_ymb_tb |>
  dplyr::left_join(
    y = biomes_tb,
    by = "bioma"
  ) |>
  dplyr::mutate(bioma = abbrev_biome) |>
  dplyr::select(period, satelite, bioma, n) |>
  tidyr::nest(
    data = tidyselect::everything(),
    .by = bioma
  ) |>
  dplyr::mutate(
    out_file = purrr::map2_chr(
      .x = data,
      .y = bioma,
      .f = function(data, bioma, out_dir) {
        # TODO: check if directory exists!
        out_file <- file.path(
          out_dir,
          "cell_ts",
          paste0("active-fires_", bioma, ".RDS")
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
