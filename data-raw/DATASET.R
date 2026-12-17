library(dplyr)
library(geobr)
library(sf)

geobr_year <- 2025

brstate_sf <-
  geobr::read_state(
    year = geobr_year,
    simplified = TRUE,
    output = "sf",
    showProgress = FALSE,
    cache = TRUE,
    verbose = FALSE
  ) |>
  dplyr::select(
    code_state,
    abbrev_state,
    name_state,
    code_region,
    name_region
  )

brstate_tb <-
  brstate_sf |>
  sf::st_drop_geometry()

biomes_sf <-
  geobr::read_biomes(
    year = geobr_year,
    simplified = TRUE
  )

biomes_tb <-
  tibble::tribble(
    ~abbrev_biome, ~name_biome, 
    "AA", "Amazônia",
    "CA", "Caatinga",
    "CO", "Cerrado",
    "MC", "Mata Atlântica",
    "PP", "Pampa",
    "PL", "Pantanal"
)

stopifnot(
  "Inconsistent biome names detected!" = 
  all(biomes_tb[["name_biome"]] %in% biomes_sf[["name_biome"]]) &&
    all(biomes_sf[["name_biome"]] %in% biomes_tb[["name_biome"]])
)

biomes_sf <-
  biomes_sf |>
  dplyr::left_join(
    y = biomes_tb,
    by = "name_biome"
  ) |>
  dplyr::select(code_biome, abbrev_biome, name_biome, year)

grid_gpk <- path.expand(
  "~/Documents/github/queimadas/inst/extdata/data/grade_tm_util.gpkg"
)
stopifnot("Grid geopackage not found!" = file.exists(grid_gpk))

grid_sf <-
  grid_gpk |>
  sf::read_sf()

biomes_sf <-
  biomes_sf |>
  sf::st_transform(crs = sf::st_crs(grid_sf))

brstate_sf <-
  brstate_sf |>
  sf::st_transform(crs = sf::st_crs(grid_sf))

# Get the grid's path & rows covering Brazil.
path_row_br <-
  grid_sf |>
  sf::st_intersection(y = biomes_sf) |>
  sf::st_drop_geometry() |>
  dplyr::pull(path_row) |>
  unique() |>
  sort()
# Filter the grid.
grid_sf <-
  grid_sf |>
  dplyr::filter(path_row %in% path_row_br)
rm(path_row_br)

# Get the grid's cell centroids, and match then to states and biomes.
grid_centroids_sf <-
  grid_sf |>
  sf::st_centroid()

grid_centroids <-
  grid_centroids_sf |>
  dplyr::select(path_row) |>
  sf::st_intersection(
    y = dplyr::select(biomes_sf, abbrev_biome)
  ) |>
  sf::st_intersection(
    y = dplyr::select(brstate_sf, abbrev_state)
  ) |>
  sf::st_drop_geometry()

grid_sf <-
  grid_sf |>
  dplyr::left_join(
    y = grid_centroids,
    by = "path_row"
  ) |>
  dplyr::select(
      "id", "gid", "path_row", "orbita", "ponto",
      "abbrev_biome", "abbrev_state", "geom"
  )

usethis::use_data(
  biomes_sf, biomes_tb,
  brstate_sf, brstate_tb,
  grid_sf,
  overwrite = TRUE
)



#---- Data for tests ----

lm_file <- path.expand(
  "~/Documents/results/r_packages/queimadas/cell_lm/active-fires_233_067_lm.RDS"
)
ts_file <- path.expand(
  "~/Documents/results/r_packages/queimadas/cell_ts/active-fires_233_067.RDS"
)
cell_224_065 <- path.expand(
  "~/Documents/github/slides/queimadas/slides/figures_R/s08/cell_lm/active-fires_224_065_lm.RDS"
)

test_lm <- readRDS(lm_file)
test_ts <- readRDS(ts_file)
cell_224_065 <- readRDS(cell_224_065)

usethis::use_data(test_ts, test_lm, cell_224_065, internal = TRUE, overwrite = TRUE)
