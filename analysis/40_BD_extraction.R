################ Title: 00_explore  ################ 

## Author: Etienne G. Henry
## Date: 15 November 2023

# Initialization ----

# I. Create spatial units polygons: country for breeding populations ----

# European countries in the migratory flyway
AE_flyway <- sf::st_read(dsn="data/00_raw_data/GIS_layers/st_area_50m.shp") |>
  sf::st_transform(crs = "ESRI:54009") |>
  dplyr::group_by(NAME) |> 
  dplyr::summarize(geometry = sf::st_union(geometry))  |>
  dplyr::rename(country = NAME)

## Summarize population (species breeding in a European country) for which we have tracking data 
pop_BD <-  sf::st_read(dsn="data/00_raw_data/tracking_data/ds_final_25MAY2022a.gpkg") |>
  dplyr::select(fix, sensor,species = sps, country, population = final_ds_id,id, f_bio_yr, period = bhvr1, dt, year, yday)  |> 
  # No trends for Italian Osprey
  dplyr::filter(population != "Pan_hal_ITA") |>
  sf::st_drop_geometry() |>
  dplyr::group_by(population, country) |>
  dplyr::summarise() |>
  # No trends for Kaliningrad species
  dplyr::filter(country != "Kaliningrad")

BD_pop_space_units <- dplyr::left_join(pop_BD, AE_flyway)

sf::st_write(obj = BD_pop_space_units, 
  dsn = "data/01_derived_data/40_breeding/shape_pop/41_BD_pop_country_space_units.shp",
  delete_layer = T)

## Import data ----

# Trend data
erlob_trend <- read.csv("data/01_derived_data/50_trends/demo_trends.csv") |>
  tidyr::separate(short_period, into = c("erlob_short_min", "erlob_short_max"), sep = "-") |>
  tidyr::separate(long_period, into = c("erlob_long_min", "erlob_long_max"), sep = "-") |>
  tidyr::separate(pecbms_period, into = c("pecbms_min", "pecbms_max"), sep = "-")

#Months of breeding season considered in the analysis 
BD_months <- c("03","04","05","06") # remove august

BD_pop_space_units <- sf::st_read("data/01_derived_data/40_breeding/shape_pop/41_BD_pop_country_space_units.shp")

# II. Extract predictors ----

# Import extraction functions
source("R/00_extraction_f.R")

# 41. LCST ----

source("analysis/40_BD_extraction/41_BD_LCST.R")

# 42. Tree canopy ----

source("analysis/40_BD_extraction/42_BD_tree.R")

# 43. NDVI ----

source("analysis/40_BD_extraction/43_BD_NDVI.R")

# 44. HFP ----

source("analysis/40_BD_extraction/44_BD_HFP.R")

# 45. Rainfall ----

source("analysis/40_BD_extraction/45_BD_rainfall.R")

# 46. Temperature ----

source("analysis/40_BD_extraction/46_BD_scPDSI.R")

# 47. scPDSI ----

source("analysis/40_BD_extraction/47_BD_temperature.R")

# 48. Hunting ----

source("analysis/40_BD_extraction/48_BD_hunting.R")

# 49. Agricultural intensification ----

source("analysis/40_BD_extraction/49_BD_agintens.R")

# 491. Powerlines ----

source("analysis/40_BD_extraction/491_BD_powerlines.R")

# End ----
rm(list = ls())
graphics.off()

