################ Title: Tracking data processing  ################ 

#   - Exclude populations not used in trend analyses
#   - Filter winter, autumn migration, and spring migration tracks with fewer than 3 points
#   - Export filtered point datasets
#   - Summarise number of individuals and most frequent sensor by population

# Author: Etienne G. Henry

# File paths
input_gpkg <- "data/00_raw_data/tracking_data/ds_final_25MAY2022a.gpkg"
winter_out <- "data/01_derived_data/10_winter/shape_hex/10_NB_flt_pts.shp"
autumn_out <- "data/01_derived_data/20_aut_mig/shape_hex/20_AM_flt_pts.shp"
spring_out <- "data/01_derived_data/30_spr_mig/shape_hex/30_SM_flt_pts.shp"
summary_out <- "data/01_derived_data/01_tracks_data/tracks_devices_nid.csv"

# Parameters
min_points_per_track <- 3

excluded_populations <- c(
  "Pan_hal_ITA", # Italian osprey
  "Cic_cic_KAL"  # Kaliningrad white storks
)

# Population-specific correction: remove breeding points from this autumn migration track
special_autumn_track <- "data_001_Cir_gal_ESP.a80423_bioyr_2011_2012"
special_autumn_yday_min <- 275

# Functions ----

# Return id for tracks with fewer than min_points points
get_short_tracks <- function(data, period_name, min_points = 3) {
  data |>
    dplyr::filter(period == period_name) |>
    sf::st_drop_geometry() |>
    dplyr::count(f_bio_yr, name = "n_points") |>
    dplyr::filter(n_points < min_points) |>
    dplyr::pull(f_bio_yr)
}

# Count distinct individuals per population
count_individuals_by_population <- function(data, col_name) {
  data |>
    sf::st_drop_geometry() |>
    dplyr::group_by(population) |>
    dplyr::summarise(
      !!col_name := dplyr::n_distinct(id),
      .groups = "drop")
}

# Get most frequent sensor by population
get_dominant_sensor <- function(data) {
  data |>
    sf::st_drop_geometry() |>
    dplyr::count(population, sensor, name = "n") |>
    dplyr::group_by(population) |>
    dplyr::slice_max(order_by = n, n = 1, with_ties = FALSE) |>
    dplyr::ungroup() |>
    dplyr::select(population, sensor)
}

# Import raw tracking data ----
track_raw <- sf::st_read(input_gpkg, quiet = TRUE) |>
  dplyr::select(
    fix,
    sensor,
    species = sps,
    country,
    population = final_ds_id,
    id,
    f_bio_yr,
    period = bhvr1,
    dt,
    year,
    yday) |>
  dplyr::filter(!population %in% excluded_populations)

# 1. Winter tracks ----
winter_tracks_to_remove <- get_short_tracks(
  data = track_raw,
  period_name = "winter",
  min_points = min_points_per_track)

winter_filtered <- track_raw |>
  dplyr::filter(
    period == "winter",
    !f_bio_yr %in% winter_tracks_to_remove)

message(
  "Number of winter tracks with < ", min_points_per_track,
  " points: ", length(winter_tracks_to_remove))

winter_pop <- count_individuals_by_population(
  winter_filtered,
  col_name = "n_id_wint")

sf::write_sf(
  obj = winter_filtered,
  dsn = winter_out,
  delete_layer = TRUE)

# 2. Autumn migration tracks ----

autumn_raw <- track_raw |>
  dplyr::filter(period == "aut_mig") |>
  dplyr::filter(
    f_bio_yr != special_autumn_track | yday >= special_autumn_yday_min)

autumn_tracks_to_remove <- autumn_raw |>
  sf::st_drop_geometry() |>
  dplyr::count(f_bio_yr, name = "n_points") |>
  dplyr::filter(n_points < min_points_per_track) |>
  dplyr::pull(f_bio_yr)

autumn_filtered <- autumn_raw |>
  dplyr::filter(!f_bio_yr %in% autumn_tracks_to_remove)

raw_track_AM <- track_raw |> dplyr::filter(period == "aut_mig")
miss_pop <- setdiff( unique(raw_track_AM$population),unique(autumn_filtered$population))

message(
  "Number of autumn tracks with < ", min_points_per_track,
  " points: ", length(autumn_tracks_to_remove),
  " filtered pop: ", miss_pop)

autumn_pop <- count_individuals_by_population(
  autumn_filtered,
  col_name = "n_id_aut")

sf::write_sf(
  obj = autumn_filtered,
  dsn = autumn_out,
  delete_layer = TRUE)

# 3. Spring migration tracks ----
spring_tracks_to_remove <- get_short_tracks(
  data = track_raw,
  period_name = "spr_mig",
  min_points = min_points_per_track)

spring_filtered <- track_raw |>
  dplyr::filter(
    period == "spr_mig",
    !f_bio_yr %in% spring_tracks_to_remove)

message(
  "Number of spring tracks with < ", min_points_per_track,
  " points: ", length(spring_tracks_to_remove))

spring_pop <- count_individuals_by_population(
  spring_filtered,
  col_name = "n_id_spr")

sf::write_sf(
  obj = spring_filtered,
  dsn = spring_out,
  delete_layer = TRUE)

# 4. Device summary ----
pop_device <- get_dominant_sensor(track_raw)

# Manual corrections where metadata review indicated a different sensor assignment
pop_device <- pop_device |>
  dplyr::mutate(
    sensor = dplyr::case_when(
      population %in% c("Cuc_can_SWE", "Per_api_SWE", "Cuc_can_GBR", "Cuc_can_DNK", "Mil_mig_DEU") ~ "PTT",
      population == "Cir_pyg_GBR" ~ "GPS",
      TRUE ~ sensor))

# 5. Total number of tracked individuals by population ----
all_pop <- count_individuals_by_population(
  track_raw,
  col_name = "n_id_all")

# 6. Compile and export summary table ----
tracks_summary <- pop_device |>
  dplyr::full_join(all_pop, by = "population") |>
  dplyr::full_join(winter_pop, by = "population") |>
  dplyr::full_join(autumn_pop, by = "population") |>
  dplyr::full_join(spring_pop, by = "population") |>
  dplyr::arrange(population)

write.csv(x, "data/01_derived_data/01_tracks_data/tracks_devices_nid.csv",row.names = F)