

# Tracking data
data_track <-  sf::st_read(dsn="data/00_raw_data/tracking_data/ds_final_25MAY2022a.gpkg") |>
      dplyr::select(fix, sensor,species = sps,country, population = final_ds_id,id, f_bio_yr, period = bhvr1, dt, year, yday) |>
  # No trends for Italian osprey and Kaliningrad white storks 
  dplyr::filter(population != "Pan_hal_ITA" & population != "Cic_cic_KAL")

# Nests location
all_nests <- sf::st_read(dsn="data/00_raw_data/Nests_GPS_PTT/All_nests_GPS-PTT_FINAL_Jun23.shp") |>
    dplyr::filter(type %in% c("final_nest_1", "nest")) |>
    dplyr::distinct()
  
# Define the bounding box and projection for cropping
box <- c(xmin = -30, ymin = -36, xmax = 62, ymax = 74)
  
# Build discrete global hexagonal grids (resolution = 6, cell size 69,968km2) and Mollweid projection
grids_6 <- dggridR::dgconstruct(res = 6) |>
  dggridR::dgearthgrid() |>
  sf::st_crop(box) |>
  sf::st_transform(crs = "ESRI:54009")

# 1. Data processing ----

## a. Correction of nest IDs ----

nests_c <- correct_nests(nests_location = all_nests)

## b. Filtering winter tracks -----

# Filter for tracks with very few points (<= 2 points)
winter_tracks_r <- data_track |>
  dplyr::filter(period == "winter") |>
  sf::st_drop_geometry() |>
  dplyr::group_by(f_bio_yr) |>
  dplyr::summarise(n = dplyr::n()) |>
  dplyr::filter(n <= 2) |>
  dplyr::pull(f_bio_yr) 

# Filter winter data to exclude tracks with < 3 points
data_wint <- data_track |>
  dplyr::filter(period == "winter") |>
  dplyr::rename(geometry = geom) |> 
  dplyr::filter(!f_bio_yr %in% winter_tracks_r) 

cat("Number of winter tracks with < 3 points =",
    length(winter_tracks_r))

## c. Correction aut_mig tracks ----
aut_mig <- data_track |>
  dplyr::filter(period == "aut_mig") |>
  # Remove breeding points
  dplyr::filter(f_bio_yr !=  "data_001_Cir_gal_ESP.a80423_bioyr_2011_2012" | yday >= 275 ) 

# Filter for tracks that have 1 point
aut_tracks_r <- aut_mig |>
  sf::st_drop_geometry() |>
  dplyr::group_by(f_bio_yr) |>
  dplyr::summarise(n= n()) |>
  dplyr::filter(n <= 2) |>
  dplyr::pull(f_bio_yr)

aut_mig_f <- aut_mig |>
  dplyr::filter(!f_bio_yr %in% aut_tracks_r)

cat("Number of winter tracks with < 3 points =",
    length(aut_tracks_r))

# Save flt points
sf::write_sf(obj = aut_mig_f,
         dsn = "data/01_derived_data/20_aut_mig/shape_hex/20_AM_flt_pts.shp",
         delete_layer = T) 


## d. Correction spr_mig tracks ----
spr_mig <- data_track |>
  dplyr::filter(period == "spr_mig")

# Filter for tracks that have 1 point
spr_tracks_r <- spr_mig |>
  sf::st_drop_geometry() |>
  dplyr::group_by(f_bio_yr) |>
  dplyr::summarise(n= n()) |>
  dplyr::filter(n <= 2) |>
  dplyr::pull(f_bio_yr)

# n = 35 tracks
spr_mig_f <- spr_mig |>
  dplyr::filter(!f_bio_yr %notin% spr_tracks_r)

# Save flt points
sf::write_sf(obj = spr_mig,
         dsn = "data/01_derived_data/30_spr_mig/shape_hex/30_SM_flt_pts.shp",
         delete_layer = T) 