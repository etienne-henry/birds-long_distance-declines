
################ Title: 21_autumn_migration_distance ################ 

## Author: Etienne G. Henry
## Date: 15 April 2023

# Initialization ----

## Import library ----
{
  library(sf)
  library(lubridate)
  library(ggpubr)
  library(dplyr)
  library(units)
  library(dggridR)

  
  `%notin%` <- Negate(`%in%`)
}

## Import raw data ----

{
  crs_proj <- "+proj=ortho +lat_0=18 +lon_0=10"
  

  ### THIS LAYER WAS CHANGED TO NOW FOLLOW DINERSTEIN ET AL. 2017 ###
  sahara_arabian <- sf::st_read(dsn="./data/GIS_layers/sahara_arabian_desert_simple.shp") |>
    st_transform(crs = "ESRI:54009")
  
  AE_flyway <- sf::st_read(dsn="./data/GIS_layers/st_area_50m.shp") |>
    dplyr::rename(country = NAME)
  
  AE_flyway_p <- AE_flyway |>
    st_transform(crs = crs_proj)
  
  data_moll <-  sf::st_read(dsn="./data/ds_final_25MAY2022a.gpkg") |>
      dplyr::select(fix, sensor,species = sps,country, population = final_ds_id,id, f_bio_yr, period = bhvr1, dt, year, yday)

  
  #GET NESTS
  all_nests <- sf::st_read(dsn="./data/Nests_GPS_PTT/All_nests_GPS-PTT_FINAL_Jun23.shp") |>
    dplyr::filter(type %in% c("final_nest_1", "nest")) |>
    dplyr::distinct()
  
  # Define the bounding box and projection for cropping
  box <- c(xmin = -30, ymin = -36, xmax = 62, ymax = 74)
  
  # Construct and Mollweid projection
  
  grids_6 <- dgconstruct(res = 6) |>
    dgearthgrid() |>
    st_crop(box) |>
    st_transform(crs = "ESRI:54009")
  
}


# 1. Data processing ----

## a. Correction nests ----

{
  all_nests$id_burst[all_nests$id_burst=="data_001_Cir_gal_ESP.a44787g_2009"] <- "data_001_Cir_gal_ESP.a44787_2009"
  all_nests$id_burst[all_nests$id_burst=="data_001_Cir_gal_ESP.a80421g_2009"] <- "data_001_Cir_gal_ESP.a80421_2009"
  all_nests$id_burst[all_nests$id_burst=="data_001_Cir_gal_ESP.a80422g_2008"] <- "data_001_Cir_gal_ESP.a80422_2008"
  all_nests$id_burst[all_nests$id_burst=="data_001_Cir_gal_ESP.a80423g_2008"] <- "data_001_Cir_gal_ESP.a80423_2008"
  all_nests$id_burst[all_nests$id_burst=="data_001_Cir_gal_ESP.a80423g_2011"] <- "data_001_Cir_gal_ESP.a80423_2011"
  all_nests$id_burst[all_nests$id_burst=="data_001_Cir_gal_ESP.a80424g_2009"] <- "data_001_Cir_gal_ESP.a80424_2009"
  all_nests$id_burst[all_nests$id_burst=="data_002_Cir_gal_ITA.a56810g_2010"] <- "data_002_Cir_gal_ITA.a56810_2010"
  all_nests$id_burst[all_nests$id_burst=="data_002_Cir_gal_ITA.a56810Ag_2011"] <- "data_002_Cir_gal_ITA.a56810A_2011"
  all_nests$id_burst[all_nests$id_burst=="data_002_Cir_gal_ITA.a56813g_2010"] <- "data_002_Cir_gal_ITA.a56813_2010"
  all_nests$id_burst[all_nests$id_burst=="data_002_Cir_gal_ITA.a57007Ag_2013"] <- "data_002_Cir_gal_ITA.a57007A_2013"
  all_nests$id_burst[all_nests$id_burst=="data_002_Cir_gal_ITA.a57007Ag_2014"] <- "data_002_Cir_gal_ITA.a57007A_2014"
  all_nests$id_burst[all_nests$id_burst=="data_002_Cir_gal_ITA.a57007Ag_2015"] <- "data_002_Cir_gal_ITA.a57007A_2015"
  all_nests$id_burst[all_nests$id_burst=="data_002_Cir_gal_ITA.a57007Ag_2016"] <- "data_002_Cir_gal_ITA.a57007A_2016"
  all_nests$id_burst[all_nests$id_burst=="data_002_Cir_gal_ITA.a57007Ag_2017"] <- "data_002_Cir_gal_ITA.a57007A_2017"
  all_nests$id_burst[all_nests$id_burst=="data_002_Cir_gal_ITA.a57007Ag_2018"] <- "data_002_Cir_gal_ITA.a57007A_2018"
  all_nests$id_burst[all_nests$id_burst=="data_002_Cir_gal_ITA.a79938Ag_2013"] <- "data_002_Cir_gal_ITA.a79938A_2013"
}

## b. Correction winter tracks -----

# Filter for tracks with very few points (<= 2 points)
weak_tracks <- data_moll |>
  dplyr::filter(period == "winter") |>
  sf::st_drop_geometry() |>
  dplyr::group_by(f_bio_yr) |>
  dplyr::summarise(n = n()) |>
  dplyr::filter(n <= 2) |>
  dplyr::pull(f_bio_yr) 

# Filter winter data to exclude weak tracks
data_wint <- data_moll |>
  dplyr::filter(period == "winter") |>
  dplyr::rename(geometry = geom) |> 
  dplyr::filter(!f_bio_yr %in% weak_tracks) 
rm(weak_tracks)


## c. Correction aut_mig tracks ----

aut_mig <- data_moll |>
  dplyr::filter(period == "aut_mig") |>
  # Breeding
  dplyr::filter(f_bio_yr !=  "data_001_Cir_gal_ESP.a80423_bioyr_2011_2012" | yday >= 275 ) |>
  # No trends for Italian osprey and Kaliningrad white storks 
  dplyr::filter(population != "Pan_hal_ITA" & population != "Cic_cic_KAL")

# Filter for tracks that have 1 point
weak_tracks <- aut_mig |>
  sf::st_drop_geometry() |>
  dplyr::group_by(f_bio_yr) |>
  dplyr::summarise(n= n()) |>
  dplyr::filter(n <= 2) |>
  dplyr::pull(f_bio_yr)

# n = 40 tracks
aut_mig <- aut_mig |>
  dplyr::filter(f_bio_yr %notin% weak_tracks)
rm(weak_tracks)

# Save flt points
write_sf(obj = aut_mig,
         dsn = "./processed_data/aut_mig/shape_hex/20_AM_flt_pts.shp",
         delete_layer = T) 


# Complete track to calculate distance

# Initialize counters and data structures
k <- 0
list_nowint <- list()
data_mig_complete <- data.frame()
data_mig <- aut_mig

# Get the list of unique track IDs
data_mig <- data_mig[order(data_mig$f_bio_yr),]
list_tracks <- unique(data_mig$f_bio_yr)

# Loop through each unique track ID
for (track_id in list_tracks) {
  
  # Print the current progress
  cat("\n", track_id, round(match(track_id, list_tracks) * 100 / length(list_tracks), digits = 1), "%", "\n")
  
  # Filter and mutate track_mig data for the current track_id
  track_mig <- data_mig |>
    dplyr::filter(f_bio_yr == track_id) |>
    dplyr::mutate(id_burst = stringr::str_split(string = f_bio_yr, pattern = "_(?=bioyr)")[[1]][1]) |>
    dplyr::mutate(id_burst = paste(id_burst, year, sep = "_")) |>
    dplyr::rename(geom = geometry)
  
  # Filter track_wint data for winter period and the current track_id, and order by date
  track_wint <- data_moll |>
    dplyr::filter(period == "winter") |>
    dplyr::filter(f_bio_yr == track_id) |>
    arrange(dt)
  
  # Get the first point of wintering period
  point_wint <- track_wint[1,]
  
  # Extract country information from point_wint
  country_BD <- point_wint$country
  
  # Check if point_wint is empty
  if (nrow(point_wint) == 0) {
    list_nowint <- append(list_nowint, track_id)
  } else {
    
    # Add the first point of wintering as the end of migration
    track_mig_e <- bind_rows(track_mig, point_wint)
    
    # Get unique values for id_burst and population
    track_mig_id <- unique(track_mig$id_burst)
    track_mig_pop <- unique(track_mig$population)
    
    # Order track_mig_e by date
    track_mig_e <- track_mig_e[order(track_mig_e$dt),]
    
    # Get the first point of migration
    first_pts_mig <- track_mig_e[1,]
    yday_minmig <- first_pts_mig$yday
    dt_minmig <- first_pts_mig$dt
    
    # Filter country shape for country_BD
    country_shape <- AE_flyway |>
      dplyr::filter(country == country_BD)
    
    # Check if the first point of migration is within the country shape
    strats_f_b <- lengths(sf::st_intersects(first_pts_mig, country_shape))
    
    
    # Check if there is a nest for the current id_burst
    track_nest <- all_nests |>
      dplyr::filter(id_burst == track_mig_id) |>
      dplyr::select(id_burst) |>
      dplyr::mutate(dt= dt_minmig - 1,
                    yday = yday_minmig - 1, 
                    fix="nest", 
                    sensor="nest", 
                    period = "breeding",
                    f_bio_yr = track_id,
                    population = track_mig_pop) |>
      dplyr::rename(geom = geometry)
    
    # If no nest and migration doesn't start from the breeding country, start from the country centroid
    if (nrow(track_nest) == 0 & strats_f_b == 0) {
      
      country_centroid <- AE_flyway |>
        dplyr::filter(country == country_BD) |>
        st_centroid() |>
        dplyr::mutate(dt= dt_minmig - 1,
                      yday = yday_minmig - 1,
                      fix="centroid", 
                      sensor="centroid",
                      period = "breeding",
                      f_bio_yr = track_id) |>
        dplyr::rename(geom = geometry)
      
      track_mig_b <- bind_rows(country_centroid, track_mig_e) |>
        dplyr::select(fix, sensor, species, population, f_bio_yr, period, dt, year, yday, geom)
      
    } else if (nrow(track_nest) == 0 & strats_f_b == 1) {
      # If no nest and migration starts from the breeding country
      track_mig_b <- track_mig_e |>
        dplyr::select(fix, sensor, species, population, f_bio_yr, period, dt, year, yday, geom)
      
    } else if (nrow(track_nest) == 1) {
      # If nest is present, add nest
      track_mig_b <- bind_rows(track_nest, track_mig_e) |>
        dplyr::select(fix, sensor, species, population, f_bio_yr, period, dt, year, yday, geom)
      k <- k + 1
    }
    
    # Append track_mig_b to data_mig_complete
    data_mig_complete <- rbind(data_mig_complete, track_mig_b)
  }
}

# Save the final dataframe to a shp file

write_sf(obj = data_mig_complete,
         dsn = "./processed_data/aut_mig/distance/21_AM_pts_completed.shp",
         delete_layer = T) 

## d. Correction spr_mig tracks ----

spr_mig <- data_moll |>
  dplyr::filter(period == "spr_mig")

# Filter for tracks that have 1 point
weak_tracks <- spr_mig |>
  sf::st_drop_geometry() |>
  dplyr::group_by(f_bio_yr) |>
  dplyr::summarise(n= n()) |>
  dplyr::filter(n <= 2) |>
  dplyr::pull(f_bio_yr)

# n = 35 tracks
spr_mig <- spr_mig |>
  dplyr::filter(f_bio_yr %notin% weak_tracks)
rm(weak_tracks)

# Save flt points
write_sf(obj = spr_mig,
         dsn = "./processed_data/spr_mig/shape_hex/30_SM_flt_pts.shp",
         delete_layer = T) 


## a. Complete track to calculate distance ----


# Initialize counters and data structures
k <- 0
list_nowint <- list()
data_mig_complete <- data.frame()
data_mig <- spr_mig

# Get the list of unique track IDs
list_tracks <- unique(data_mig$f_bio_yr)

# Loop through each unique track ID
for (track_id in list_tracks) {
  
  # Print the current progress
  cat("\n", track_id, round(match(track_id, list_tracks) * 100 / length(list_tracks), digits = 1), "%", "\n")
  
  # Filter and mutate track_mig data for the current track_id
  track_mig <- data_mig |>
    dplyr::filter(f_bio_yr == track_id) |>
    dplyr::mutate(id_burst = stringr::str_split(string = f_bio_yr, pattern = "_(?=bioyr)")[[1]][1]) |>
    dplyr::mutate(id_burst = paste(id_burst, year, sep = "_")) |>
    dplyr::rename(geom = geometry)
  
  # Filter track_wint data for winter period and the current track_id, and order by date
  track_wint <- data_moll |>
    dplyr::filter(period == "winter") |>
    dplyr::filter(f_bio_yr == track_id) |>
    arrange(dt)
  
  # Get the last point of wintering period
  point_wint <- track_wint[nrow(track_wint), ]
  
  country_BD <- point_wint$country
  
  # Check if point_wint is empty
  if (nrow(point_wint) == 0) {
    list_nowint <- append(list_nowint, track_id)
  } else {
    
    # Add last point of wintering to the beginning of track_mig
    track_mig_e <- bind_rows(point_wint, track_mig)
    
    # Get unique values for id_burst and population
    track_mig_id <- unique(track_mig$id_burst)
    track_mig_pop <- unique(track_mig$population)
    
    # Order track_mig_e by date
    track_mig_e <- track_mig_e[order(track_mig_e$dt), ]
    
    # Get the last point of migration
    last_pts_mig <- track_mig_e[nrow(track_mig_e), ]
    yday_maxmig <- last_pts_mig$yday
    
    # Filter country shape for country_BD
    country_shape <- AE_flyway |>
      dplyr::filter(country == country_BD)
    
    # Check if the first point of migration is within the country shape
    strats_f_b <- lengths(sf::st_intersects(last_pts_mig, country_shape))
    
    # Filter track_nest data for the current id_burst
    
    track_nest <- all_nests |>
      dplyr::filter(id_burst == track_mig_id) |>
      dplyr::select(id_burst) |>
      dplyr::mutate(yday = (yday_maxmig+1), 
                    fix="nest", 
                    sensor="nest", 
                    period = "breeding", 
                    f_bio_yr = track_id, 
                    population = track_mig_pop) |>
      dplyr::rename(geom = geometry)
    
    # Check conditions and modify track_mig_b accordingly
    if (nrow(track_nest) == 0 & strats_f_b == 0) {
      # If no nest and migration doesn't end at the breeding country, ends at the country centroid
      country_pop <- unique(track_mig$country)
      country_centroid <- AE_flyway |>
        dplyr::filter(country == country_BD) |>
        st_centroid() |>
        dplyr::mutate(yday = (yday_maxmig+1), 
                      fix="centroid", 
                      sensor="centroid",
                      period = "breeding", 
                      f_bio_yr = track_id) |>
        dplyr::rename(geom = geometry)
      
      track_mig_b <- bind_rows(track_mig_e,country_centroid) |>
        dplyr::select(fix, sensor, species, population, f_bio_yr, period, dt, year, yday, geom)
      
    } else if (nrow(track_nest) == 0 & strats_f_b == 1) {
      # If no nest and migration ends at the breeding country
      track_mig_b <- track_mig_e |>
        dplyr::select(fix, sensor, species, population, f_bio_yr, period, dt, year, yday, geom)
      
    } else if (nrow(track_nest) == 1) {
      # If nest is present, add nest
      track_mig_b <- bind_rows(track_mig_e,track_nest) |>
        dplyr::select(fix, sensor, species, population, f_bio_yr, period, dt, year, yday, geom)
      k <- k + 1
    }
    
    # Append track_mig_b to data_mig_complete
    data_mig_complete <- rbind(data_mig_complete, track_mig_b)
  }
}

# 387 tracks  with nest
# 24 tracks without wint

# Save the final dataframe to a shp file

write_sf(obj = data_mig_complete,
         dsn = "./processed_data/spr_mig/distance/31_SM_pts_completed.shp",
         delete_layer = T) 

## e. Compilation ----

# Identify tracks that contain all 3 periods (full migration cycle)
full_cycle <- data_moll |>
  sf::st_drop_geometry() |>
  dplyr::group_by(f_bio_yr) |>
  dplyr::summarise(n_period = n_distinct(period)) |>
  dplyr::filter(n_period ==3) |>
  dplyr::pull(f_bio_yr)

# Read in additional migration data (autumn and spring migration)
data_mig_complete_AM <- st_read("./processed_data/20_aut_mig/distance/21_AM_pts_completed.shp")
data_mig_complete_SM <- st_read("./processed_data/30_spr_mig/distance/31_SM_pts_completed.shp") 

# Combine autumn, winter, and spring data and filter for full migration cycles
data_dist <- bind_rows(data_mig_complete_AM, data_wint, data_mig_complete_SM) |>
  dplyr::filter(f_bio_yr %in% full_cycle) |>
  dplyr::arrange(f_bio_yr, dt)

rm(full_cycle_t,data_moll)


# Define a function to create a migration line from the centroids
make_line <- function(one_track, proj) {
  df <- one_track |>
    st_transform(crs = proj) %>%
    dplyr::mutate(x = sf::st_coordinates(.)[, 1],
                  y = sf::st_coordinates(.)[, 2]) |>
    st_drop_geometry() |>
    dplyr::arrange(id)  # Arrange by id for correct line order
  
  # Convert to sf object and create LINESTRING geometry
  df_lines <- df |>
    st_as_sf(coords = c("x", "y"), agr = "constant") |>
    summarise(do_union = FALSE) |>
    st_cast("LINESTRING")
  
  st_crs(df_lines) <- proj  # Set the projection for the line
  return(df_lines)
}

# 2. Calculate distances ----

# a. All populations ---- 

# Output directory and projection for distance calculation
dir_out <- "./plots/tracks_dist"
equi_dist_eq <- "+proj=aeqd +lat_0=0 +lon_0=0 +x_0=0 +y_0=0 +ellps=WGS84 +datum=WGS84 +units=m +no_defs"

# Initialize data frame to store migration distances
df_dist <- data.frame()

# Loop through each migration track
for (t in unique(data_dist$f_bio_yr)[194:length(unique(data_dist$f_bio_yr))]) {
#for (t in unique(data_dist$f_bio_yr)) {
    
  
  #t <- "data_021_Per_api_FIN.aLars_bioyr_2014_2015"
  
  # Display progress in console
  cat(t, round(match(t, unique(data_dist$f_bio_yr)) * 100 / length(unique(data_dist$f_bio_yr)), digits = 1), "%\n")
  
  # Filter data for the current track and remove duplicate dates
  one_t <- data_dist |>
    dplyr::filter(f_bio_yr == t) |>
    dplyr::distinct(dt, .keep_all = TRUE)
  
  # Extract unique population, id, and year
  pop <- unique(one_t$population[!is.na(one_t$population)])
  
  id_na <- unique(one_t$id[!is.na(one_t$id)])
  ifelse(length(id_na)!=0,
         id <- id_na, 
         id <- 0) 
  years <- unique(one_t$year[!is.na(one_t$year)])
  
  # Initialize an empty data frame to store migration centroids
  mig_centroids <- data.frame()
  hex_mig <- c()
  n <- 1
  
  # Loop through each date and calculate centroids
  for (d in unique(one_t$yday)) {
    one_p <- one_t |>
      dplyr::filter(yday == d)
    
    # Check and transform CRS if necessary
    if (sf::st_crs(grids_6) != sf::st_crs(one_p)) {
      one_p <- sf::st_transform(one_p, crs = st_crs(grids_6))
    }
    
    # Find intersecting hexagons and calculate centroids
    hex <- grids_6 |> 
      dplyr::filter(sf::st_intersects(grids_6, one_p, sparse = FALSE)) |>
      sf::st_centroid()
    
    hex_id_p <- paste(hex$seqnum,one_p$period,sep="_")
    
    # Add centroid if it's a new hexagon
    if (!hex_id_p %in% hex_mig) {
      hex_mig <- c(hex_mig, hex_id_p)
      centroid <- hex |> dplyr::mutate(id = n)
      mig_centroids <- rbind(mig_centroids, centroid)  # Use bind_rows
      n <- n + 1
    }
  }
  
  # Handle the last point for breeding period
  one_p <- one_t[nrow(one_t), ]
  if (sf::st_crs(grids_6) != sf::st_crs(one_p)) {
    one_p <- sf::st_transform(one_p, crs = st_crs(grids_6))
  }
  
  # Find and add the final centroid
  hex <- grids_6 |> 
    dplyr::filter(sf::st_intersects(grids_6, one_p, sparse = FALSE)) |>
    sf::st_centroid()
  
  centroid <- hex |> dplyr::mutate(id = n)
  mig_centroids <- rbind(mig_centroids, centroid)
  
  # Create the migration line
  mig_line <- make_line(mig_centroids, proj = equi_dist_eq)
  
  # Calculate the total migration distance
  dist_track <- sf::st_length(mig_line) |>
    units::set_units(km) |> 
    round(0)
  
  # Create the plot for the track
  p <- ggplot() +
    #geom_sf(data = world_p, fill = "gray23", color = "gray23", lwd = 0.1) +
    geom_sf(data = world_p, fill = "grey20", color = "grey40", lwd = 0.1) +
    geom_sf(data = sahara_arabian_p, fill = alpha("yellow",.05), color = "transparent",lwd = 0.0)+
    
    coord_sf(xlim = c(-3000000,  5007770), ylim = c(-4500000, 5500000))+
    geom_sf(data = one_t |> dplyr::filter(period == "breeding"), col = "#a84598", alpha = 0.7, size = 1) +
    geom_sf(data = one_t |> dplyr::filter(period == "aut_mig"), col = "#e69d00", alpha = 0.7, size = 1) +
    geom_sf(data = one_t |> dplyr::filter(period == "winter"), col = "#0071b2", alpha = 0.7, size = 1) +
    geom_sf(data = one_t |> dplyr::filter(period == "spr_mig"), col = "#5cb450", alpha = 1, size = 1) +
    geom_sf(data = mig_centroids, col = "pink", alpha = 1, size = 1.5) +
    geom_sf(data = mig_line, col = "deeppink") +
    annotate(geom = "text", x = -1900000, y = -2500000, label = paste(dist_track, "km"),
             color = "deeppink", size = 5) +
    labs(title = paste(pop, "\n", id, "\n", years[1], "-", years[2])) +
    theme_bw() +
    theme(plot.title = element_text(hjust = 0.5),
          axis.title.y = element_blank(),
          axis.text.y = element_blank(),
          axis.ticks.y = element_blank(),
          axis.title.x = element_blank(),
          axis.text.x = element_blank(),
          axis.ticks.x = element_blank())

  # Save the plot
  fp <- file.path(dir_out, paste0(t, ".png"))
  ggsave(plot = p, filename = fp, device = "png",width=10, height=6)
  
  # Append migration distance to the data frame
  df <- data.frame(population = pop, id = id, f_bio_yr = t, dist_mig = dist_track)
  df_dist <- rbind(df_dist, df) 
}


# Save distance migration 
#write.csv(df_dist, "./processed_data/distance/1_track_distance.csv",row.names = F)
df_dist <- read.csv("./processed_data/distance/1_track_distance.csv")

bad_tracks <- read.table("./processed_data/distance/remove_t.txt") |>
  dplyr::pull(V1)

# Filter for incomplete tracks or no wintering Pan_hal_POL

df_dist_flt <- df_dist |>
  dplyr::filter(f_bio_yr %notin% bad_tracks)


df_dist_med <- df_dist_flt |>
  dplyr::group_by(population,id) |>
  dplyr::summarise(med_id =  median(dist_mig),
                   n_t = n_distinct(f_bio_yr) ) |>
  dplyr::ungroup() |>
  dplyr::group_by(population) |>
  dplyr::summarise(med_dist =  median(med_id),
                   n_t = sum(n_t)) 

# b. Cir_gal_ESP ----

data_mig_complete_AM <- st_read("./processed_data/aut_mig/distance/21_AM_pts_completed.shp")
data_mig_complete_SM <- st_read("./processed_data/spr_mig/distance/31_SM_pts_completed.shp") 

# Combine autumn, winter, and spring data and filter for full migration cycles
data_Cir_gal_ESP <- bind_rows(data_mig_complete_AM, data_wint, data_mig_complete_SM) |>
  dplyr::filter(population == "Cir_gal_ESP") |>
  dplyr::arrange(f_bio_yr, dt)


# Output directory and projection for distance calculation
equi_dist_eq <- "+proj=aeqd +lat_0=0 +lon_0=0 +x_0=0 +y_0=0 +ellps=WGS84 +datum=WGS84 +units=m +no_defs"
pop <- "Cir_gal_ESP"

# Initialize data frame to store migration distances
df_dist <- data.frame()

# Loop through each migration track
for (t in unique(data_Cir_gal_ESP$f_bio_yr)) {
  
  #t <- "data_001_Cir_gal_ESP.a80424_bioyr_2010_2011"
  
  # Display progress in console
  cat(t, round(match(t, unique(data_Cir_gal_ESP$f_bio_yr)) * 100 / length(unique(data_Cir_gal_ESP$f_bio_yr)), digits = 1), "%\n")
  
  # Filter data for the current track and remove duplicate dates
  one_t <- data_Cir_gal_ESP |>
    dplyr::filter(f_bio_yr == t) |>
    dplyr::distinct(dt, .keep_all = TRUE)
  
  
  
  # Extract unique population, id, and year
  
  id <- unique(one_t$id[!is.na(one_t$id)])
  years <- unique(one_t$year[!is.na(one_t$year)])
  periods_t <- unique(one_t$period)
  
  for (p in periods_t){
    
    #p <- "winter"
    
    if( p == "breeding"){next}
    one_period <- one_t |>
      dplyr::filter(period == p )
    
    if (p == "aut_mig" & one_t$period[1] == "breeding"){
      
      one_period <- bind_rows(one_t[1,],one_period)
    }
    
    if (p == "spr_mig" & one_t$period[nrow(one_t)] == "breeding"){
      
      one_period <- bind_rows(one_period,one_t[nrow(one_t),])
    }
    
    # Initialize an empty data frame to store migration centroids
    mig_centroids <- data.frame()
    hex_mig <- c()
    n <- 1
    
    # Loop through each date and calculate centroids
    for (d in unique(one_period$yday)) {
      one_p <- one_t |>
        dplyr::filter(yday == d)
      
      # Check and transform CRS if necessary
      if (st_crs(grids_6) != st_crs(one_p)) {
        one_p <- st_transform(one_p, crs = st_crs(grids_6))
      }
      
      # Find intersecting hexagons and calculate centroids
      hex <- grids_6 |> 
        dplyr::filter(st_intersects(., one_p, sparse = FALSE)) |>
        sf::st_centroid()
      
      hex_id <- hex$seqnum
      
      # Add centroid if it's a new hexagon
      if (!hex_id %in% hex_mig) {
        hex_mig <- c(hex_mig, hex_id)
        centroid <- hex |> dplyr::mutate(id = n)
        mig_centroids <- rbind(mig_centroids, centroid)  # Use bind_rows
        n <- n + 1
      }
    }
    
    # Handle the last point for breeding period
    one_p <- one_t[nrow(one_t), ]
    if (st_crs(grids_6) != st_crs(one_p)) {
      one_p <- st_transform(one_p, crs = st_crs(grids_6))
    }
    
    # Find and add the final centroid
    hex <- grids_6 |> 
      dplyr::filter(st_intersects(., one_p, sparse = FALSE)) |>
      sf::st_centroid()
    
    centroid <- hex |> dplyr::mutate(id = n)
    mig_centroids <- rbind(mig_centroids, centroid)
    
    # Create the migration line
    mig_line <- make_line(mig_centroids, proj = equi_dist_eq)
    
    # Calculate the total migration distance
    dist_track <- st_length(mig_line) |>
      set_units(km) |> 
      round(0)
    
    ggplot() +
      geom_sf(data = world_p, fill = "gray23", color = "gray23", lwd = 0.1) +
      geom_sf(data = AE_flyway_p, fill = "grey23", color = "white", lwd = 0.1) +
      geom_sf(data = one_period |> dplyr::filter(period == "breeding"), col = "blue", alpha = 0.7, size = 1) +
      geom_sf(data = one_period |> dplyr::filter(period == "aut_mig"), col = "darkorange", alpha = 0.7, size = 1) +
      geom_sf(data = one_period |> dplyr::filter(period == "winter"), col = "purple", alpha = 0.7, size = 1) +
      geom_sf(data = one_period |> dplyr::filter(period == "spr_mig"), col = "darkgreen", alpha = 1, size = 1) +
      geom_sf(data = mig_centroids, col = "pink", alpha = 1, size = 2) +
      geom_sf(data = mig_line, col = "deeppink") +
      annotate(geom = "text", x = -1900000, y = -2500000, label = paste(dist_track, "km"),
               color = "deeppink", size = 6) +
      labs(title = paste(pop, "\n", id, "\n", years[1], "-", years[2])) +
      theme_minimal() +
      theme(plot.title = element_text(hjust = 0.5),
            axis.title.y = element_blank(),
            axis.text.y = element_blank(),
            axis.ticks.y = element_blank(),
            axis.title.x = element_blank(),
            axis.text.x = element_blank(),
            axis.ticks.x = element_blank())
    
    
    # Append migration distance to the data frame
    df <- data.frame(population = pop, id = id, f_bio_yr = t, period = p, dist_mig = dist_track)
    df_dist <- rbind(df_dist, df) 
    
  }
  
  
}





dist_Cir_gal_ESP <- df_dist |>
  dplyr::group_by(population, id, period) |>
  dplyr::summarise(med_dist_id = median(dist_mig)) |> 
  dplyr::ungroup() |>
  dplyr::group_by(population, period) |>
  dplyr::summarise(med_dist_period = median(med_dist_id)) |> 
  dplyr::ungroup() |>
  dplyr::group_by(population) |>
  dplyr::summarise(med_dist = sum(med_dist_period)) 

dist_Cir_gal_ESP <- dist_Cir_gal_ESP |> dplyr::mutate(n_t = NA)

df_dist_med <- rbind(df_dist_med,dist_Cir_gal_ESP)

df_dist_med <- df_dist_med |> arrange(population)
  

#write.csv(df_dist_med, "./processed_data/distance/2_pop_flt_distance.csv",row.names = F)



# Save plot

{
  erlob_trend_short <- read.csv("./data/ERLoB_2021/erlob_track_short.csv") |>
    dplyr::filter(population != "Cic_cic_DEU" | short_trend != "Stable")
  
  erlob_trend_short$short_trend <- factor(erlob_trend_short$short_trend,
                                          levels=c("Increasing","Stable","Fluctuating","Decreasing","Unknown" ))
  
  erlob_trend_short <- erlob_trend_short |>
    tidyr::separate(col = short_period, into = c("min", "max"), sep = "\\-")
  
  df <- left_join(erlob_trend_short, df_dist_med) |>
    dplyr::mutate(med_dist = as.numeric(med_dist)) |>
    dplyr::rename(var = med_dist,
                  trend = short_trend)  |> 
    dplyr::filter(trend != "Fluctuating")
  
  main_title <- "Migration distance"
  y_axis <- "Median distance [km]"
  label_x <- 1.2
  label_y <- 45000
  
  
  path <- "./processed_data/distance/"
  
  fp <- file.path(path, paste0("med_dist_flt", ".png"))
  
  # Filter out rows where 'var' column has NA values
  df <- df |> dplyr::filter(!is.na(var))
  
  # Get the number of rows in the filtered data frame
  n <- nrow(df)
  
  # Define pairwise comparisons for statistical testing
  my_comparisons <- list(
    c("Increasing", "Stable"),
    c("Stable", "Decreasing"),
    c("Increasing", "Decreasing")
  )
  
  # Perform t-tests grouped by the 'trend' variable
  stat.test <- df |>
    dplyr::group_by(trend) |>
    rstatix::t_test(var ~ 1) |>
    rstatix::adjust_pvalue() |>
    rstatix::add_significance("p.adj") |>
    rstatix::add_xy_position(x = "trend")
  
  # Create the boxplot
  p <- ggplot(df, aes(x = trend, y = var)) +
    geom_hline(yintercept = 0, linetype = 3, color = "grey20") +  # Add a horizontal line at y = 0
    geom_violin(aes(fill = factor(trend), col = factor(trend)),alpha=0.8) + 

    geom_boxplot(width=0.1)+
    
    # Create the boxplot with color fill based on 'trend'
    labs(
      title = paste0(main_title, " (N= ", as.character(n), ")"),  # Main title with sample size
      x = "",  # No label for x-axis
      y = y_axis  # Label for y-axis
    ) +
    scale_fill_manual(values = c("#1a9641", "#a6d96a", "#ca0020", "#999999")) +  # Custom colors
    scale_color_manual(values=c("#12692D", "#74974a", "#8d0016","black"))+
    theme_bw() +  # Use the bw theme
    theme(
      axis.text.y = element_text(size = 10),
      axis.text.x = element_text(size = 11, color = "black", face = "bold"),
      legend.position = "none",
      plot.title = element_text(hjust = 0.5)
    ) +
    ggpubr::stat_compare_means(
      comparison = my_comparisons, 
      label = "p.format", 
      method = "t.test"
    ) +  # Add pairwise comparison results
    ggpubr::stat_compare_means(
      method = "anova", 
      label.x = label_x, 
      label.y = label_y
    ) +  # Add ANOVA results
    ggpubr::stat_pvalue_manual(stat.test, x = "trend", label = "p.adj.signif") +  # Add adjusted p-values
    EnvStats::stat_n_text()  # Add sample size text
  

  # Save the plot as a PNG file
  ggsave(plot = p, filename = fp, device = "png", width=7, height=6)
}



# End ----
rm(list = ls())
graphics.off()
