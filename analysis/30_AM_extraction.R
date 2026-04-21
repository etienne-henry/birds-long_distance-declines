################ Title: 20_aut_mig_extraction  ################ 

## Author: Etienne G. Henry
## Date: 15 April 2024

# Initialization ----


## Raw data ----


# Croping box
box <- c(xmin = -30, ymin = -36, xmax = 62, ymax = 74)
# 
# Construct grid 
grids_4 <- dgconstruct(res=4)
grids_4 <-  dgearthgrid(grids_4)
grids_4_moll <- st_crop(grids_4,box) |> 
  st_transform(crs = "ESRI:54009")

rm(box,grids_4)

## Tracks points Mollweid projection
data_moll <-  sf::st_read(dsn="data/00_raw_data/tracking_data/ds_final_25MAY2022a.gpkg") |>
  dplyr::select(fix, sensor,species = sps, population = final_ds_id,id, f_bio_yr, period = bhvr1, dt, year, yday)  |> 
  st_transform(crs = "ESRI:54009")

# Import extractions functions
source("./code/00_extraction_functions.R")


# I. Create spatial units polygons ----

data_mig <- data_moll |>
  dplyr::filter(period == "aut_mig") |>
  # Breeding
  dplyr::filter(f_bio_yr !=  "data_001_Cir_gal_ESP.a80423_bioyr_2011_2012" | yday >= 275 ) |>
  # No trends for Italian osprey and Kaliningrad white storks 
  dplyr::filter(population != "Pan_hal_ITA" & population != "Cic_cic_KAL") #|>
  #dplyr::filter(population != "Mer_api_BGR" | month != "07") |> 
  #dplyr::filter(population != "Mer_api_BGR" | month != "08")

rm(data_moll)  

# Filter for tracks that have 1 point
weak_tracks <- data_mig |>
  sf::st_drop_geometry() |>
  dplyr::group_by(f_bio_yr) |>
  dplyr::summarise(n= n()) |>
  dplyr::filter(n <= 2)
weak_tracks <- weak_tracks$f_bio_yr

# n = 40 tracks
data_mig <- data_mig |>
  dplyr::filter(f_bio_yr %notin% weak_tracks)
rm(weak_tracks,data_moll)

# Save flt points
write_sf(obj = data_mig,
         dsn = "./processed_data/20_aut_mig/shape_hex/20_aut_mig_flt_pts.shp",
         delete_layer = T) 


# Start the loop 

pop <- unique(data_mig$population)
aut_mig_pop_grid4 <- data.frame()

for (p in  pop) {
  
  cat(p, round(match(p,pop)*100/length(pop), digits=1),"%","\n")
  
  one_pop <- data_mig |> 
    dplyr::filter(population == p)
  
  mig_su <- isolate_pop_space_units(one_pop, grids_4_moll) |> 
    dplyr::mutate(population = p)
  
  aut_mig_pop_grid4 <- rbind(aut_mig_pop_grid4,mig_su) 
  
}
rm(pop,p,mig_su,one_pop)

# Save shape file

write_sf(obj = aut_mig_pop_grid4,
         dsn = "./processed_data/20_aut_mig/shape_hex/21_AM_pop_grid4_space_units.shp",
         delete_layer = T) 
rm(aut_mig_pop_grid4)

## Import data ----

erlob_trend_short <- read.csv("./data/ERLoB_2021/erlob_track_short.csv")
# Delete Cic_cic_DEU trend stable, keep increasing 
erlob_trend_short <- erlob_trend_short[-25,]

erlob_trend_short$short_trend <- factor(erlob_trend_short$short_trend,
                                        levels=c("Increasing","Stable","Fluctuating","Decreasing","Unknown" ))

erlob_trend_short <- erlob_trend_short |>
  tidyr::separate(col = short_period, into = c("min", "max"), sep = "\\-")

mig_pop_space_units <- st_read("./processed_data/20_aut_mig/shape_hex/21_AM_pop_grid4_space_units.shp") |> 
  dplyr::rename(day_presence_w = dy_prs_,
                population = popultn) |>
  # No trends for Italian osprey and Kaliningrad white storks 
  dplyr::filter(population != "Pan_hal_ITA" & population != "Cic_cic_KAL")

# Import extraction functions
source("./code/00_extraction_functions.R")

# 21. Nighttime light ----

source("analysis/20_AM_extraction/21_AM_NTL.R")

# 22. NDVI ----

source("analysis/20_AM_extraction/22_AM_NDVI.R")

# 23. NDVI ----

source("analysis/20_AM_extraction/23_AM_rainfall.R")

# 24. NDVI ----

source("analysis/20_AM_extraction/24_AM_scPDSI.R")

# 25. HFP ----

source("analysis/20_AM_extraction/25_AM_HFP.R")

# 26. Hunting ----

source("analysis/20_AM_extraction/26_AM_hunting.R")

# 37. Powerlines ----

source("analysis/30_AM_extraction/27_AM_powerlines.R")

# End ----
rm(list = ls())
graphics.off()




