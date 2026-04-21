################ Title: 10_winter_extraction  ################ 

## Author: Etienne G. Henry
## Date: 15 November 2023

# Initialization ----

# Croping box
box <- c(xmin = -30, ymin = -36, xmax = 62, ymax = 74)

# Construct grid: cell area = 69,968 km2
grids_6 <- dggridR::dgconstruct(res=6)
grids_6 <-  dggridR::dgearthgrid(grids_6)
grids_6_crop <- sf::st_crop(grids_6,box)

grids_6_moll <- grids_6_crop |>
  sf::st_transform(crs = "ESRI:54009")

## Tracks points Mollweid projection
data_wint <-  sf::st_read(dsn="data/01_derived_data/10_winter/shape_hex/10_NB_flt_pts.shp") |>
  dplyr::select(fix, sensor,species, population = final_ds_id,id, f_bio_yr, period = bhvr1, dt, year, yday) |>
  sf::st_transform(crs = "ESRI:54009")

# Import extractions functions
source("R/00_extraction_functions.R")

# Lambert azimuthal equal-area projection PROJ WKT
# Center latitude: 11.99º N
# Center longitude: 16.17º E
# --> st_transform(crs = '+proj=laea +lon_0=16.17 +lat_0=11.99 +datum=WGS84 +units=m +no_defs')

# I. Create spatial units polygons ----

# Start the loop
su_moll <- grids_6_moll

pop_winter <- unique(data_wint$population)

winter_pop_space_units <- data.frame()

if(sf::st_crs(data_wint) != sf::st_crs(su_moll)){
  data_wint <- data_wint |>
    sf::st_transform(st_crs(su_moll))
  
}
       
start <- Sys.time()

for (l in pop_winter){
   
  cat(l, round(match(l,pop_winter)*100/length(pop_winter), digits=1),"%")
  
  one_pop <- data_wint |>
    dplyr::filter(population == l)
 
  d_sf <- isolate_pop_space_units(one_pop, su_moll)
  
  d_sf <- d_sf |>
    dplyr::mutate(population = l)
  
  winter_pop_space_units <- rbind(winter_pop_space_units,d_sf) 

}

print( Sys.time() - start )

# Save shape file
sf::write_sf(obj = winter_pop_space_units,
         dsn = "data/01_derived_data/10_winter/shape_hex/11_NB_pop_grid6_space_units.shp",
         delete_layer = T) 

winter_pop_space_units <- sf::read_sf("data/01_derived_data/10_winter/shape_hex/11_NB_pop_grid6_space_units.shp") |>
  dplyr::rename(
    population = popultn, 
    day_presence_w = dy_prs_) |>
  dplyr::filter(population != "Cic_cic_KAL" & population != "Pan_hal_ITA")

# Trend data
erlob_trend <- read.csv("data/01_derived_data/50_trends/demo_trends.csv")|>
  tidyr::separate(short_period, into = c("erlob_short_min", "erlob_short_max"), sep = "-") |>
  tidyr::separate(long_period, into = c("erlob_long_min", "erlob_long_max"), sep = "-") |>
  tidyr::separate(pecbms_period, into = c("pecbms_min", "pecbms_max"), sep = "-")

# II. Extract predictors ----

# 11. LCST ----

source("analysis/10_NB_extraction/11_NB_LCST.R")

# 12. Tree canopy ----

source("analysis/10_NB_extraction/12_NB_tree.R")

# 13. NDVI ---- 

source("analysis/10_NB_extraction/13_NB_NDVI.R")

# 14. HFP ----

source("analysis/10_NB_extraction/14_NB_HFP.R")

# 15. Rainfall ----

source("analysis/10_NB_extraction/15_NB_rainfall.R")

# 16. scPDSI ----

source("analysis/10_NB_extraction/16_NB_scPDSI.R")

# 17. Temperature ----

source("analysis/10_NB_extraction/17_NB_temperature.R")

# 18. Hunting ----

source("analysis/10_NB_extraction/18_NB_hunting.R")

# 19. Agricultural intensification ----

source("analysis/10_NB_extraction/19_NB_agintens.R")

# End ----
rm(list = ls())
graphics.off()
