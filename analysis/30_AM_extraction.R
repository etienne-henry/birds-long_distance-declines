################ Title: 20_aut_mig_extraction  ################ 

## Author: Etienne G. Henry
## Date: 15 April 2024

# Initialization ----

## Import libraries ----
{
  library(tidyverse)
  library(sf)
  library(lubridate)
  library(grid)
  library(stringr)
  library(sfheaders)
  library(RColorBrewer)
  library(rnaturalearth)
  library(dggridR)
  library(raster)
  library(tidyterra)
  library(terra)
  library(exactextractr)
  library(ggpubr)
  require(gridExtra)
  `%notin%` <- Negate(`%in%`)
  
}

## Raw data ----


{
  ### THIS LAYER WAS CHANGED TO NOW FOLLOW DINERSTEIN ET AL. 2017 ###
  sahara_arabian <- sf::st_read(dsn="./data/GIS_layers/sahara_arabian_desert_simple.shp") %>%
    st_transform(crs = "ESRI:54009")
  
  AE_flyway <- sf::st_read(dsn="./data/GIS_layers/st_area_50m.shp") |>
    st_transform(crs = "ESRI:54009")
  
  #AE_flyway_WGS84 <- sf::st_read(dsn="./data/GIS_layers/st_area_50m.shp") %>%
  #  st_transform(crs = "epsg:4326")


  # Croping box
  box <- c(xmin = -30, ymin = -36, xmax = 62, ymax = 74)
  # 
  # Construct grid 
  grids_4 <- dgconstruct(res=4)
  grids_4 <-  dgearthgrid(grids_4)
  grids_4_moll <- st_crop(grids_4,box) %>% 
    st_transform(crs = "ESRI:54009")
  
  rm(box,grids_4)
  
  ## Tracks points Mollweid projection
  data_moll <-  sf::st_read(dsn="data/00_raw_data/tracking_data/ds_final_25MAY2022a.gpkg") |>
    dplyr::select(fix, sensor,species = sps, population = final_ds_id,id, f_bio_yr, period = bhvr1, dt, year, yday)  %>% 
    st_transform(crs = "ESRI:54009")
  
  # Import extractions functions
  source("./code/00_extraction_functions.R")
  
}

# I. Create spatial units polygons ----

data_mig <- data_moll %>%
  dplyr::filter(period == "aut_mig") %>%
  # Breeding
  dplyr::filter(f_bio_yr !=  "data_001_Cir_gal_ESP.a80423_bioyr_2011_2012" | yday >= 275 ) %>%
  # No trends for Italian osprey and Kaliningrad white storks 
  dplyr::filter(population != "Pan_hal_ITA" & population != "Cic_cic_KAL") #%>%
  #dplyr::filter(population != "Mer_api_BGR" | month != "07") %>% 
  #dplyr::filter(population != "Mer_api_BGR" | month != "08")

rm(data_moll)  

# Filter for tracks that have 1 point
weak_tracks <- data_mig %>%
  sf::st_drop_geometry() %>%
  dplyr::group_by(f_bio_yr) %>%
  dplyr::summarise(n= n()) %>%
  dplyr::filter(n <= 2)
weak_tracks <- weak_tracks$f_bio_yr

# n = 40 tracks
data_mig <- data_mig %>%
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
  
  one_pop <- data_mig %>% 
    dplyr::filter(population == p)
  
  mig_su <- isolate_pop_space_units(one_pop, grids_4_moll) %>% 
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

{
  erlob_trend_short <- read.csv("./data/ERLoB_2021/erlob_track_short.csv")
  # Delete Cic_cic_DEU trend stable, keep increasing 
  erlob_trend_short <- erlob_trend_short[-25,]
  
  erlob_trend_short$short_trend <- factor(erlob_trend_short$short_trend,
                                          levels=c("Increasing","Stable","Fluctuating","Decreasing","Unknown" ))
  
  erlob_trend_short <- erlob_trend_short %>%
    tidyr::separate(col = short_period, into = c("min", "max"), sep = "\\-")
  
  mig_pop_space_units <- st_read("./processed_data/20_aut_mig/shape_hex/21_AM_pop_grid4_space_units.shp") %>% 
    dplyr::rename(day_presence_w = dy_prs_,
                  population = popultn) %>%
    # No trends for Italian osprey and Kaliningrad white storks 
    dplyr::filter(population != "Pan_hal_ITA" & population != "Cic_cic_KAL")
  
  #' Import extraction functions
  source("./code/00_extraction_functions.R")
}


# II. Nighttime light ----

#' Path raster Nighttime light
#' Source:
raster_ntl <- function(year_extract){
  ifelse(year_extract %in% c(2014,2015,2016,2017,2018,2019),
         raster <- terra::rast(paste0("./data/nighttime_light/Harmonized_DN_NTL_",
                                      as.character(year_extract),
                                      "_simVIIRS.tif")),
         raster <- terra::rast(paste0("./data/nighttime_light/Harmonized_DN_NTL_",
                                      as.character(year_extract),
                                      "_calDMSP.tif")))
  return(raster)
} 

## Trends in NTL ----

### a. Extract mean NTL per year within each spatial unit ----

pop_aut_mig <- unique(mig_pop_space_units$population)

spatial_units_pp <- extract_wmean_peryear(list_pop = pop_aut_mig, 
                                          pop_space_units = mig_pop_space_units,
                                          erlob_trend = erlob_trend_short,
                                          min = 1992,
                                          RASTER = raster_ntl, 
                                          year_extract = "n_1")

# Save data
write.csv(spatial_units_pp, "./processed_data/20_aut_mig/nightlight/22_AM_NTL_1992max_grid4_year.csv",row.names = F)
spatial_units_pp <- read.csv("./processed_data/20_aut_mig/nightlight/22_AM_NTL_1992max_grid4_year.csv")
### b. Extract NTL trends: lm(ntl~year) ----

list_pop <- unique(spatial_units_pp$population)

pop_ntl <- data.frame()

for (l in list_pop){
  
  cat("\n",l, round(match(l,list_pop)*100/length(list_pop), digits=1),"%","\n")
  
  one_pop <- spatial_units_pp %>%
    dplyr::filter(population == l) 
  
  model <- lm(formula = mean_w_var ~ year, data = one_pop )
  
  coef <- as.numeric(coef(summary(model))[,'Estimate'][2])
  
  pvalue <- as.numeric(coef(summary(model))[,'Pr(>|t|)'][1])
  
  df <- data.frame(population = l, 
                   coef_lm = coef, 
                   pvalue = pvalue)
  pop_ntl <- bind_rows(pop_ntl, df)
  
}

# Save data
#write.csv(pop_ntl, "./processed_data/20_aut_mig/nightlight/23_AM_NTL_1992max_grid4_trends_lm.csv",row.names = F)

# Plot

ntl <- read.csv("./processed_data/20_aut_mig/nightlight/23_AM_NTL_minmax_grid4_trends_lm.csv")

df <- left_join(erlob_trend_short, ntl) %>%
  dplyr::rename(var = coef_lm,
                trend = short_trend) %>%
  dplyr::filter(population != "Emb_hor_BLR" & #2 pts
                  population != "Cor_gar_AUT" & #1 pts
                  population != "Cap_eur_FRA" & #5 pts
                  population != "Str_tur_FRA")# No starting pts

main_title <- "Annual Nightlight trends during fall migration"
y_axis <- "Coefficients from LR 1992-max"

path <- "./plots/aut_mig/nightlight/"

fp <- file.path(path, paste0("Trends_wmean_1992max_NTL", ".png"))

p <- plot_boxplot(df, main_title, y_axis, test_y = -0.05,fp)
p


### c. Mean NTL ---- 

pop_aut_mig <- unique(spatial_units_pp$population)

spatial_units_pp <- select_minmax(list_pop = pop_aut_mig,
                                  erlob_trend = erlob_trend_short,
                                  spatial_units_year_var = spatial_units_pp)

abs_NTL <- spatial_units_pp %>%
  dplyr::group_by(population) %>%
  dplyr::summarise(mean_NTL = mean(mean_w_var))
  
#write.csv(abs_NTL, "./processed_data/20_aut_mig/nightlight/24_AM_NTL_min_grid4.csv",row.names = F)

df <- left_join(erlob_trend_short, abs_NTL) %>%
  dplyr::rename(var = mean_NTL,
                trend = short_trend) %>%
  dplyr::filter(population != "Emb_hor_BLR" & #2 pts
                  population != "Cor_gar_AUT" & #1 pts
                  population != "Cap_eur_FRA" & #5 pts
                  population != "Str_tur_FRA")# No starting pts

main_title <- "Mean annual Nightlight during fall migration"
y_axis <- "Mean across trend period"
path <- "./plots/20_aut_mig/nightlight/"
fp <- file.path(path, paste0("Mean_wmean_NTL", ".png"))

p <- plot_boxplot(df, main_title, y_axis, test_y = 6,fp)
p

# II. NDVI ----

## a. Process data ---- 


levels_m = c(1,2,3,4,5,6,7,8,9,10,11,12)
labels_m = c("01","02","03","04","05","06","07","08","09","10","11","12")

data <- data_mig %>%
  dplyr::arrange(population) %>%
  mutate(month = factor(lubridate::month(ymd(dt)),
                        levels = levels_m, 
                        labels = labels_m)) 


## b. Start the extraction loop ---- 
# List of unique population values
list_pop <- unique(data$population)

# Mollweide grid for spatial transformation
su_moll <- grids_4_moll

# Data frame to store population, year, month, and other values
pop_year_month <- data.frame()

# Start timing the loop process
start <- Sys.time()

# Loop over each population in the dataset
for (l in list_pop) { 
  # Print progress for each population
  cat("\n", l, round(match(l, list_pop) * 100 / length(list_pop), digits = 1), "%", "\n")
  
  # Filter data for the current population
  one_pop <- data %>% 
    dplyr::filter(population == l)
  
  # Filter erlob trend data for the current population
  erlob_pop <- erlob_trend_short %>% 
    dplyr::filter(population == l)
  
  # Generate sequence of years based on trend period
  trend_period <- seq(from = as.numeric(erlob_pop$min), to = as.numeric(erlob_pop$max))
  
  # Loop over each year in the trend period
  for (y in trend_period) {
    
    cat(y,"\n")
    
    # Extract unique months for the current population
    unique_months <- unique(one_pop$month)
    
    # Loop over each month
    for (m in unique_months) {
      
      cat(m,"\n")
      
      # Filter the population data for the current month
      one_pop_month <- one_pop %>% 
        dplyr::filter(month == m)
      
      # Determine the year to extract NDVI data based on month
      year_extract <- y - 1
      
      # Isolate spatial units and calculate weighted day of presence for the population and month
      spaceunits <- isolate_pop_space_units(one_pop_month, su_moll)
      
      # Import the raster corresponding to the specific year and month
      raster_path <- paste0("./data/NDVI/NDVI_month/", as.character(year_extract), "_", m, "_NDVI.tif")
      
      # Try to load the raster and calculate the mean NDVI, catch any errors
      raster_data <- tryCatch({
        raster <- terra::rast(raster_path)
        
        # Transform spatial units to match the raster's CRS
        spaceunits <- sf::st_transform(spaceunits, crs = terra::crs(raster))
        
        # Extract mean NDVI values within each spatial unit
        spaceunits[c("mean_su")] <- exactextractr::exact_extract(
          x = raster, 
          y = spaceunits, 
          fun = "mean",
          progress = FALSE
        )
        
        # Calculate weighted mean of mean NDVI values based on day presence weights
        weighted_mean_ndvi <- weighted.mean(spaceunits$mean_su, spaceunits$day_presence_w, na.rm = TRUE)
        
        # Create data frame with results for current population, year, and month
        data.frame(
          w_mean = weighted_mean_ndvi,
          population = l,
          year = y,
          month = m,
          day_month = nrow(one_pop_month)
        )
        
      }, error = function(e) {
        # If error, return NA for this month and year
        data.frame(w_mean = NA, population = l, year = y, month = m, day_month = NA)
      })
      
      # Append the monthly data frame to pop_year_month
      pop_year_month <- dplyr::bind_rows(pop_year_month, raster_data)
    }
  }
}


# Calculate and print the total elapsed time
print(Sys.time() - start)

# Save data
write.csv(x = pop_year_month, file= "./processed_data/20_aut_mig/NDVI/21_AM_NDVI__minmax_month.csv", row.names = F)

pop_year_month <- read.csv("./processed_data/20_aut_mig/NDVI/21_AM_NDVI__minmax_month.csv")

pop_year_NDVI <- pop_year_month %>%
  dplyr::group_by(population, year) %>%
  dplyr::summarise(mean_w_NDVI = stats::weighted.mean(x= w_mean,w=day_month,na.rm = TRUE)) %>%
  dplyr::ungroup() %>%
  dplyr::mutate(year = as.numeric(year))

## b. Extract NDVI trends: lm(NDVI~year) ----

list_pop <- unique(pop_year_NDVI$population)

pop_NDVI <- data.frame()

for (l in list_pop){
  
  cat("\n",l, round(match(l,list_pop)*100/length(list_pop), digits=1),"%","\n")
  
  #l <- "Mil_mig_SVK"
  one_pop <- pop_year_NDVI %>%
    dplyr::filter(population == l) 
  
  model <- lm(formula = mean_w_NDVI ~ year, data = one_pop )
  
  coef <- as.numeric(coef(summary(model))[,'Estimate'][2])
  
  pvalue <- as.numeric(coef(summary(model))[,'Pr(>|t|)'][2])
  
  df <- data.frame(population = l, 
                   coef_lm = coef, 
                   pvalue = pvalue)
  pop_NDVI <- bind_rows(pop_NDVI, df)
  
}


# Save data
write.csv(x = pop_NDVI, file= "./processed_data/20_aut_mig/NDVI/22_AM_NDVI_minmax_grid4_trends_lm.csv", row.names = F)



# III. Rainfall ----

## a. Monthly rainfall ----

{
  levels_m = c(1,2,3,4,5,6,7,8,9,10,11,12)
  labels_m = c("01","02","03","04","05","06","07","08","09","10","11","12")
  
  data_AM <- data_moll %>%
    dplyr::filter(!population %in% c("Pan_hal_ITA", "Cic_cic_KAL")) %>%
    dplyr::filter(period == "aut_mig") %>%
    dplyr::arrange(population) %>%
    mutate(month = factor(lubridate::month(ymd(dt)),
                          levels = levels_m, 
                          labels = labels_m)) 
  
  
  data_AM_flt <- data_AM %>%
    dplyr::filter(f_bio_yr !=  "data_001_Cir_gal_ESP.a80423_bioyr_2011_2012" | yday >= 275 ) %>%
    dplyr::filter(population != "Mer_api_BGR" | month != "07") %>% 
    dplyr::filter(population != "Mer_api_BGR" | month != "08")
  
}

### a. Start the loop ----

su_moll <- mig_pop_space_units %>%
  dplyr::select(seqnum)

pop_year_month <- data.frame()

list_pop <- unique(data_AM_flt$population)

start <- Sys.time()

for (l in list_pop){ 

  cat("\n",l, round(match(l,list_pop)*100/length(list_pop), digits=1),"%","\n")
  
  one_pop <- data_AM_flt %>%
    dplyr::filter(population == l)
  
  erlob_pop <- erlob_trend_short %>%
    dplyr::filter(population == l)
  
  trend_period <- as.numeric(seq(erlob_pop$min, erlob_pop$max))
  
  list_m <- as.character(unique(one_pop$month))
  
  for (y in trend_period){
    
    #y <- 2007
    
    for (m in list_m){
      
      #m <- "08"
      
      one_pop_month <- one_pop %>%
        dplyr::filter(month == m)

      # Extract value for fall migration year n-1 
      year_extract <- y - 1
      
      cat("\n",year_extract,"\n",m,"\n")
      
      if(st_crs(one_pop_month) != st_crs(su_moll)){
        one_pop_month <- one_pop_month %>%
          sf::st_transform(crs(su_moll))
      }
      
      
      # Get the spatial unit and weighted day of presence 
      spaceunits <- isolate_pop_space_units(one_pop_month, su_moll)
      
      
      #' Import raster rainfall
      #' Source: 
      raster <- extract_6month(month = m, year = year_extract)
      
      spaceunits <- spaceunits %>%
        sf::st_transform(crs(raster))
      
      spaceunits[c("mean_su")] <- exactextractr::exact_extract(x = raster, 
                                                               y = spaceunits, 
                                                               fun = "mean",
                                                               progress = FALSE)
      
      df <- data.frame(w_mean = weighted.mean(spaceunits$mean_su,
                                              spaceunits$day_presence_w,
                                              na.rm = TRUE)) %>%
        dplyr::mutate(population = l,
                      year = y,
                      month = m,
                      day_hmonth = nrow(one_pop_month))
      
      pop_year_month <- rbind(pop_year_month,df)
    }
  }
}
print( Sys.time() - start )


# Save data

#write.csv(x = pop_year_month, file= "./processed_data/20_aut_mig/climate/rainfall/21_AM_6monthsrainfall_minmax_pop_month.csv", row.names = F)

pop_year_pre <- pop_year_month %>%
  dplyr::group_by(population, year) %>%
  dplyr::summarise(mean_w_pre = stats::weighted.mean(x= w_mean,
                                                     w=day_hmonth,
                                                     na.rm = TRUE)) %>%
  dplyr::ungroup() %>%
  dplyr::mutate(year = as.numeric(year))

write.csv(x = pop_year_pre, file= "./processed_data/20_aut_mig/climate/rainfall/22_AM_6monthsrainfall_minmax_pop_year.csv", row.names = F)
pop_year_pre <- read.csv("./processed_data/20_aut_mig/climate/rainfall/22_AM_6monthsrainfall_minmax_pop_year.csv")

### b. Extract precipitation rate trends: lm(pre_med~year) ----

list_pop <- unique(pop_year_pre$population)

pop_pre <- data.frame()

for (l in list_pop){
  
  cat("\n",l, round(match(l,list_pop)*100/length(list_pop), digits=1),"%","\n")

  one_pop <- pop_year_pre %>%
    dplyr::filter(population == l) 
  
  model <- lm(formula = mean_w_pre ~ year, data = one_pop )
  
  coef <- as.numeric(coef(summary(model))[,'Estimate'][2])
  
  pvalue <- as.numeric(coef(summary(model))[,'Pr(>|t|)'][1])
  
  df <- data.frame(population = l, 
                   coef_lm = coef, 
                   pvalue = pvalue)
  pop_pre <- bind_rows(pop_pre, df)
  
}

write.csv(x = pop_pre, file= "./processed_data/20_aut_mig/climate/rainfall/23_AM_6monthsrainfall_minmax_grid4_trends_lm.csv", row.names = F)

# Save plot

df <- left_join(erlob_trend_short, pop_pre) %>%
  dplyr::rename(var = coef_lm,
                trend = short_trend) %>%
  dplyr::filter(population != "Emb_hor_BLR" & #2 pts
                  population != "Cor_gar_AUT" & #1 pts
                  population != "Cap_eur_FRA" & #5 pts
                  population != "Str_tur_FRA")# No starting pts

main_title <- "Mean rainfall trends 6months before fall migration"
y_axis <- "Coefficients from LR min-max"

fp <- file.path("./plots/20_aut_mig/climate/rainfall/", paste0("AM_trends_6monthsrainfall_minmax_lm", ".png"))

p <- plot_boxplot(df, main_title, y_axis, test_y = -2.5,fp)
p

## a. Annual rainfall ----


{
  data_aut <- data_mig %>%
    dplyr::mutate(month = lubridate::month(ymd(dt))) 
  
  data_aut$month[data_aut$month == 1] <- "01"
  data_aut$month[data_aut$month == 2] <- "02"
  data_aut$month[data_aut$month == 3] <- "03"
  data_aut$month[data_aut$month == 4] <- "04"
  data_aut$month[data_aut$month == 5] <- "05"
  data_aut$month[data_aut$month == 6] <- "06"
  data_aut$month[data_aut$month == 7] <- "07"
  data_aut$month[data_aut$month == 8] <- "08"
  data_aut$month[data_aut$month == 9] <- "09"
  
}

### a. Start the loop ----

su_moll <- grids_4_moll

if(st_crs(data_aut) != st_crs(su_moll)){
  data_aut <- data_aut %>%
    sf::st_transform(crs(su_moll))
}

pop_year <- data.frame()

list_pop <- unique(data_aut$population)

start <- Sys.time()

for (l in list_pop){ 
  
  cat("\n",l, round(match(l,list_pop)*100/length(list_pop), digits=1),"%","\n")
  
  one_pop <- data_aut %>%
    dplyr::filter(population == l)
  
  erlob_pop <- erlob_trend_short %>%
    dplyr::filter(population == l)
  
  trend_period <- as.numeric(seq(erlob_pop$min, erlob_pop$max))
  
  list_m <- as.character(unique(one_pop$month))
  
  for (y in trend_period){
    
    
    # Extract value for fall migration year n-1 
    year_extract <- y - 1
    
    cat("\n",year_extract,"\n")
    
    
    # Get the spatial unit and weighted day of presence 
    spaceunits <- isolate_pop_space_units(one_pop, su_moll)
    
    
    #' Import raster rainfall
    #' Source: 
    raster <- terra::rast(paste0("./data/climate/rainfall/cru_ts4_07_",
                                 as.character(year_extract),
                                 "_pre.tif"))
    
    
    spaceunits <- spaceunits %>%
      sf::st_transform(crs(raster))
    
    spaceunits[c("mean_su")] <- exactextractr::exact_extract(x = raster, 
                                                             y = spaceunits, 
                                                             fun = "mean",
                                                             progress = FALSE)
    
    df <- data.frame(w_mean = weighted.mean(spaceunits$mean_su,
                                            spaceunits$day_presence_w,
                                            na.rm = TRUE)) %>%
      dplyr::mutate(population = l,
                    year = y)
    
    pop_year <- rbind(pop_year,df)
  }
}
print( Sys.time() - start )
# 12,7 h

# Save data
write.csv(x = pop_year, file= "./processed_data/20_aut_mig/climate/rainfall/21_AM_rainfall_minmax_annualrainfall_.csv", row.names = F)

pop_year <- read.csv("./processed_data/20_aut_mig/climate/rainfall/climate/21_AM_rainfall_minmax_annualrainfall_.csv")

## c. Extract precipitation rate trends: lm(pre_med~year) ----

list_pop <- unique(pop_year$population)

pop_pre <- data.frame()

for (l in list_pop){
  
  cat("\n",l, round(match(l,list_pop)*100/length(list_pop), digits=1),"%","\n")
  
  one_pop <- pop_year %>%
    dplyr::filter(population == l) 
  
  model <- lm(formula = w_mean ~ year, data = one_pop )
  
  coef <- as.numeric(coef(summary(model))[,'Estimate'][2])
  
  pvalue <- as.numeric(coef(summary(model))[,'Pr(>|t|)'][1])
  
  df <- data.frame(population = l, 
                   coef_lm = coef, 
                   pvalue = pvalue)
  pop_pre <- bind_rows(pop_pre, df)
  
}

write.csv(x = pop_pre, file= "./processed_data/20_aut_mig/climate/rainfall/23_AM_rainfall_minmax_annualrainfall_grid4_trends_lm.csv", row.names = F)

# Save plot

df <- left_join(erlob_trend_short, pop_pre) %>%
  dplyr::rename(var = coef_lm,
                trend = short_trend) %>%
  dplyr::filter(population != "Emb_hor_BLR" & #2 pts
                  population != "Cor_gar_AUT" & #1 pts
                  population != "Cap_eur_FRA" & #5 pts
                  population != "Str_tur_FRA")# No starting pts

main_title <- "Mean annual rainfall trends during fall migration"
y_axis <- "Coefficients from LR min-max"

fp <- file.path("./plots/20_aut_mig/climate/rainfall/", paste0("AM_trends_annualrainfall_minmax_lm", ".png"))

p <- plot_boxplot(df, main_title, y_axis, test_y = -2.5,fp)
p


# VI. scPDSI ----

## a. Data processing ----
{
  data <- data_mig
  
  data <- data %>%
    mutate(month = lubridate::month(ymd(dt))) 
  
  data$month[data$month == 1] <- "01"
  data$month[data$month == 2] <- "02"
  data$month[data$month == 3] <- "03"
  data$month[data$month == 4] <- "04"
  data$month[data$month == 5] <- "05"
  data$month[data$month == 6] <- "06"
  data$month[data$month == 7] <- "07"
  data$month[data$month == 8] <- "08"
  data$month[data$month == 9] <- "09"
  data$month[data$month == 10] <- "10"
  data$month[data$month == 11] <- "11"
  data$month[data$month == 12] <- "12"
  
  rm(data_mig)
  
}

## b. Start the extraction loop  ----

list_pop <- unique(data$population)

su_moll <- grids_4_moll

pop_year_month <- data.frame()

for (l in list_pop){ 
  
  #l = "Cir_gal_ESP"
  cat("\n",l, round(match(l,list_pop)*100/length(list_pop), digits=1),"%","\n")
  
  one_pop <- data %>%
    dplyr::filter(population == l)
  
  erlob_pop <- erlob_trend_short %>%
    dplyr::filter(population == l)
  
  trend_period <- as.numeric(seq(erlob_pop$min, erlob_pop$max))
  
  for (y in trend_period){
    
    #y = 2016
    
    list_r <- as.character(unique(one_pop$month))
    
    for (m in list_r){
      
      #m = "10"
      
      one_pop_month <- one_pop %>%
        dplyr::filter(month == m)
      
      m <- unique(one_pop_month$month)
      
      # Extract value for year n-1 
      year_extract <- y - 1
      
      cat("\n",year_extract,"\n",m,"\n")
      
      # Get the spatial unit and weighted day of presence 
      spaceunits <- isolate_pop_space_units(one_pop_month, su_moll)
      
      #Import raster
      raster <- terra::rast(paste0("./data/climate/drought/scPDSI_cru_ts4_",
                                   paste0(year_extract,sep="-",m),
                                   ".tif"))
      
      spaceunits <- spaceunits %>%
        sf::st_transform(crs(raster))
      
      spaceunits[c("mean_scPDSI","Q10_scPDSI")] <- exactextractr::exact_extract(x = raster,
                                                                                y = spaceunits, 
                                                                                fun = c('mean', 'quantile'),
                                                                                quantiles = c(0.10),
                                                                                progress = FALSE)
      
      df <- data.frame(population = l) %>%
        dplyr::mutate(year = y,
                      month = m,
                      mean_w_scPDSI = weighted.mean(spaceunits$mean_scPDSI,spaceunits$day_presence_w,na.rm = TRUE),
                      Q10_w_scPDSI = weighted.mean(spaceunits$Q10_scPDSI,spaceunits$day_presence_w,na.rm = TRUE),
                      day_month = nrow(one_pop_month) )
      
      pop_year_month <- rbind(pop_year_month,df)
    }
  }
}
print( Sys.time() - start )

# Save 
write.csv(x = pop_year_month, file= "./processed_data/20_aut_mig/climate/scPDSI/21_pop_year_minmax_scPDSI.csv", row.names = F)

pop_year_month <- read.csv("./processed_data/20_aut_mig/climate/scPDSI/21_pop_year_minmax_scPDSI.csv")


pop_year_scPDSI <- pop_year_month %>%
  dplyr::group_by(population, year) %>%
  dplyr::summarise(mean_scPDSI = stats::weighted.mean(x= mean_w_scPDSI,w=day_month,na.rm = TRUE)) %>%
  #dplyr::summarise(Q10_scPDSI = stats::weighted.mean(x= Q10_w_scPDSI,w=day_month,na.rm = TRUE)) %>%
  dplyr::ungroup() %>%
  dplyr::mutate(year = as.numeric(year))

## c. Extract drought intensity trends: lm(mean_scPDSI~year) ----

list_pop <- unique(pop_year_scPDSI$population)

pop_scPDSI <- data.frame()

for (l in list_pop){
  
  cat("\n",l, round(match(l,list_pop)*100/length(list_pop), digits=1),"%","\n")
  
  #l <- "Cir_gal_ESP"
  one_pop <- pop_year_scPDSI %>%
    dplyr::filter(population == l) 
  
  model <- lm(formula = mean_scPDSI ~ year, data = one_pop )
  
  coef <- as.numeric(coef(summary(model))[,'Estimate'][2])
  
  pvalue <- as.numeric(coef(summary(model))[,'Pr(>|t|)'][1])
  
  df <- data.frame(population = l, 
                   coef_lm_scPDSI = coef, 
                   pvalue = pvalue)
  pop_scPDSI <- bind_rows(pop_scPDSI, df)
  
}

# Save data
write.csv(x = pop_scPDSI, file= "./processed_data/20_aut_mig/climate/scPDSI/22_AM_scPDSI_grid4_minmax_trends_lm.csv", row.names = F)

df <- left_join(erlob_trend_short, pop_scPDSI) %>%
  dplyr::rename(var = coef_lm_scPDSI,
                trend = short_trend) %>%
  dplyr::filter(population != "Emb_hor_BLR" & #2 pts
                  population != "Cor_gar_AUT" & #1 pts
                  population != "Cap_eur_FRA" & #5 pts
                  population != "Str_tur_FRA")# No starting pts


# Save plot
main_title <- "Mean annual scPDSI trends during fall migration"
y_axis <- "Coefficients from LR min-max"

fp <- file.path("./plots/20_aut_mig/climate/scPDSI/", paste0("AM_trends_scPDSI_minmax_lm.csv", ".png"))

p <- plot_boxplot(df, main_title, y_axis, test_y = -0.5,fp)
p

# VII. HFP ----

## a. Extract mean HFP within each spatial unit ----

pop_mig <- unique(mig_pop_space_units$population)

spatial_units_hfp <- data.frame()


for (l in pop_mig){
  
  cat(l, round(match(l,pop_mig)*100/length(pop_mig), digits=1),"%")
  
  #l <- "Acr_aru_CZE"
  
  one_pop <- mig_pop_space_units %>%
    dplyr::filter(population == l)
  
  erlob_pop <- erlob_trend_short %>%
    dplyr::filter(population == l)
  
  trend_period <- as.character(seq(2001, erlob_pop$max))
  
  for (year in trend_period){

    year_extract <- as.numeric(year) - 1

    cat("\n",year_extract,"\n")

    raster <- terra::rast(paste0("./data/human_footprint/hfp",
                                 as.character(year_extract),
                                 ".tif"))

    d_sf <- one_pop %>%
      st_transform(crs = crs(raster)) %>%
      dplyr::mutate(population = l)

    mean_su <- data.frame(mean_hfp = exactextractr::exact_extract(x = raster ,
                                                                  y = d_sf,
                                                                  fun = "mean",
                                                                  progress = FALSE))

    mean_su$day_presence_w <- d_sf$day_presence_w

    pop_mean <- data.frame(mean_hfp = mean(mean_su$mean_hfp, na.rm= TRUE),
                           mean_w_hfp = weighted.mean(mean_su$mean_hfp, mean_su$day_presence_w, na.rm = TRUE))

    pop_mean <- pop_mean %>%
      dplyr::mutate(population = l, year = year ) %>%
      dplyr::select(population, year, mean_hfp,mean_w_hfp)

    spatial_units_hfp <- rbind(spatial_units_hfp,pop_mean)
    }
}

# Save data
write.csv(spatial_units_hfp, "./processed_data/20_aut_mig/HFP/21_AM_HFP__2000max.csv",row.names = F)
spatial_units_hfp <- read.csv( "./processed_data/20_aut_mig/HFP/21_AM_HFP__2000max.csv")

## b. Extract hfp rate trends: lm(hfp_mean ~year) ----

list_pop <- unique(spatial_units_hfp$population)

pop_hfp <- data.frame()

for (l in list_pop){
  
  cat("\n",l, round(match(l,list_pop)*100/length(list_pop), digits=1),"%","\n")
  
  #l <- "Mil_mig_SVK"
  one_pop <- spatial_units_hfp %>%
    dplyr::filter(population == l) 
  
  model <- lm(formula = mean_w_hfp ~ year, data = one_pop )
  
  coef <- as.numeric(coef(summary(model))[,'Estimate'][2])
  
  pvalue <- as.numeric(coef(summary(model))[,'Pr(>|t|)'][1])
  
  df <- data.frame(population = l, 
                   coef_lm = coef, 
                   pvalue = pvalue)
  pop_hfp <- bind_rows(pop_hfp, df)
  
}

# Save data
write.csv(pop_hfp, "./processed_data/20_aut_mig/HFP/22_AM_HFP__2000max_trends_grids4.csv",row.names = F)
pop_hfp <- read.csv("./processed_data/20_aut_mig/HFP/22_AM_HFP__2000max_trends_grids4.csv")

df <- left_join(erlob_trend_short, pop_hfp) %>%
  dplyr::rename(var = coef_lm,
                trend = short_trend) %>%
  dplyr::filter(population != "Emb_hor_BLR" & #2 pts
                  population != "Cor_gar_AUT" & #1 pts
                  population != "Cap_eur_FRA" & #5 pts
                  population != "Str_tur_FRA")# No starting pts


# Save plot 
main_title <- "Annual HFP trends during fall migration"
y_axis <- "Coefficients from linear regression 2000-max"

path <- "./plots/aut_mig/HFP"

fp <- file.path(path, paste0("Trends_wmean_2000max_HFP", ".png"))

p <- plot_boxplot(df, main_title, y_axis, test_y = -0.2,fp)
p



## c. Extract mean HFP  ----

pop_mig <- unique(spatial_units_hfp$population)

spatial_units_hfp <- select_minmax(list_pop = pop_mig,
                                   erlob_trend = erlob_trend_short,
                                   spatial_units_year_var = spatial_units_hfp)


abs_hfp <- spatial_units_hfp %>%
  dplyr::group_by(population) %>%
  dplyr::summarise(mean_hfp = mean(mean_w_hfp))

#write.csv(abs_hfp, "./processed_data/20_aut_mig/HFP/23_AM_HFP_mean_grids4.csv",row.names = F)

# Save plot

df <- left_join(erlob_trend_short, abs_hfp) %>%
  dplyr::rename(var = mean_hfp,
                trend = short_trend) %>%
  dplyr::filter(population != "Emb_hor_BLR" & #2 pts
                  population != "Cor_gar_AUT" & #1 pts
                  population != "Cap_eur_FRA" & #5 pts
                  population != "Str_tur_FRA")# No starting pts


# Save plot 
main_title <- "Mean HFP  during fall migration"
y_axis <- "Mean HFP 2000"

path <- "./plots/aut_mig/HFP/"

fp <- file.path(path, paste0("Mean_wmean_HFP", ".png"))

p <- plot_boxplot(df, main_title, y_axis, test_y = 5,fp)
p


# VIII. Hunting ----

## a. Extract mean hunting risk within each spatial unit ----

sps_list <- read.csv2("./data/sps_list.csv") %>%
  dplyr::select(Code,Size)

pop_mig <- unique(mig_pop_space_units$population)

spatial_units_hunt <- data.frame()

for (l in pop_mig){
  
  cat(l, round(match(l,pop_mig)*100/length(pop_mig), digits=1),"%")
  
  one_pop <- mig_pop_space_units %>%
    dplyr::filter(population == l)
  
  erlob_pop <- erlob_trend_short %>%
    dplyr::filter(population == l)
  
  sps_s <- sps_list %>%
    dplyr::filter(grepl(str_split(l, "_(?=[:upper:])")[[1]][1], Code))
  
  #' Buchan, Claire; M. A. Franco, Aldina; Catry, Inês; Gamero, Anna; Klvaňová, Alena; Gilroy, James (2022). 
  #' Relative hunting risk for large- and small-bodied Afro-Palaearctic migratory birds. figshare. 
  #' Dataset. https://doi.org/10.6084/m9.figshare.19745830.v3
  
  if(sps_s$Size == "S"){
    raster <- terra::rast("./data/hunting/hunt_small_01.tif")

  } else if (sps_s$Size == "L") {
    
    raster <- terra::rast("./data/hunting/hunt_large_01.tif")
  }
  
  d_sf <- one_pop %>%
    st_transform(crs = crs(raster)) %>%
    dplyr::mutate(population = l)
  
  mean_su <- data.frame(mean_hunt = exactextractr::exact_extract(x = raster , 
                                                                y = d_sf, 
                                                                fun = "mean",
                                                                progress = FALSE))
  
  mean_su$day_presence_w <- d_sf$day_presence_w
  
  pop_mean <- data.frame(mean_hunt = mean(mean_su$mean_hunt, na.rm= TRUE),
                         mean_w_hunt = weighted.mean(mean_su$mean_hunt, mean_su$day_presence_w, na.rm = TRUE)) 
  
  pop_mean <- pop_mean %>%
    dplyr::mutate(population = l ) %>%
    dplyr::select(population, mean_hunt,mean_w_hunt)
  
  spatial_units_hunt <- rbind(spatial_units_hunt,pop_mean)

}               

write.csv(spatial_units_hunt, "./processed_data/20_aut_mig/hunting/21_AM_hunting_grids4.csv",row.names = F)



## b. Relationship to population trends ----

df <- left_join(erlob_trend_short, spatial_units_hunt) %>%
  dplyr::rename(var = mean_w_hunt,
                trend = short_trend) %>%
  dplyr::filter(population != "Emb_hor_BLR" & #2 pts
                  population != "Cor_gar_AUT" & #1 pts
                  population != "Cap_eur_FRA" & #5 pts
                  population != "Str_tur_FRA")# No starting pts


# Save plot 
main_title <- "Relative hunting risk during fall migration"
y_axis <- "Weighted mean"

path <- "./plots/20_aut_mig/hunting"

fp <- file.path(path, paste0("Relative_huntingrisk_wmean", ".png"))

p <- plot_boxplot(df, main_title, y_axis, test_y = 0.05,fp)
p

# VIII. Powerlines ----

## a. Extract powerlines km risk within each spatial unit ----

list_pop <- unique(mig_pop_space_units$population)

power_lines <- sf::st_read(dsn="./data/powerlines/osm_power_tmm/osm_power_tmm.shp") %>%
  st_transform(crs = "ESRI:54009") 

pop_power <- data.frame()

for (l in list_pop){
  
  cat(l, round(match(l,list_pop)*100/length(list_pop), digits=1),"%")
  
  one_pop <- mig_pop_space_units %>%
    dplyr::filter(population == l)
  
  int <- st_intersection(power_lines,one_pop) %>%
    group_by(population,seqnum,day_presence_w) %>%
    summarize(geometry = st_union(geometry)) %>%
    ungroup() %>%
    mutate(len = tapply(st_length(.), .$seqnum,sum) ) %>% st_drop_geometry()
  
  power <- data.frame(population = l, 
                      mean_w_pl = weighted.mean(int$len,
                                                int$day_presence_w,
                                                na.rm = TRUE),
                      med_pl = median(int$len,
                                      na.rm = TRUE)) 
  
  pop_power <- rbind(pop_power,power)
  
}               
write.csv(x = pop_power, file= "./processed_data/20_aut_mig/powerlines/21_AM_powerlines.csv", row.names = F)


## b. Relation to population trends ----
{
  df <- left_join(erlob_trend_short, pop_power) %>%
    dplyr::rename(var = mean_w_pl,
                  trend = short_trend)
  
  # Save plot 
  main_title <- "KM powerlines over fall migration route "
  y_axis <- "Median"
  
  path <- "./plots/20_aut_mig/powerlines/"
  
  fp <- file.path(path, paste0("AM_kmpowerlines_wmean", ".png"))
  
  p <- plot_boxplot(df, main_title, y_axis, test_y = 4e+07,fp)
  p
}
                     
# End ----
rm(list = ls())
graphics.off()




