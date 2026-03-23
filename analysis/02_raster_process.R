################ Title: Raster processing  ################ 

## Author: Etienne G. Henry
## Date: 15 November 2023


{
  library(tidyverse)
  library(sf)
  library(lubridate)
  #library(SDLfilter)
  #library(nngeo)
  #library(cowplot)
  library(grid)
  #library(ggnewscale)
  library(stringr)
  #library(amt)
  #library(sp)
  library(readxl)
  library(sfheaders)
  library(RColorBrewer)
  library(rnaturalearth)
  library(dggridR)
  library(raster)
  library(tidyterra)
  library(terra)
  library(exactextractr)
  library(ggpubr)
}

# NDVI -----

## a. yearly averaged  NDVI ---- 

list_month <- c("01","02","03","04","05","06","07","08","09","10","11","12")

new <- list() 

for (y in seq(1992,2019)){
  
  #y <- 2003
  
  i <- 0
  
  for (k in seq(1:12)){
    
    m <- list_month[k]
    
    for (h in c("01","02")){
      #Import the corresponding raster
    
      r <- terra::rast(paste0("./data/NDVI/PKU_GIMMS_NDVI_AVHRR_MODIS_consolidated/PKU_GIMMS_NDVI_V1.2_",
                              as.character(y),
                              m,
                              h,
                              ".tif"))
      
      names(r) <- c("value","error")
      r <- r$value

      r <- terra::subst(r,65535, NA)

      r <- as(r, "Raster")

      i <- i + 1 
      
      new[[i]] <- r
      
      print(i)
      
    }
    
  }
  
  r_stack <- raster::stack(new)
  
  mean_NDVI_year <- terra::mean(r_stack)
  
  raster::writeRaster(mean_NDVI_year, paste0("./data/NDVI/NDVI_year/",as.character(y),"_NDVI.tif"),overwrite=T)
  
  print(paste0(as.character(y),"_NDVI.tif"))
  
}

## b. monthly averaged  NDVI ---- 

list_month <- c("01","02","03","04","05","06","07","08","09","10","11","12")

for (y in seq(1991,2020)){
  
  #y <- 2003
  print(y)
  
  for (k in seq(1:12)){
    
    #k= 1
    
    m <- list_month[k]
    
    new <- list() 
    
    i <- 0
    
    for (h in c("01","02")){
      #Import the corresponding raster
      
      r <- terra::rast(paste0("./data/NDVI/PKU_GIMMS_NDVI_AVHRR_MODIS_consolidated/PKU_GIMMS_NDVI_V1.2_",
                              as.character(y),
                              m,
                              h,
                              ".tif"))
      
      names(r) <- c("value","error")
      r <- r$value
      
      r <- terra::subst(r,65535, NA)
      
      r <- as(r, "Raster")
      
      i <- i + 1 
      
      new[[i]] <- r
      
      print(i)
      
    }
    
    r_stack <- raster::stack(new)
    
    mean_NDVI_month <- terra::mean(r_stack)
    
    raster::writeRaster(mean_NDVI_month, paste0("./data/NDVI/NDVI_month/",as.character(y),"_",m,"_NDVI.tif"),overwrite=T)

    
  }

}



# Rainfall processing ---- 

raster <- terra::rast(paste0("./data/climate/rainfall/cru_ts4.07.2011.2020.pre.dat.nc"))
names(raster)

for (k in seq(1,120)){

  r <- raster[[k]]
  print(time(r))
  y <- as.character(lubridate::year(time(r)))
  m <- lubridate::month(time(r))
  m <- factor(m, levels=c(seq(1:12)), labels=c("01","02","03","04","05","06","07","08","09","10","11","12")) 
  
  raster::writeRaster(r, paste0("./data/climate/rainfall/cru_ts4_07_",y,"_",m,"_pre.tif"),overwrite=T)

}

list_month <- c("01","02","03","04","05","06","07","08","09","10","11","12")

new <- list() 

for (y in seq(1991,2020)){
  
  for (k in seq(1:12)){

    m <- list_month[k]
    r <- terra::rast( paste0("./data/climate/rainfall/cru_ts4_07_",as.character(y),"_",m,"_pre.tif"))
    r <- as(r, "Raster")
    
    new[[k]] <- r
    
  }
  
  r_stack <- raster::stack(new)
  
  sum_pre_year <- sum(r_stack)
  
  raster::writeRaster(sum_pre_year, paste0("./data/climate/rainfall/cru_ts4_07_",as.character(y),"_pre.tif"),overwrite=T)
  
  print(paste0("cru_ts4_07_",as.character(y),"_pre.tif"))
  
}

# Temperature processing ---- 

raster <- terra::rast(paste0("./data/climate/temperature/cru_ts4.07.2011.2020.tmp.dat.nc"))
names(raster)

for (k in seq(1,120)){
  
  r <- raster[[k]]
  print(time(r))
  y <- as.character(lubridate::year(time(r)))
  m <- lubridate::month(time(r))
  m <- factor(m, levels=c(seq(1:12)), labels=c("01","02","03","04","05","06","07","08","09","10","11","12")) 
  
  raster::writeRaster(r, paste0("./data/climate/temperature/cru_ts4_07_",y,"_",m,"_tmp.tif"),overwrite=T)
  
}

list_month <- c("01","02","03","04","05","06","07","08","09","10","11","12")

new <- list() 

for (y in seq(1991,2020)){
  
  for (k in seq(1:12)){
    
    m <- list_month[k]
    r <- terra::rast( paste0("./data/climate/temperature/cru_ts4_07_",as.character(y),"_",m,"_tmp.tif"))
    r <- as(r, "Raster")
    
    new[[k]] <- r
    
  }
  
  r_stack <- raster::stack(new)
  
  sum_tmp_year <- sum(r_stack)
  
  raster::writeRaster(sum_tmp_year, paste0("./data/climate/temperature/cru_ts4_07_",as.character(y),"_tmp.tif"),overwrite=T)
  
  print(paste0("cru_ts4_07_",as.character(y),"_tmp.tif"))
  
}


# scPDSI ----

for (k in seq(from=1081, to=1464)){
  
  a <- paste0("scpdsi_",as.character(k))
  
  r <- raster %>%
    select(a)
  
  time <- time(r)
  print(time)
  writeRaster(r, paste0("./data/climate/drought/scPDSI_cru_ts4_",substr(time,0,7),".tif"),overwrite=TRUE)
}

# Year sum

list_month <- c("01","02","03","04","05","06","07","08","09","10","11","12")

new <- list() 

for (y in seq(1991,2020)){
  
  for (k in seq(1:12)){
    
    m <- list_month[k]
    r <- terra::rast( paste0("./data/climate/drought/scPDSI_cru_ts4_",as.character(y),"-",m,".tif"))
    r <- as(r, "Raster")
    
    new[[k]] <- r
    
  }
  
  r_stack <- raster::stack(new)
  
  sum_tmp_year <- sum(r_stack)
  
  raster::writeRaster(sum_tmp_year, paste0("./data/climate/drought/scPDSI_cru_ts4_",as.character(y),".tif"),overwrite=T)
  
  print(paste0("cru_ts4_07_",as.character(y),"_tmp.tif"))
  
}

# Ag intensification ----
# Load necessary libraries
library(sf)
library(dplyr)
library(terra)
library(ggplot2)
library(tidyterra)

# Read the shapefile and transform its CRS
AE_flyway <- sf::st_read(dsn = "./data/GIS_layers/st_area_50m.shp") %>%
  st_transform(crs = "ESRI:54009") %>%
  dplyr::rename(country = NAME)



# Match and correct country names
AE_flyway$country <-  dplyr::recode(AE_flyway$country,
                                    "\xc5land" = "Finland",
                                    "Isle of Man" = "United Kingdom of Great Britain and Northern Ireland",
                                    "Guernsey" = "United Kingdom of Great Britain and Northern Ireland",
                                    "Jersey" = "United Kingdom of Great Britain and Northern Ireland",
                                    "Moldova" = "Republic of Moldova",
                                    "Montenegro" = "Serbia and Montenegro",
                                    "Serbia" = "Serbia and Montenegro",
                                    "C\xf4te d'Ivoire" = "Cote d'Ivoire",
                                    "Bosnia and Herz." = "Bosnia and Herzegovina",
                                    "Central African Rep." = "Central African Republic",
                                    "Dem. Rep. Congo" = "Democratic Republic of the Congo",
                                    "Eq. Guinea" = "Equatorial Guinea",
                                    "N. Cyprus" = "North Cyprus",
                                    "S\xe3o Tom\xe9 and Principe" = "Sao Tome and Principe",
                                    "Somaliland" = "Somalia",
                                    "Swaziland" = "Eswatini",
                                    "Syria" = "Syrian Arab Republic",
                                    "Tanzania" = "United Republic of Tanzania",
                                    "United Kingdom" = "Uni
                               ted Kingdom of Great Britain and Northern Ireland",
                                    "S. Sudan" = "Sudan")
# Group shapefile data in 1 'MULTIPOLYGON' per country
geom <- geom %>%
  dplyr::group_by(country) %>% 
  dplyr::summarize(geometry = st_union(geometry)) 
  


## a. Pesticides ----

# Path for pesticides use
dir_pest <- "./data/ag_intensification/Inputs_Pesticides_Use_E_All_Data_(Normalized)/"

# Read the pesticides data
pest <- read.csv(paste0(dir_pest, "Inputs_Pesticides_Use_E_All_Data_(Normalized).csv")) %>%
  dplyr::filter(Element == "Use per area of cropland" & 
           Item == "Pesticides (total)") %>%
  dplyr::select(Area, Year, Value)

# Adjust country names in the pesticides data
pest$Area <- dplyr::recode(pest$Area,
                           "Montenegro" = "Serbia and Montenegro",
                           "Serbia" = "Serbia and Montenegro",
                           "Sudan (former)" = "Sudan",
                           "Netherlands (Kingdom of the)" = "Netherlands",
                           "Russian Federation" = "Russia",
                           "T\xfcrkiye" = "Turkey")

# Mean pesticide use per area in Serbia and Montenegro 
pest_area <- pest %>%
  dplyr::rename(country = Area, year = Year) %>%
  dplyr::group_by(country, year) %>%
  dplyr::summarize(pest_area = mean(Value, na.rm = TRUE)) %>% 
  dplyr::ungroup()


# Generate rasters and plots for each year
for (y in seq(1990, 2020)) {
  cat("Processing year:", y, "\n")
  
  pest_y <- pest_area %>%
    filter(year == y)
  
  pest_geom <- left_join(geom, pest_y, by = "country")
  
  # Create SpatVector and rasterize
  v <- vect(pest_geom)
  r <- rast(v, ncol = 10000, nrow = 10000)
  pest_r <- rasterize(v, r, "pest_area")
  values(pest_r)[values(pest_r) == 0] <- NA
  
  raster::crs(pest_r) <- "ESRI:54009"
  
  # Save raster file
  writeRaster(pest_r,
              paste0(dir_pest, "pesticides_perarea_", as.character(y), ".tif"), overwrite = TRUE)
  
  # Create and save plot
  p <- ggplot() +
    tidyterra::geom_spatraster(data = pest_r) +
    geom_sf(data = AE_flyway, fill = NA, color = "grey20", lwd = 0.1) +
    tidyterra::scale_fill_hypso_c(palette = "wiki-2.0_hypso", direction = -1,
                                  limits = c(0, 20),
                                  breaks = c(0, 10,20),
                                  labels = c(0, 10,20)) +
    theme_classic()+
    theme(legend.title = element_blank(),
          legend.position = c(0.17, 0.16),
          plot.margin=unit(c(0,0,0,0), "cm"),
          legend.key.size = unit(0.6, 'cm'),
          plot.title = element_text(hjust = 0.5)) +
    labs(title = paste0("Pesticides kg/ha SAU","\n",y)) 

  fp <- paste0(dir_pest, "plots/pesticides", as.character(y), ".png")
  
  ggsave(plot = p, filename = fp, device = "png")
}

## b. Fertilizers ----

# Path for fertilizers use
dir_fert <- "./data/ag_intensification/Inputs_FertilizersNutrient_E_All_Data_(Normalized)/"

# Read the pesticides data
fert <- read.csv(paste0(dir_fert, "Inputs_FertilizersNutrient_E_All_Data_(Normalized).csv"))

# Adjust country names in the pesticides data
fert$Area <- dplyr::recode(fert$Area,
                           "Montenegro" = "Serbia and Montenegro",
                           "Serbia" = "Serbia and Montenegro",
                           "Sudan (former)" = "Sudan",
                           "Netherlands (Kingdom of the)" = "Netherlands",
                           "Russian Federation" = "Russia",
                           "T\xfcrkiye" = "Turkey")

# Filter and select relevant columns
fert_area <- fert %>%
  dplyr::filter(Element == "Use per area of cropland") %>%
  dplyr::group_by(Area, Year) %>%
  dplyr::summarise(total_fert = sum(Value)) %>%
  dplyr::ungroup() %>%
  dplyr::rename(country = Area, year = Year)

for (y in seq(1990, 2020)) {
  cat("Processing year:", y, "\n")

  fert_y <- fert_area %>%
    filter(year == y)
  summary(fert_y$total_fert)
  
  fert_geom <- left_join(geom, fert_y, by = "country")
  
  # Create SpatVector and rasterize
  v <- vect(fert_geom)
  r <- rast(v, ncol = 10000, nrow = 10000)
  fert_r <- rasterize(v, r, "total_fert")
  values(fert_r)[values(fert_r) == 0] <- NA
  
  raster::crs(fert_r) <- "ESRI:54009"
  
  # Save raster file
  writeRaster(fert_r,
              paste0(dir_fert, "fertilizer_perarea_", as.character(y), ".tif"), overwrite = TRUE)
  
  # Create and save plot
  p <- ggplot() +
    tidyterra::geom_spatraster(data = fert_r) +
    geom_sf(data = AE_flyway, fill = NA, color = "grey20", lwd = 0.1) +
    tidyterra::scale_fill_hypso_c(palette = "wiki-2.0_hypso", direction = -1,
                                  limits = c(0, 500),
                                  breaks = c(0,100,300,500),
                                  labels = c(0,100,300,500)) +
    theme_classic()+
    theme(legend.title = element_blank(),
          legend.position = c(0.17, 0.16),
          plot.margin=unit(c(0,0,0,0), "cm"),
          legend.key.size = unit(0.6, 'cm'),
          plot.title = element_text(hjust = 0.5)) +
    labs(title = paste0("Fertilizers kg/ha SAU","\n",y))

  fp <- paste0(dir_fert, "plots/fertilizer_", as.character(y), ".png")
  
  ggsave(plot = p, filename = fp, device = "png")
}


library(ggpubr)
library(rnaturalearth)


world <- ne_download(scale = 110, type = "countries") 

x <- world@data %>%
  select(NAME, CONTINENT) %>%
  rename(country = NAME, continent = CONTINENT)

# Match and correct country names
x$country <-  dplyr::recode(x$country,
                               "\xc5land" = "Finland",
                               "Isle of Man" = "United Kingdom of Great Britain and Northern Ireland",
                               "Guernsey" = "United Kingdom of Great Britain and Northern Ireland",
                               "Jersey" = "United Kingdom of Great Britain and Northern Ireland",
                               "Moldova" = "Republic of Moldova",
                               "Montenegro" = "Serbia and Montenegro",
                               "Serbia" = "Serbia and Montenegro",
                               "C\xf4te d'Ivoire" = "Cote d'Ivoire",
                               "Bosnia and Herz." = "Bosnia and Herzegovina",
                               "Central African Rep." = "Central African Republic",
                               "Dem. Rep. Congo" = "Democratic Republic of the Congo",
                               "Eq. Guinea" = "Equatorial Guinea",
                               "N. Cyprus" = "North Cyprus",
                               "S\xe3o Tom\xe9 and Principe" = "Sao Tome and Principe",
                               "Somaliland" = "Somalia",
                               "Swaziland" = "Eswatini",
                               "Syria" = "Syrian Arab Republic",
                               "Tanzania" = "United Republic of Tanzania",
                               "United Kingdom" = "United Kingdom of Great Britain and Northern Ireland",
                               "S. Sudan" = "Sudan")

x <- x %>% distinct(country, continent)


c <- left_join(b,x)

{
  c$continent[c$country == "Andorra"] <- "Europe"
  c$continent[c$country == "Bahrain"] <- "Asia"
  c$continent[c$country == "Eswatini"] <- "Africa"
  c$continent[c$country == "Liechtenstein"] <- "Europe"
  c$continent[c$country == "Malta"] <- "Europe"
  c$continent[c$country == "Monaco"] <- "Europe"
  c$continent[c$country == "Sao Tome and Principe"] <- "Africa"
  c$continent[c$country == "San Marino"] <- "Europe"
  c$continent[c$country == "Vatican"] <- "Europe"
  
  
}

hist(log(c$total_fert))
model <- lm(total_fert~pest_area*continent,c)
summary(model)
n_miss <- 0

for (l in 1:nrow(c)){
  

  if( !is.na(c$pest_area[l]) & is.na(c$total_fert[l])) {
    
    new <- data.frame(pest_area=c$pest_area[l],
                      continent=c$continent[l])

    c$total_fert[l] <- predict(model, newdata = new)[[1]]

    
    n_miss <- n_miss + 1
    
  }
  
  
}




# End ----
rm(list = ls())
graphics.off()

