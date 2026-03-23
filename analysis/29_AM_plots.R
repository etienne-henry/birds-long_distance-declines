{
  grids_4 <- dgconstruct(res=4)
  grids_4 <-  dgearthgrid(grids_4)
  grids_4_moll <- st_crop(grids_4,box) %>% 
    st_transform(crs = "ESRI:54009")
  
  
  data_moll <-  sf::st_read(dsn="data/00_raw_data/tracking_data/ds_final_25MAY2022a.gpkg") |>
    dplyr::select(fix, sensor,species = sps, population = final_ds_id,id, f_bio_yr, period = bhvr1, dt, year, yday)
  
  
  data_mig <- data_moll %>%
    dplyr::filter(period == "aut_mig")
  
  data <- data_mig
  
  data$half <- half_month(data$dt)
  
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
  
  data <- data %>%
    dplyr::mutate(month_half = paste0(month,half)) %>%
    dplyr::select(-half)
  
  rm(data_moll,data_mig)
  
  
  erlob_trend_short <- read.csv("./data/ERLoB_2021/erlob_track_short.csv")
  # Delete Cic_cic_DEU trend stable, keep increasing 
  erlob_trend_short <- erlob_trend_short[-25,]
  
  erlob_trend_short$short_trend <- factor(erlob_trend_short$short_trend,
                                          levels=c("Increasing","Stable","Fluctuating","Decreasing","Unknown" ))
  
  erlob_trend_short <- erlob_trend_short %>%
    tidyr::separate(col = short_period, into = c("min", "max"), sep = "\\-")
  
  
}

## c. plot NDVI ----

l = "Acr_pal_BLR"

su_moll <- grids_4_moll

one_pop <- data %>%
  dplyr::filter(population == l)

erlob_pop <- erlob_trend_short %>%
  dplyr::filter(population == l)

trend_period <- as.numeric(seq(erlob_pop$min, erlob_pop$max))

dir_out <- c("./data/NDVI/plots")

y <- 2013

list_r <- as.character(unique(one_pop$month_half))


for (mh in list_r){
  
  #mh <- "0902"
  
  one_pop_hmonth <- one_pop %>%
    dplyr::filter(month_half == mh)
  
  m <- unique(one_pop_hmonth$month)
  
  # Extract value for fall migration year n-1 
  year_extract <- y - 1
  
  cat("\n",year_extract,"\n",mh,"\n")
  
  # Get the spatial unit and weighted day of presence 
  spaceunits <- weighted_pop_space_units(one_pop_hmonth, su_moll)
  
  #Import raster
  raster <- terra::rast(paste0("./data/NDVI/PKU_GIMMS_NDVI_AVHRR_MODIS_consolidated/PKU_GIMMS_NDVI_V1.2_",
                               as.character(year_extract),
                               mh,
                               ".tif"))
  names(raster) <- c("value","error")
  
  raster <- raster$value
  raster <- terra::subst(raster,65535, NA)
  
  e <- as(extent(-30, 62,-36, 75), 'SpatialPolygons')
  crs(e) <- "+proj=longlat +datum=WGS84 +no_defs"
  r <- crop(raster, e)
  
  #plot(raster)
  p <- ggplot() +
    geom_sf(data = AE_flyway %>% st_transform(crs = "epsg:4326"),
            fill = "grey99", 
            color = "grey80",
            lwd = 0.1) +
    tidyterra::geom_spatraster(data = r)+
    scale_fill_hypso_c(direction = -1)+
    geom_sf(data = mig_pop_space_units %>% st_transform(crs = "epsg:4326"), 
            alpha = 0.2) +
    geom_sf(data = one_pop_hmonth %>% st_transform(crs = "epsg:4326"), 
            alpha = 0.1) +
    labs(title = paste(l, year_extract, mh))+
    theme_classic()+
    theme(legend.title = element_blank(),
          legend.position = c(0.2, 0.15),
          plot.margin=unit(c(0,0,0,0), "cm"),
          legend.key.size = unit(0.3, 'cm'))
  
  fp <- file.path(dir_out, paste0(mh, ".png"))
  
  
  ggsave(plot = p, 
         filename = fp, 
         device = "png")
  
  
}
