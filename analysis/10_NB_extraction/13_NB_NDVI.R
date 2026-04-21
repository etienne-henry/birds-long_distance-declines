# 13. NDVI ---- 

## a. Process data ---- 

data_NB_track <-  sf::st_read(dsn="data/01_derived_data/10_winter/shape_hex/10_NB_flt_pts.shp") |>
  sf::st_transform(crs = "ESRI:54009") |>
  dplyr::mutate(month = lubridate::month(lubridate::ymd(dt))) 

data_NB_track$month[data_NB_track$month == 1] <- "01"
data_NB_track$month[data_NB_track$month == 2] <- "02"
data_NB_track$month[data_NB_track$month == 3] <- "03"
data_NB_track$month[data_NB_track$month == 4] <- "04"
data_NB_track$month[data_NB_track$month == 5] <- "05"
data_NB_track$month[data_NB_track$month == 6] <- "06"
data_NB_track$month[data_NB_track$month == 7] <- "07"
data_NB_track$month[data_NB_track$month == 8] <- "08"
data_NB_track$month[data_NB_track$month == 9] <- "09"
data_NB_track$month[data_NB_track$month == 10] <- "10"
data_NB_track$month[data_NB_track$month == 11] <- "11"
data_NB_track$month[data_NB_track$month == 12] <- "12"

## b. Start the extraction loop ---- 
# List of unique population values
pop_winter <- unique(data_NB_track$population)

# Mollweide grid for spatial transformation
su_moll <- grids_6_moll

# Data frame to store population, year, month, and other values
pop_year_month <- data.frame()

# Define vectors for monthly categorization
year_n <- c("01","02","03","04","05","06")  # Months for current year
year_n_1 <- c("07","08","09","10","11","12")  # Months for previous year

# Start timing the loop process
start <- Sys.time()

# Loop over each population in the dataset

for (p in pop_winter) { 
  # Print progress for each population
  cat("\n", p, round(match(p, pop_winter) * 100 / length(pop_winter), digits = 1), "%", "\n")
  
  # Filter data for the current population
  one_pop <- data_NB_track |> 
    dplyr::filter(population == p)
  
  # Filter erlob trend data for the current population
  erlob_pop <- erlob_trend |> 
    dplyr::filter(population == p)
  
  # Select longest period for extracting predictor
  period_max <- max(as.numeric(erlob_pop$pecbms_max), as.numeric(erlob_pop$erlob_short_max), na.rm =T)
  trend_period <- as.numeric(seq(1992, period_max))
  
  # Loop over each year in the trend period
  for (y in trend_period) {
    
    cat(y,"\n")
    
    # Extract unique months for the current population
    unique_months <- unique(one_pop$month)
    
    # Loop over each month
    for (m in unique_months) {
      
      cat(m,"\n")
      
      # Filter the population data for the current month
      one_pop_month <- one_pop |> 
        dplyr::filter(month == m)
      
      # Determine the year to extract NDVI data based on month
      year_extract <- ifelse(m %in% year_n_1, y - 1, y)
      
      # Isolate spatial units and calculate weighted day of presence for the population and month
      spaceunits <- isolate_pop_space_units(one_pop_month, su_moll)
      
      # Import the raster corresponding to the specific year and month
      raster_path <- paste0("data/00_raw_data/NDVI/NDVI_month/", as.character(year_extract), "_", m, "_NDVI.tif")
      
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
          progress = FALSE)
        
        # Calculate weighted mean of mean NDVI values based on day presence weights
        weighted_mean_ndvi <- weighted.mean(spaceunits$mean_su, spaceunits$day_presence_w, na.rm = TRUE)
        
        # Create data frame with results for current population, year, and month
        data.frame(
          w_mean = weighted_mean_ndvi,
          population = p,
          year = y,
          month = m,
          day_month = nrow(one_pop_month))
        
      }, error = function(e) {
        # If error, return NA for this month and year
        data.frame(w_mean = NA, population = p, year = y, month = m, day_month = NA)
      })
      
      # Append the monthly data frame to pop_year_month
      pop_year_month <- dplyr::bind_rows(pop_year_month, raster_data)
    }
  }
}

# Calculate and print the total elapsed time
print(Sys.time() - start)
# 12,7 h

# Save intermediate data
write.csv(
  x = pop_year_month, 
  file= "data/01_derived_data/10_winter/NDVI/11_NB_pop__month_minmax_NDVI.csv", 
  row.names = F)

pop_year_month <- read.csv("data/01_derived_data/10_winter/NDVI/11_NB_pop__month_minmax_NDVI.csv")

pop_year_NDVI <- pop_year_month |>
  dplyr::group_by(population, year) |>
  dplyr::summarise(mean_w_NDVI = stats::weighted.mean(x= w_mean,w=day_month,na.rm = TRUE)) |>
  dplyr::ungroup() |>
  dplyr::mutate(year = as.numeric(year))

# Select period over which we want to calculate trends
pop_year_NDVI_minmax <- select_minmax_trend(
  list_pop = pop_winter,
  erlob_trend_df = erlob_trend, 
  trend = "erlob_short",
  spatial_units_year_var = pop_year_NDVI)

write.csv(x = pop_year_NDVI_minmax, file= "data/01_derived_data/10_winter/NDVI/12_NB_pop_year_minmax_NDVI.csv", row.names = F)

## c. Extract NDVI rate trends: lm(mean_w_NDVI~year) ----

pop_NDVI <- data.frame()

for (l in pop_winter){
  
  cat("\n",l, round(match(l,pop_winter)*100/length(pop_winter), digits=1),"%","\n")

  one_pop <- pop_year_NDVI_minmax |>
    dplyr::filter(population == l) 
  
  model <- lm(formula = mean_w_NDVI ~ as.numeric(year), data = one_pop )
  
  coef <- as.numeric(coef(summary(model))[,'Estimate'][2])
  
  pvalue <- as.numeric(coef(summary(model))[,'Pr(>|t|)'][2])
  
  df <- data.frame(population = l, 
                   coef_lm = coef, 
                   pvalue = pvalue)
  pop_NDVI <- dplyr::bind_rows(pop_NDVI, df)
  
}

# Save final data
write.csv(x = pop_NDVI, file= "data/01_derived_data/10_winter/NDVI/13_NB_pop_month_minmax_NDVI.csv", row.names = F)
