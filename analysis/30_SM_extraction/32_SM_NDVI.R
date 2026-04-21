# 32. NDVI ----

## a. Process data ---- 

levels_m = c(1,2,3,4,5,6,7,8,9,10,11,12)
labels_m = c("01","02","03","04","05","06","07","08","09","10","11","12")

data <- data_mig |>
  dplyr::arrange(population) |>
  mutate(month = factor(lubridate::month(ymd(dt)),
                        levels = levels_m, 
                        labels = labels_m)) |>
  dplyr::filter(population != "Pan_hal_ITA" & population != "Cic_cic_KAL")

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
for (l in list_pop[22:length(list_pop)]) { 
  # Print progress for each population
  cat("\n", l, round(match(l, list_pop) * 100 / length(list_pop), digits = 1), "%", "\n")
  
  # Filter data for the current population
  one_pop <- data |> 
    dplyr::filter(population == l)
  
  # Filter erlob trend data for the current population
  erlob_pop <- erlob_trend_short |> 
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
      one_pop_month <- one_pop |> 
        dplyr::filter(month == m)
      
      # Determine the year to extract NDVI data based on month
      year_extract <- y
      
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

pop_year_montha <- pop_year_month

# Calculate and print the total elapsed time
print(Sys.time() - start)

# Save data
# Save data
write.csv(x = pop_year_month, file= "./processed_data/30_spr_mig/NDVI/31_SM_NDVI__minmax_month.csv", row.names = F)
pop_year_month <- read.csv("./processed_data/30_spr_mig/NDVI/31_SM_NDVI__minmax_month.csv")

pop_year_NDVI <- pop_year_month |>
  dplyr::group_by(population, year) |>
  dplyr::summarise(mean_w_NDVI = stats::weighted.mean(x= w_mean,w=day_month,na.rm = TRUE)) |>
  dplyr::ungroup() |>
  dplyr::mutate(year = as.numeric(year))

## b. Extract NDVI trends: lm(NDVI~year) ----

list_pop <- unique(pop_year_NDVI$population)

pop_NDVI <- data.frame()

for (l in list_pop){
  
  cat("\n",l, round(match(l,list_pop)*100/length(list_pop), digits=1),"%","\n")
  
  #l <- "Mil_mig_SVK"
  one_pop <- pop_year_NDVI |>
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
write.csv(x = pop_NDVI, file= "./processed_data/30_spr_mig/NDVI/32_SM_NDVI_minmax_grid4_trends_lm.csv", row.names = F)
