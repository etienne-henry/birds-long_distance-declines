# 43. NDVI ---- 

## a. Extract mean NDVI on breeding ground per year ----

# List population
pop_BD <- unique(BD_pop_space_units$population)

# Start loop
pop_year_month <- data.frame()

start <- Sys.time()

for (l in pop_BD){ 
  
  cat("\n",l, round(match(l,pop_BD)*100/length(pop_BD), digits=1),"%","\n")
  
  one_pop <- BD_pop_space_units |>
    dplyr::filter(population == l)
  
  erlob_pop <- erlob_trend |>
    dplyr::filter(population == l)
  
  # Select longest period for extracting predictor
  period_max <- max(as.numeric(erlob_pop$pecbms_max), as.numeric(erlob_pop$erlob_short_max), na.rm =T)
  trend_period <- as.numeric(seq(1991, period_max))
  
  for (y in trend_period){
    
    cat("\n", y, "\n")

    for (m in BD_months){
            
      # Import the raster corresponding to the specific year and month
      raster_path <- paste0("data/00_raw_data/NDVI/NDVI_month/", as.character(y), "_", m, "_NDVI.tif")

      raster_data <- tryCatch({
        raster <- terra::rast(raster_path)
        
        # Transform spatial units to match the raster's CRS
        spaceunits <- sf::st_transform(one_pop, crs = terra::crs(raster))
        
        # Extract mean NDVI values within each spatial unit
        spaceunits[c("mean_su")] <- exactextractr::exact_extract(
          x = raster, 
          y = spaceunits, 
          fun = "mean",
          progress = FALSE)
        
        # Calculate mean of mean NDVI values 
        mean_ndvi <- mean(spaceunits$mean_su, na.rm = TRUE)
        
        # Create data frame with results for current population, year, and month
        raster_data <- data.frame(
          population = l,
          year = y,
          month = m,
          mean_ndvi = mean_ndvi)
    
      }, error = function(e) {
        # If error, return NA for this month and year
        raster_data <- data.frame(
          population = l, 
          year = y, 
          month = m,
          mean_ndvi = NA)
      })
      
      pop_year_month <- rbind(pop_year_month,raster_data)
    }
  }
}
print( Sys.time() - start )
# 8 min

pop_year_month <- pop_year_month |>
  dplyr::filter(!is.na(mean_ndvi)) |>
  dplyr::mutate(year = as.integer(year))

# Save intermediate data
write.csv(x = pop_year_month, file= "data/01_derived_data/40_breeding/NDVI/41_BD_1991max_pop_year_month_NDVI.csv", row.names = F)
pop_year_month <- read.csv("data/01_derived_data/40_breeding/NDVI/41_BD_1991max_pop_year_month_NDVI.csv")

# Average across the year
pop_year_NDVI <- pop_year_month |>
  sf::st_drop_geometry() |>
  dplyr::group_by(population, year) |>
  dplyr::summarise(mean_NDVI = mean(x= mean_ndvi,na.rm = TRUE)) |>
  dplyr::ungroup() |>
  dplyr::mutate(year = as.numeric(year)) 

# Save intermediate data
write.csv(x = pop_year_NDVI, file= "data/01_derived_data/40_breeding/NDVI/42_BD_1991max_pop_year_NDVI.csv", row.names = F)

## b. Extract NDVI rate trends: lm(mean_w_NDVI~year) ----

pop_year_NDVI_minmax <- select_minmax_trend(
  list_pop = pop_BD, 
  erlob_trend_df = erlob_trend,
  trend = "erlob_short", 
  spatial_units_year_var = pop_year_NDVI)

# Start loop
pop_NDVI <- data.frame()

for (l in pop_BD){
  
  cat("\n",l, round(match(l,pop_BD)*100/length(pop_BD), digits=1),"%","\n")
  
  one_pop <- pop_year_NDVI_minmax |>
    dplyr::filter(population == l) 
  
  model <- lm(formula = mean_NDVI ~ year, data = one_pop )
  
  coef <- as.numeric(coef(summary(model))[,'Estimate'][2])
  
  pvalue <- as.numeric(coef(summary(model))[,'Pr(>|t|)'][1])
  
  df <- data.frame(population = l, 
                   coef_lm = coef, 
                   pvalue = pvalue)
  pop_NDVI <- dplyr::bind_rows(pop_NDVI, df)
  
}

# Save final data
write.csv(x = pop_NDVI, file= "data/01_derived_data/40_breeding/NDVI/43_BD_minmax_pop_NDVI.csv", row.names = F)

# c. Plot boxplot ----
df <- dplyr::left_join(erlob_trend, pop_NDVI) |>
  dplyr::rename(var = coef_lm,
                trend = short_trend)

main_title <- "Annual NDVI during BD season"
y_axis <- "Coefficients LR min-max"

path <- "figures/40_breeding/NDVI"

fp <- file.path(path, paste0("Trends_BD_wmean_minmax_NTL", ".png"))

p <- plot_boxplot(df, main_title, y_axis, test_y = 5,fp)
p
