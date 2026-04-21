
# Functions extraction ----

#' For a given year, this function allows us to extract the average value of a raster underlying our hexagons.
#' Over the population distributions, we then weight each value by the nb of day of presence per hexagons. 
#' This function take as entry:
#' - a list of population 
#' - hexagons with nb day of presence
#' - year of extraction
#' - raster of the covariate
#' This function returns:
#' - dataframe with population and corresponding weighted covariate value

extract_wmean_1year <- function(list_pop, pop_space_units, year, RASTER){
  
  start <- Sys.time()
  
  spatial_units_pp <- data.frame()
  
  for (l in list_pop){
    
    cat(l, round(match(l,list_pop)*100/length(list_pop), digits=1),"%","\n")
    
    #l <- "Cuc_can_DNK"
    
    one_pop <- pop_space_units |>
      dplyr::filter(population == l)
    
    raster <- RASTER(year)
    
    d_sf <- one_pop |>
      sf::st_transform(crs = crs(raster)) |>
      dplyr::mutate(population = l)
    
    mean_su <- data.frame(mean_var = exactextractr::exact_extract(x = raster , 
                                                                  y = d_sf, 
                                                                  fun = "mean",
                                                                  progress = FALSE))
    
    mean_su$day_presence_w <- d_sf$day_presence_w
    
    pop_mean <- data.frame(mean_var = mean(mean_su$mean_var, na.rm= TRUE),
                           mean_w_var = weighted.mean(mean_su$mean_var, mean_su$day_presence_w, na.rm = TRUE)) 
    
    pop_mean <- pop_mean |>
      dplyr::mutate(population = l) |>
      dplyr::select(population, mean_var,mean_w_var)
    
    spatial_units_pp <- rbind(spatial_units_pp,pop_mean)
  }
  
  print( Sys.time() - start )
  return(spatial_units_pp)
  
}

extract_wmean_peryear <- function(list_pop, pop_space_units, erlob_trend, min, RASTER, year_extract) {
  # This function calculates the weighted mean of a raster variable for each population per year.
  # Arguments:
  # list_pop - a list of population identifiers
  # pop_space_units - a data frame of spatial units corresponding to populations
  # erlob_trend - a data frame containing trend information for each population
  # min - the minimum year to start the trend period
  # RASTER - a function to retrieve raster data for a given year
  # year_extract - specifies whether to extract data for the current year ('n') or the previous year ('n_1')
  
  # Initialize an empty data frame to store the results
  spatial_units_pp <- data.frame()
  
  # Loop over each population in the list
  for (l in list_pop) {
    cat(l, round(match(l, list_pop) * 100 / length(list_pop), digits=1), "%", "\n")  # Print progress
    
    # Filter spatial units for the current population
    one_pop <- pop_space_units |>
      dplyr::filter(population == l)
    
    # Filter trend information for the current population
    erlob_pop <- erlob_trend |>
      dplyr::filter(population == l)
    
    # Determine the trend period based on the 'min' argument
    ifelse(min == 1992,
           trend_period <- as.numeric(seq(1992, erlob_pop$max)),
           trend_period <- as.numeric(seq(erlob_pop$min, erlob_pop$max)))
    
    # Loop over each year in the trend period
    for (y in trend_period) {
      cat("\n", y, "\n")
      
      
      if (year_extract == "n") {
        year <- y
        
        ifelse(year != 2019, 
               raster <- RASTER(year),  # Retrieve raster data for the current year,
               next )  # Skip the year 1991 as it's outside the valid range
        
        # Transform spatial units to match the raster CRS and add population identifier
        d_sf <- one_pop |>
          sf::st_transform(crs = crs(raster)) |>
          dplyr::mutate(population = l)
        
        # Extract mean values from the raster data
        mean_su <- data.frame(mean_var = exactextractr::exact_extract(x = raster, 
                                                                      y = d_sf, 
                                                                      fun = "mean",
                                                                      progress = FALSE))
        # Calculate the mean of the extracted values
        pop_mean <- data.frame(mean_w_var = mean(mean_su$mean_var, na.rm = TRUE))
      }
      
      if (year_extract == "n_1") {
        year <- y - 1
        
        if (year == 1991) { next }  # Skip the year 1991 as it's outside the valid range
        
        raster <- RASTER(year)  # Retrieve raster data for the previous year
        
        # Transform spatial units to match the raster CRS and add population identifier
        d_sf <- one_pop |>
          sf::st_transform(crs = crs(raster)) |>
          dplyr::mutate(population = l)
        
        # Extract mean values from the raster data
        mean_su <- data.frame(mean_var = exactextractr::exact_extract(x = raster, 
                                                                      y = d_sf, 
                                                                      fun = "mean",
                                                                      progress = FALSE))
        
        # Include the day presence weight for weighted mean calculation
        mean_su$day_presence_w <- d_sf$day_presence_w
        
        # Calculate the mean and weighted mean of the extracted values
        pop_mean <- data.frame(mean_var = mean(mean_su$mean_var, na.rm = TRUE),
                               mean_w_var = weighted.mean(mean_su$mean_var, mean_su$day_presence_w, na.rm = TRUE))
      }
      
      # Add population and year information to the results
      pop_mean <- pop_mean |>
        dplyr::mutate(population = l, year = year) |>
        dplyr::select(population, year, mean_w_var)
      
      # Append the results to the main data frame
      spatial_units_pp <- rbind(spatial_units_pp, pop_mean)
    }
    
    # Arrange the results by year and format the numeric values
    spatial_units_pp <- spatial_units_pp |>
      dplyr::arrange(year) |>
      dplyr::mutate(mean_w_var = round(mean_w_var, digits = 8)) |>
      dplyr::mutate(year = as.numeric(year))
  }
  
  # Return the final data frame with weighted mean values per year for each population
  return(spatial_units_pp)
}


#' -------------------------------------------------------------
#' Function to create a LINESTRING from individual track points
#' 
make_line <- function(one_track) {
  # Extract coordinates and create a data frame without geometry
  df <- one_track |>
    dplyr::mutate(x = sf::st_coordinates(.)[, 1],
                  y = sf::st_coordinates(.)[, 2]) |>
    sf::st_drop_geometry()
  
  # Order data frame by date-time
  df <- df[order(df$dt),]
  
  # Convert to an sf object, group by f_bio_yr, and create a LINESTRING
  df_lines <- df |>
    sf::st_as_sf(coords = c("x", "y"), agr = "constant") |>
    dplyr::group_by(f_bio_yr) |>
    dplyr::summarise(do_union = FALSE) |>
    sf::st_cast("LINESTRING")
  
  # Set coordinate reference system
  sf::st_crs(df_lines) <- "ESRI:54009"
  
  # Return the spatial data frame
  return(df_lines)
}

#' -------------------------------------------------------------
#' Function that calculates timing (in days) for each phenological period per track
#' 

timing <- function(data) {
  
  # Drop geometry and select relevant columns
  data_t <- data |>
    sf::st_drop_geometry() |>
    dplyr::select(sensor, species, id, population, f_bio_yr, period, dt, year, yday)
  
  # Calculate timing (min, med, max) and coverage for each period per individual
  df_timing <- data_t |>
    dplyr::group_by(period, f_bio_yr) |>
    dplyr::summarize(time = lubridate::time_length(interval(lubridate::ymd(min(dt)), lubridate::ymd(max(dt))), "day") + 1,
              coverage = (n() / time) * 100)
  
  # Add population name for each individual
  df_timing_2 <- dplyr::left_join(df_timing, data_t |>
                             dplyr::select(f_bio_yr, population) |>
                             dplyr::distinct(f_bio_yr, .keep_all = TRUE))
  
  # Group by population and summarize timing statistics
  df_timing_3 <- df_timing_2 |>
    dplyr::group_by(period, population) |>
    dplyr::summarize(min_day = min(time),
              med_day = median(time),
              max_day = max(time),
              mean_coverage = mean(coverage))
  
  # Reorganize data into long format for easier manipulation
  df_timing_longer <- df_timing_3 |>
    tidyr::pivot_longer(
      cols = c(min_day, med_day, max_day, mean_coverage),
      names_to = "score",
      values_to = "values"
    ) |>
    dplyr::mutate(period_score = paste(period, score, sep = "_"))
  
  # Create separate tables for each period and pivot wider
  aut_table <- df_timing_longer |>
    dplyr::filter(period == "aut_mig") |>
    tidyr::pivot_wider(
      names_from = "period_score",
      values_from = "values"
    ) |>
    dplyr::select(-period)
  
  wint_table <- df_timing_longer |>
    dplyr::filter(period == "winter") |>
    tidyr::pivot_wider(
      names_from = "period_score",
      values_from = "values"
    ) |>
    dplyr::select(-period)
  
  spr_table <- df_timing_longer |>
    dplyr::filter(period == "spr_mig") |>
    tidyr::pivot_wider(
      names_from = "period_score",
      values_from = "values"
    ) |>
    dplyr::select(-period)
  
  # Join tables for all periods into a single table
  table_join <- dplyr::left_join(aut_table, wint_table) |>
    dplyr::left_join(., spr_table)
  
  # Return the final table
  return(table_join)
}


extract_6month <- function(month,year){
  
  levels_m = c(1,2,3,4,5,6,7,8,9,10,11,12)
  labels_m = c("01","02","03","04","05","06","07","08","09","10","11","12")
  
  new <- list()
  
  for (i in seq(0,5)){
    
    m_minus <- ifelse(as.numeric(m) - i > 0, 
                      as.numeric(m) - i,
                      12 - abs(as.numeric(m)-i) )
    
    year_r <- ifelse(as.numeric(m) - i > 0, 
                     year,
                     year- 1)
    
    raster <- terra::rast(paste0("./data/climate/rainfall/cru_ts4_07_",
                                 as.character(year_r),
                                 "_",
                                 as.character(factor(m_minus,levels= levels_m,labels = labels_m)),
                                 "_pre.tif"))
    
    raster <- as(raster, "Raster")
    new[[i+1]] <- raster
    
  }
  
  r_stack <- raster::stack(new)
  
  sum_rain_6month <- sum(r_stack)
  
  return(sum_rain_6month)
  
}
