#' This function counts the number of points (days of presence) within each hexagons for one population. 
#' To take into account spatial autocorrelation for individuals that have several tracks over the years, 
#' number of days of presence per hexagons is averaged.
#' This function take as entry:
#' - one population spatial points 
#' - hexagons 
#' Mollweid projection
#' This function returns:
#' - spatial hexagons with attributes = averaged day of presence 

isolate_pop_space_units <- function(one_pop_moll, spaceunits_moll) {
  
  #one_pop_moll <- one_pop
  #spaceunits_moll <- su_moll
  
  ind_list <- unique(one_pop_moll$id)
  
  # create empty df
  d_sf <- data.frame()
  
  for (i in ind_list ){
    
    #i = "a80421"
    #cat("\n",i,"\n")
    
    one_pop_id <- one_pop_moll %>%
      dplyr::filter(id == i)
    
    # To take into account spatial correlation resulting from same ind over multiple year, we weighted the day of presence by the number of cycle (year)
    nb_year <- length(unique(one_pop_id$f_bio_yr))
    
    # Reset spaceunits 
    spaceunits <- spaceunits_moll
    
    # St intersects to get number of day
    spaceunits$day_presence <- lengths(st_intersects(spaceunits, one_pop_id))
    
    spaceunits <- spaceunits %>%
      dplyr::filter(day_presence > 0) %>%
      dplyr::mutate(day_presence_w = as.numeric(day_presence /nb_year ),) %>%
      dplyr::select(-day_presence)
    
    d_sf <- rbind(d_sf,spaceunits) %>%
      dplyr::group_by(seqnum) %>% 
      dplyr::summarise(day_presence_w = sum(day_presence_w))
    
  }
  
  return(d_sf)
}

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
    
    one_pop <- pop_space_units %>%
      dplyr::filter(population == l)
    
    raster <- RASTER(year)
    
    d_sf <- one_pop %>%
      st_transform(crs = crs(raster)) %>%
      dplyr::mutate(population = l)
    
    mean_su <- data.frame(mean_var = exactextractr::exact_extract(x = raster , 
                                                                  y = d_sf, 
                                                                  fun = "mean",
                                                                  progress = FALSE))
    
    mean_su$day_presence_w <- d_sf$day_presence_w
    
    pop_mean <- data.frame(mean_var = mean(mean_su$mean_var, na.rm= TRUE),
                           mean_w_var = weighted.mean(mean_su$mean_var, mean_su$day_presence_w, na.rm = TRUE)) 
    
    pop_mean <- pop_mean %>%
      dplyr::mutate(population = l) %>%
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
    one_pop <- pop_space_units %>%
      dplyr::filter(population == l)
    
    # Filter trend information for the current population
    erlob_pop <- erlob_trend %>%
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
        d_sf <- one_pop %>%
          st_transform(crs = crs(raster)) %>%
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
        d_sf <- one_pop %>%
          st_transform(crs = crs(raster)) %>%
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
      pop_mean <- pop_mean %>%
        dplyr::mutate(population = l, year = year) %>%
        dplyr::select(population, year, mean_w_var)
      
      # Append the results to the main data frame
      spatial_units_pp <- rbind(spatial_units_pp, pop_mean)
    }
    
    # Arrange the results by year and format the numeric values
    spatial_units_pp <- spatial_units_pp %>%
      dplyr::arrange(year) %>%
      dplyr::mutate(mean_w_var = round(mean_w_var, digits = 8)) %>%
      dplyr::mutate(year = as.numeric(year))
  }
  
  # Return the final data frame with weighted mean values per year for each population
  return(spatial_units_pp)
}

select_minmax <- function(list_pop,erlob_trend,spatial_units_year_var){
  spatial_units_minmax <- data.frame()
  
  for (l in list_pop){
    
    erlob_pop <- erlob_trend %>%
      dplyr::filter(population == l)
    
    # Determine the trend period based on the 'min' argument
    trend_period <- as.numeric(seq(erlob_pop$min, erlob_pop$max))
    
    one_pop_minmax <- spatial_units_year_var %>%
      dplyr::filter(population == l & year %in% trend_period) 
    
    spatial_units_minmax <- bind_rows(spatial_units_minmax,one_pop_minmax)
    
  }
  
  return(spatial_units_minmax)
  
  
}


# Boxplot variable all population ----

#' This function is useful for visualizing and statistically comparing the distributions of 
#' a variable (var) across different trend categories in a dataset.

plot_boxplot <- function(df, main_title, y_axis, test_y, fp) {
  # This function creates a boxplot for the data frame `df` and saves it as a PNG file.
  # Arguments:
  # df - the data frame containing the data
  # main_title - the main title of the plot
  # y_axis - label for the y-axis
  # test_y - y position for the ANOVA test label
  # fp - file path where the plot will be saved
  
  # Load necessary libraries
  library(dplyr)
  library(ggplot2)
  library(rstatix)
  library(ggpubr)
  library(EnvStats)
  
  # Filter out rows where 'var' column has NA values
  df <- df %>% dplyr::filter(!is.na(var))
  
  # Get the number of rows in the filtered data frame
  n <- nrow(df)
  
  # Define pairwise comparisons for statistical testing
  my_comparisons <- list(
    c("Increasing", "Stable"),
    c("Stable", "Decreasing"),
    c("Increasing", "Decreasing")
  )
  
  # Perform t-tests grouped by the 'trend' variable
  stat.test <- df %>%
    dplyr::group_by(trend) %>%
    rstatix::t_test(var ~ 1) %>%
    rstatix::adjust_pvalue() %>%
    rstatix::add_significance("p.adj") %>%
    rstatix::add_xy_position(x = "trend")
  
  # Create the boxplot
  p <- ggplot(df, aes(x = trend, y = var)) +
    geom_hline(yintercept = 0, linetype = 3, color = "grey20") +  # Add a horizontal line at y = 0
    geom_boxplot(aes(fill = factor(trend))) +  # Create the boxplot with color fill based on 'trend'
    labs(
      title = paste0(main_title, " (N= ", as.character(n), ")"),  # Main title with sample size
      x = "",  # No label for x-axis
      y = y_axis  # Label for y-axis
    ) +
    scale_fill_manual(values = c("#1a9641", "#a6d96a", "#f4a582", "#ca0020", "#999999")) +  # Custom colors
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
      label.x = 2.8, 
      label.y = test_y
    ) +  # Add ANOVA results
    ggpubr::stat_pvalue_manual(stat.test, x = "trend", label = "p.adj.signif") +  # Add adjusted p-values
    EnvStats::stat_n_text()  # Add sample size text
  
  # Save the plot as a PNG file
  ggsave(plot = p, filename = fp, device = "png")
  
  # Return the plot object
  return(p)
}



#' -------------------------------------------------------------
#' Function to create a LINESTRING from individual track points
#' 
make_line <- function(one_track) {
  # Extract coordinates and create a data frame without geometry
  df <- one_track %>%
    dplyr::mutate(x = sf::st_coordinates(.)[, 1],
                  y = sf::st_coordinates(.)[, 2]) %>%
    st_drop_geometry()
  
  # Order data frame by date-time
  df <- df[order(df$dt),]
  
  # Convert to an sf object, group by f_bio_yr, and create a LINESTRING
  df_lines <- df %>%
    st_as_sf(coords = c("x", "y"), agr = "constant") %>%
    group_by(f_bio_yr) %>%
    summarise(do_union = FALSE) %>%
    st_cast("LINESTRING")
  
  # Set coordinate reference system
  st_crs(df_lines) <- "ESRI:54009"
  
  # Return the spatial data frame
  return(df_lines)
}

#' -------------------------------------------------------------
#' Function that calculates timing (in days) for each phenological period per track
#' 

timing <- function(data) {
  
  # Drop geometry and select relevant columns
  data_t <- data %>%
    sf::st_drop_geometry() %>%
    dplyr::select(sensor, species, id, population, f_bio_yr, period, dt, year, yday)
  
  # Calculate timing (min, med, max) and coverage for each period per individual
  df_timing <- data_t %>%
    group_by(period, f_bio_yr) %>%
    summarize(time = lubridate::time_length(interval(lubridate::ymd(min(dt)), lubridate::ymd(max(dt))), "day") + 1,
              coverage = (n() / time) * 100)
  
  # Add population name for each individual
  df_timing_2 <- left_join(df_timing, data_t %>%
                             dplyr::select(f_bio_yr, population) %>%
                             distinct(f_bio_yr, .keep_all = TRUE))
  
  # Group by population and summarize timing statistics
  df_timing_3 <- df_timing_2 %>%
    group_by(period, population) %>%
    summarize(min_day = min(time),
              med_day = median(time),
              max_day = max(time),
              mean_coverage = mean(coverage))
  
  # Reorganize data into long format for easier manipulation
  df_timing_longer <- df_timing_3 %>%
    tidyr::pivot_longer(
      cols = c(min_day, med_day, max_day, mean_coverage),
      names_to = "score",
      values_to = "values"
    ) %>%
    dplyr::mutate(period_score = paste(period, score, sep = "_"))
  
  # Create separate tables for each period and pivot wider
  aut_table <- df_timing_longer %>%
    dplyr::filter(period == "aut_mig") %>%
    tidyr::pivot_wider(
      names_from = "period_score",
      values_from = "values"
    ) %>%
    dplyr::select(-period)
  
  wint_table <- df_timing_longer %>%
    dplyr::filter(period == "winter") %>%
    tidyr::pivot_wider(
      names_from = "period_score",
      values_from = "values"
    ) %>%
    dplyr::select(-period)
  
  spr_table <- df_timing_longer %>%
    dplyr::filter(period == "spr_mig") %>%
    tidyr::pivot_wider(
      names_from = "period_score",
      values_from = "values"
    ) %>%
    dplyr::select(-period)
  
  # Join tables for all periods into a single table
  table_join <- left_join(aut_table, wint_table) %>%
    left_join(., spr_table)
  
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
