# 47. Temperature ----

pop_BD <- unique(BD_pop_space_units$population)

pop_year_month <- data.frame()

start <- Sys.time()

for (l in pop_BD){ 
  
  #l = "Cic_cic_PRT"
  cat("\n",l, round(match(l,pop_BD)*100/length(pop_BD), digits=1),"%","\n")
  
  one_pop <- BD_pop_space_units |>
    dplyr::filter(population == l)
  
  erlob_pop <- erlob_trend |>
    dplyr::filter(population == l)
  
  # Select longest period for extracting predictor
  period_max <- max(as.numeric(erlob_pop$pecbms_max), as.numeric(erlob_pop$erlob_short_max), na.rm = T)
  trend_period <- as.numeric(seq(1991, period_max))
  
  for (y in trend_period){
    
    cat("\n", y, "\n")
    
    for (m in BD_months){
            
      #Import the corresponding raster
      # Import the raster corresponding to the specific year and month
      raster_path <- paste0("data/00_raw_data/climate/temperature/cru_ts4_07_", as.character(y), "_", m, "_tmp.tif")
      
      raster_data <- tryCatch({
        raster <- terra::rast(raster_path)
        
        # Transform spatial units to match the raster's CRS
        spaceunits <- sf::st_transform(spaceunits, crs = terra::crs(raster))
        
        # Extract mean NDVI values within each spatial unit
        spaceunits[c("mean_su", "q10_su", "q90_su")] <- 
          exactextractr::exact_extract(
            x = raster, 
            y = spaceunits, 
            fun = function(values, coverage_fraction) {
              # optional: weight by coverage_fraction if needed
              c(mean = mean(values, na.rm = TRUE),
                q10  = quantile(values, probs = 0.1, na.rm = TRUE),
                q90  = quantile(values, probs = 0.9, na.rm = TRUE))
            },
            progress = FALSE)

        mean_tmp <- spaceunits$mean_su
        q10_tmp <- spaceunits$q10_su
        q90_tmp <- spaceunits$q90_su

        # Create data frame with results for current population, year, and month
        raster_data <- data.frame(
          mean_tmp = mean_tmp,
          q10_tmp = q10_tmp,
          q90_tmp = q90_tmp,
          population = l,
          year = y,
          month = m)
        
      }, error = function(e) {
        # If error, return NA for this month and year
        raster_data <- data.frame(
          mean_tmp = NA,
          q10_tmp = NA,
          q90_tmp = NA, 
          population = l, 
          year = y, 
          month = m)
      })
      pop_year_month <- rbind(pop_year_month,raster_data)
    }
  }
}
print( Sys.time() - start)
# 12 min

pop_year_month <- pop_year_month |>
  dplyr::filter(!is.na(mean_tmp)) |>
  dplyr::mutate(year = as.integer(year))


# Save intermediate data
write.csv(x = pop_year_month, file= "data/01_derived_data/40_breeding/climate/temperature/41_BD_1991nmax_pop_year_month_tmp.csv", row.names = F)
pop_year_month <- read.csv("data/01_derived_data/40_breeding/climate/temperature/41_BD_1991max_pop_year_month_tmp.csv")

pop_year_tmp <- pop_year_month |>
  sf::st_drop_geometry() |>
  dplyr::group_by(population, year) |>
  dplyr::summarise(
    mean_tmp = mean(x= mean_tmp, na.rm = TRUE), 
    med_tmp = median(x= mean_tmp, na.rm = TRUE),
    med_q10 = median(x= q10_tmp, na.rm = TRUE),
    med_q90 = median(x= q90_tmp, na.rm = TRUE)) |>
  dplyr::ungroup() |>
  dplyr::mutate(year = as.numeric(year))

# Save intermediate data
write.csv(x = pop_year_tmp, file= "data/01_derived_data/40_breeding/climate/temperature/42_BD_1991max_pop_year_tmp.csv", row.names = F)

## c. Extract temperature rate trends: lm(mean_w_NDVI~year) ----

pop_year_tmp_minmax <- select_minmax_trend(
  list_pop = pop_BD,
  erlob_trend_df = erlob_trend,
  trend = "erlob_short",
  spatial_units_year_var = pop_year_tmp)

pop_tmp <- data.frame()

for (l in list_pop){
  
  cat("\n",l, round(match(l,list_pop)*100/length(list_pop), digits=1),"%","\n")
  
  #l <- "Mil_mig_SVK"
  one_pop <- pop_year_tmp |>
    dplyr::filter(population == l) 
  
  model_mean <- lm(formula = mean_tmp ~ as.numeric(year), data = one_pop )
  coef_mean <- as.numeric(coef(summary(model_mean))[,'Estimate'][2])
  pvalue_mean <- as.numeric(coef(summary(model_mean))[,'Pr(>|t|)'][1])
    
  model_q10 <- lm(formula = med_q10 ~ as.numeric(year), data = one_pop )
  coef_q10 <- as.numeric(coef(summary(model_q10))[,'Estimate'][2])
  pvalue_q10 <- as.numeric(coef(summary(model_q10))[,'Pr(>|t|)'][1])
    
  model_q90 <- lm(formula = med_q90 ~ as.numeric(year), data = one_pop )
  coef_q90 <- as.numeric(coef(summary(model_q90))[,'Estimate'][2])
  pvalue_q90 <- as.numeric(coef(summary(model_q90))[,'Pr(>|t|)'][1])
  
  df <- data.frame(population = l, 
                   coef_lm_mean = coef_mean, 
                   pvalue_mean = pvalue_mean,
                   coef_lm_q10 = coef_q10, 
                   pvalue_q10 = pvalue_q10,
                   coef_lm_q90 = coef_q90, 
                   pvalue_q90 = pvalue_q90)
  
  pop_tmp <- dplyr::bind_rows(pop_tmp, df)
  
}

# Save final data
write.csv(x = pop_tmp, file= "data/01_derived_data/40_breeding/climate/temperature/43_BD_minmax_pop_tmp.csv", row.names = F)

# d. Plot boxplot ----

df <- dplyr::left_join(erlob_trend, pop_tmp) |>
  dplyr::rename(var = coef_lm_mean,
                trend = short_trend)

df2 <- dplyr::left_join(df, data) |>
  dplyr::mutate(trend = as.character(trend)) |>
  dplyr::filter(trend != "Unknown") |>
  dplyr::mutate(
    trend = dplyr::if_else(trend == "Decreasing", "0", "1"))

p <- plot_boxplot2(df = df2, "var", main_title, y_line = 0, limit_plot = 0.01)
p

# Save plot
main_title <- "Q90 annual temp trends over BD grounds"
y_axis <- "Coefficients from LR min-max"

fp <- file.path("figures/40_breeding/climate/temperature/", paste0("BD_trends_temp_NB_minmax_q90.csv", ".png"))

p <- plot_boxplot2(df = df2, "var", main_title, y_line = 0, limit_plot = 0.01)
p

p <- plot_boxplot(df2 |> dplyr::filter(group == "landbirds"), main_title, y_axis, test_y = 0.01,fp)
p

data_moll <-  sf::st_read(dsn="data/00_raw_data/tracking_data/ds_final_25MAY2022a.gpkg") |>
  sf::st_drop_geometry() |>
  dplyr::select(population = final_ds_id, group) 

data <- data_moll[!duplicated(data_moll$population), ]



