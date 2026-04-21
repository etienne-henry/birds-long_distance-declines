# 16. scPDSI ----

## a. Data processing ----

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

# Import grid
su_moll <- grids_6_moll

# Parameters
year_n <- c("01","02","03","04","05","06")
year_n_1 <- c("07","08","09","10","11","12")

## b. Start the extraction loop  ----

pop_NB <- unique(data_NB_track$population)

pop_year_month <- data.frame()

for (l in pop_NB){ 
  
  cat("\n",l, round(match(l,pop_NB)*100/length(pop_NB), digits=1),"%","\n")
  
  one_pop <- data_NB_track |>
    dplyr::filter(population == l)

  # Filter erlob trend data for the current population
  erlob_pop <- erlob_trend |> 
    dplyr::filter(population == l)
  
  # Select longest period for extracting predictor
  period_max <- max(as.numeric(erlob_pop$pecbms_max), as.numeric(erlob_pop$erlob_short_max), na.rm =T)
  trend_period <- as.numeric(seq(1992, period_max))
  
  for (y in trend_period){
       
    list_r <- as.character(unique(one_pop$month))
    
    for (m in list_r){
      
      one_pop_month <- one_pop |>
        dplyr::filter(month == m)
      
      m <- unique(one_pop_month$month)
      
      # Extract value for year n-1 for beginning of wintering stay
      ifelse(m %in% year_n_1,
             year_extract <- y - 1,
             year_extract <- y)
      
      cat("\n",year_extract,"\n",m,"\n")
      
      # Get the spatial unit and weighted day of presence 
      spaceunits <- isolate_pop_space_units(one_pop_month, su_moll)
      
      #Import raster
      raster_path <- paste0("data/00_raw_data/climate/temperature/cru_ts4_07_", as.character(y), "_", m, "_tmp.tif")
      raster <- terra::rast(raster_path)
      
      spaceunits <- spaceunits |>
        sf::st_transform(terra::crs(raster))
      
      spaceunits[c("mean_su", "q10_su", "q90_su")] <- exactextractr::exact_extract(x = raster,
                                                                          y = spaceunits, 
                                                                          fun = c('mean', 'quantile'),
                                                                          quantiles = c(0.10, 0.90),
                                                                          progress = FALSE)


      df <- data.frame(population = l) |>
        dplyr::mutate(year = y,
                      month = m,
                      mean_w_temp = weighted.mean(spaceunits$mean_su,spaceunits$day_presence_w,na.rm = TRUE),
                      Q10_w_temp = weighted.mean(spaceunits$q10_su,spaceunits$day_presence_w,na.rm = TRUE),
                      Q90_w_temp = weighted.mean(spaceunits$q90_su,spaceunits$day_presence_w,na.rm = TRUE),  
                      day_month = nrow(one_pop_month) )
      
      pop_year_month <- rbind(pop_year_month,df)
    }
  }
}
print( Sys.time() - start )

pop_year_month <- pop_year_month |>
  dplyr::mutate(year = as.integer(year))


# Save intermediate data CHANGE NAME
write.csv(x = pop_year_month, file= "data/01_derived_data/10_winter/climate/temperature/11_NB_minmax_pop_year_month_temp.csv", row.names = F)
pop_year_month <- read.csv(file= "data/01_derived_data/10_winter/climate/temperature/11_NB_minmax_pop_year_month_temp.csv")

pop_year_temp <- pop_year_month |>
  dplyr::group_by(population, year) |>
  dplyr::summarise(mean_temp = stats::weighted.mean(x= mean_w_temp,w=day_month,na.rm = TRUE),
                   q10_temp = stats::weighted.mean(x= Q10_w_temp,w=day_month,na.rm = TRUE),
                   q90_temp = stats::weighted.mean(x= Q90_w_temp,w=day_month,na.rm = TRUE)) |>
  dplyr::ungroup() |>
  dplyr::mutate(year = as.numeric(year))

# Save intermediate data
write.csv(x = pop_year_temp, file= "data/01_derived_data/10_winter/climate/temperature/12_NB_minmax_pop_year_temp.csv", row.names = F)

## c. Extract temperature trends: lm(mean_temp~year) ----

temp_minmax <- select_minmax_trend(
  list_pop = pop_NB,
  erlob_trend_df = erlob_trend,
  trend = "erlob_short",
  spatial_units_year_var = pop_year_temp)

pop_temp <- data.frame()

for (l in pop_NB){
  
  cat("\n",l, round(match(l,pop_NB)*100/length(pop_NB), digits=1),"%","\n")

  one_pop <- temp_minmax |>
    dplyr::filter(population == l) 
  
  model_mean <- lm(formula = mean_temp ~ as.numeric(year), data = one_pop )
  coef_mean <- as.numeric(coef(summary(model_mean))[,'Estimate'][2])
  pvalue_mean <- as.numeric(coef(summary(model_mean))[,'Pr(>|t|)'][1])
    
  model_q10 <- lm(formula = q10_temp ~ as.numeric(year), data = one_pop )
  coef_q10 <- as.numeric(coef(summary(model_q10))[,'Estimate'][2])
  pvalue_q10 <- as.numeric(coef(summary(model_q10))[,'Pr(>|t|)'][1])
    
  model_q90 <- lm(formula = q90_temp ~ as.numeric(year), data = one_pop )
  coef_q90 <- as.numeric(coef(summary(model_q90))[,'Estimate'][2])
  pvalue_q90 <- as.numeric(coef(summary(model_q90))[,'Pr(>|t|)'][1])
  
  df <- data.frame(population = l, 
                   coef_lm_mean = coef_mean, 
                   pvalue_mean = pvalue_mean,
                   coef_lm_q10 = coef_q10, 
                   pvalue_q10 = pvalue_q10,
                   coef_lm_q90 = coef_q90, 
                   pvalue_q90 = pvalue_q90)
  
  pop_temp <- dplyr::bind_rows(pop_temp, df)
  
}

# Save final data
write.csv(x = pop_temp, file= "data/01_derived_data/10_winter/climate/temperature/13_NB_minmax_trends_temp.csv", row.names = F)

# d. Plot boxplot ----

df <- dplyr::left_join(erlob_trend, pop_temp) |>
  dplyr::rename(var = coef_lm_q10,
                trend = short_trend)

df2 <- dplyr::left_join(df, data) |>
  dplyr::mutate(trend = as.character(trend)) |>
  dplyr::filter(trend != "Unknown") |>
  dplyr::mutate(
    trend = dplyr::if_else(trend == "Decreasing", "0", "1"))

p <- plot_boxplot2(df = df2, "var", main_title, y_line = 0, limit_plot = 0.01)
p

# Save plot
main_title <- "Mean annual temp trends over NB grounds"
y_axis <- "Coefficients from LR min-max"

fp <- file.path("figures/10_winter/climate/temperature/", paste0("NB_trends_temp_NB_minmax_lm.csv", ".png"))

p <- plot_boxplot(df, main_title, y_axis, test_y = -0.05,fp)
p
