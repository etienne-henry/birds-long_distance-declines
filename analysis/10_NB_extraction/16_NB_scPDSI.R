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
    dplyr::filter(population == p)
  
  # Select longest period for extracting predictor
  period_min <- min(as.numeric(erlob_pop$pecbms_min), as.numeric(erlob_pop$erlob_short_min), na.rm =T)
  period_max <- max(as.numeric(erlob_pop$pecbms_max), as.numeric(erlob_pop$erlob_short_max), na.rm =T)
  trend_period <- as.numeric(seq(period_min, period_max))
  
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
      raster <- terra::rast(paste0("data/00_raw_data/climate/drought/scPDSI_cru_ts4_",paste0(year_extract,sep="-",m),".tif"))
      
      spaceunits <- spaceunits |>
        sf::st_transform(crs(raster))
      
      spaceunits[c("mean_scPDSI","Q10_scPDSI")] <- exactextractr::exact_extract(x = raster,
                                                                                y = spaceunits, 
                                                                                fun = c('mean', 'quantile'),
                                                                                quantiles = c(0.10),
                                                                                progress = FALSE)
      
      df <- data.frame(population = l) |>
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

# Save intermediate data 
write.csv(x = pop_year_month, file= "data/01_derived_data/10_winter/climate/drought/11_NB_minmax_pop_year_month_scPDSI.csv", row.names = F)
pop_year_month <- read.csv(file= "data/01_derived_data/10_winter/climate/drought/11_NB_minmax_pop_year_month_scPDSI.csv")

pop_year_scPDSI <- pop_year_month |>
  dplyr::group_by(population, year) |>
  dplyr::summarise(mean_scPDSI = stats::weighted.mean(x= mean_w_scPDSI,w=day_month,na.rm = TRUE)) |>
  #dplyr::summarise(Q10_scPDSI = stats::weighted.mean(x= Q10_w_scPDSI,w=day_month,na.rm = TRUE)) |>
  dplyr::ungroup() |>
  dplyr::mutate(year = as.numeric(year))

# Save intermediate data
write.csv(x = pop_year_scPDSI, file= "data/01_derived_data/10_winter/climate/drought/12_NB_minmax_pop_year_scPDSI.csv", row.names = F)

## c. Extract drought intensity trends: lm(mean_scPDSI~year) ----

scpdsi_minmax <- select_minmax_trend(
  list_pop = pop_NB,
  erlob_trend_df = erlob_trend,
  trend = "erlob_short",
  spatial_units_year_var = pop_year_scPDSI)

pop_scPDSI <- data.frame()

for (l in pop_NB){
  
  cat("\n",l, round(match(l,pop_NB)*100/length(pop_NB), digits=1),"%","\n")

  one_pop <- scpdsi_minmax |>
    dplyr::filter(population == l) 
  
  model <- lm(formula = mean_scPDSI ~ year, data = one_pop )
  
  coef <- as.numeric(coef(summary(model))[,'Estimate'][2])
  
  pvalue <- as.numeric(coef(summary(model))[,'Pr(>|t|)'][1])
  
  df <- data.frame(population = l, 
                   coef_lm_scPDSI = coef, 
                   pvalue = pvalue)
  pop_scPDSI <- dplyr::bind_rows(pop_scPDSI, df)
  
}

# Save final data
write.csv(x = pop_scPDSI, file= "data/01_derived_data/10_winter/climate/drought/13_NB_minmax_trends_scPDSI.csv", row.names = F)

# d. Plot boxplot ----

df <- dplyr::left_join(erlob_trend, pop_scPDSI) |>
  dplyr::rename(var = coef_lm_scPDSI,
                trend = short_trend)

# Save plot
main_title <- "Mean annual scPDSI trends over NB grounds"
y_axis <- "Coefficients from LR min-max"

fp <- file.path("figures/10_winter/scPDSCI/", paste0("NB_trends_scPDSI_NB_minmax_lm.csv", ".png"))

p <- plot_boxplot(df, main_title, y_axis, test_y = -20,fp)
p
