# 23. Rainfall ----

source("analysis/20_AM_extraction/23_AM_rainfall.R")

## a. Monthly rainfall ----

{
  levels_m = c(1,2,3,4,5,6,7,8,9,10,11,12)
  labels_m = c("01","02","03","04","05","06","07","08","09","10","11","12")
  
  data_AM <- data_moll |>
    dplyr::filter(!population %in% c("Pan_hal_ITA", "Cic_cic_KAL")) |>
    dplyr::filter(period == "aut_mig") |>
    dplyr::arrange(population) |>
    mutate(month = factor(lubridate::month(ymd(dt)),
                          levels = levels_m, 
                          labels = labels_m)) 
  
  
  data_AM_flt <- data_AM |>
    dplyr::filter(f_bio_yr !=  "data_001_Cir_gal_ESP.a80423_bioyr_2011_2012" | yday >= 275 ) |>
    dplyr::filter(population != "Mer_api_BGR" | month != "07") |> 
    dplyr::filter(population != "Mer_api_BGR" | month != "08")
  
}

### a. Start the loop ----

su_moll <- mig_pop_space_units |>
  dplyr::select(seqnum)

pop_year_month <- data.frame()

list_pop <- unique(data_AM_flt$population)

start <- Sys.time()

for (l in list_pop){ 

  cat("\n",l, round(match(l,list_pop)*100/length(list_pop), digits=1),"%","\n")
  
  one_pop <- data_AM_flt |>
    dplyr::filter(population == l)
  
  erlob_pop <- erlob_trend_short |>
    dplyr::filter(population == l)
  
  trend_period <- as.numeric(seq(erlob_pop$min, erlob_pop$max))
  
  list_m <- as.character(unique(one_pop$month))
  
  for (y in trend_period){
    
    #y <- 2007
    
    for (m in list_m){
      
      #m <- "08"
      
      one_pop_month <- one_pop |>
        dplyr::filter(month == m)

      # Extract value for fall migration year n-1 
      year_extract <- y - 1
      
      cat("\n",year_extract,"\n",m,"\n")
      
      if(st_crs(one_pop_month) != st_crs(su_moll)){
        one_pop_month <- one_pop_month |>
          sf::st_transform(crs(su_moll))
      }
      
      
      # Get the spatial unit and weighted day of presence 
      spaceunits <- isolate_pop_space_units(one_pop_month, su_moll)
      
      
      #' Import raster rainfall
      #' Source: 
      raster <- extract_6month(month = m, year = year_extract)
      
      spaceunits <- spaceunits |>
        sf::st_transform(crs(raster))
      
      spaceunits[c("mean_su")] <- exactextractr::exact_extract(x = raster, 
                                                               y = spaceunits, 
                                                               fun = "mean",
                                                               progress = FALSE)
      
      df <- data.frame(w_mean = weighted.mean(spaceunits$mean_su,
                                              spaceunits$day_presence_w,
                                              na.rm = TRUE)) |>
        dplyr::mutate(population = l,
                      year = y,
                      month = m,
                      day_hmonth = nrow(one_pop_month))
      
      pop_year_month <- rbind(pop_year_month,df)
    }
  }
}
print( Sys.time() - start )


# Save data

#write.csv(x = pop_year_month, file= "./processed_data/20_aut_mig/climate/rainfall/21_AM_6monthsrainfall_minmax_pop_month.csv", row.names = F)

pop_year_pre <- pop_year_month |>
  dplyr::group_by(population, year) |>
  dplyr::summarise(mean_w_pre = stats::weighted.mean(x= w_mean,
                                                     w=day_hmonth,
                                                     na.rm = TRUE)) |>
  dplyr::ungroup() |>
  dplyr::mutate(year = as.numeric(year))

write.csv(x = pop_year_pre, file= "./processed_data/20_aut_mig/climate/rainfall/22_AM_6monthsrainfall_minmax_pop_year.csv", row.names = F)
pop_year_pre <- read.csv("./processed_data/20_aut_mig/climate/rainfall/22_AM_6monthsrainfall_minmax_pop_year.csv")

### b. Extract precipitation rate trends: lm(pre_med~year) ----

list_pop <- unique(pop_year_pre$population)

pop_pre <- data.frame()

for (l in list_pop){
  
  cat("\n",l, round(match(l,list_pop)*100/length(list_pop), digits=1),"%","\n")

  one_pop <- pop_year_pre |>
    dplyr::filter(population == l) 
  
  model <- lm(formula = mean_w_pre ~ year, data = one_pop )
  
  coef <- as.numeric(coef(summary(model))[,'Estimate'][2])
  
  pvalue <- as.numeric(coef(summary(model))[,'Pr(>|t|)'][1])
  
  df <- data.frame(population = l, 
                   coef_lm = coef, 
                   pvalue = pvalue)
  pop_pre <- bind_rows(pop_pre, df)
  
}

write.csv(x = pop_pre, file= "./processed_data/20_aut_mig/climate/rainfall/23_AM_6monthsrainfall_minmax_grid4_trends_lm.csv", row.names = F)

# Save plot

df <- left_join(erlob_trend_short, pop_pre) |>
  dplyr::rename(var = coef_lm,
                trend = short_trend) |>
  dplyr::filter(population != "Emb_hor_BLR" & #2 pts
                  population != "Cor_gar_AUT" & #1 pts
                  population != "Cap_eur_FRA" & #5 pts
                  population != "Str_tur_FRA")# No starting pts

main_title <- "Mean rainfall trends 6months before fall migration"
y_axis <- "Coefficients from LR min-max"

fp <- file.path("./plots/20_aut_mig/climate/rainfall/", paste0("AM_trends_6monthsrainfall_minmax_lm", ".png"))

p <- plot_boxplot(df, main_title, y_axis, test_y = -2.5,fp)
p

## a. Annual rainfall ----


{
  data_aut <- data_mig |>
    dplyr::mutate(month = lubridate::month(ymd(dt))) 
  
  data_aut$month[data_aut$month == 1] <- "01"
  data_aut$month[data_aut$month == 2] <- "02"
  data_aut$month[data_aut$month == 3] <- "03"
  data_aut$month[data_aut$month == 4] <- "04"
  data_aut$month[data_aut$month == 5] <- "05"
  data_aut$month[data_aut$month == 6] <- "06"
  data_aut$month[data_aut$month == 7] <- "07"
  data_aut$month[data_aut$month == 8] <- "08"
  data_aut$month[data_aut$month == 9] <- "09"
  
}

### a. Start the loop ----

su_moll <- grids_4_moll

if(st_crs(data_aut) != st_crs(su_moll)){
  data_aut <- data_aut |>
    sf::st_transform(crs(su_moll))
}

pop_year <- data.frame()

list_pop <- unique(data_aut$population)

start <- Sys.time()

for (l in list_pop){ 
  
  cat("\n",l, round(match(l,list_pop)*100/length(list_pop), digits=1),"%","\n")
  
  one_pop <- data_aut |>
    dplyr::filter(population == l)
  
  erlob_pop <- erlob_trend_short |>
    dplyr::filter(population == l)
  
  trend_period <- as.numeric(seq(erlob_pop$min, erlob_pop$max))
  
  list_m <- as.character(unique(one_pop$month))
  
  for (y in trend_period){
    
    
    # Extract value for fall migration year n-1 
    year_extract <- y - 1
    
    cat("\n",year_extract,"\n")
    
    
    # Get the spatial unit and weighted day of presence 
    spaceunits <- isolate_pop_space_units(one_pop, su_moll)
    
    
    #' Import raster rainfall
    #' Source: 
    raster <- terra::rast(paste0("./data/climate/rainfall/cru_ts4_07_",
                                 as.character(year_extract),
                                 "_pre.tif"))
    
    
    spaceunits <- spaceunits |>
      sf::st_transform(crs(raster))
    
    spaceunits[c("mean_su")] <- exactextractr::exact_extract(x = raster, 
                                                             y = spaceunits, 
                                                             fun = "mean",
                                                             progress = FALSE)
    
    df <- data.frame(w_mean = weighted.mean(spaceunits$mean_su,
                                            spaceunits$day_presence_w,
                                            na.rm = TRUE)) |>
      dplyr::mutate(population = l,
                    year = y)
    
    pop_year <- rbind(pop_year,df)
  }
}
print( Sys.time() - start )
# 12,7 h

# Save data
write.csv(x = pop_year, file= "./processed_data/20_aut_mig/climate/rainfall/21_AM_rainfall_minmax_annualrainfall_.csv", row.names = F)

pop_year <- read.csv("./processed_data/20_aut_mig/climate/rainfall/climate/21_AM_rainfall_minmax_annualrainfall_.csv")

## c. Extract precipitation rate trends: lm(pre_med~year) ----

list_pop <- unique(pop_year$population)

pop_pre <- data.frame()

for (l in list_pop){
  
  cat("\n",l, round(match(l,list_pop)*100/length(list_pop), digits=1),"%","\n")
  
  one_pop <- pop_year |>
    dplyr::filter(population == l) 
  
  model <- lm(formula = w_mean ~ year, data = one_pop )
  
  coef <- as.numeric(coef(summary(model))[,'Estimate'][2])
  
  pvalue <- as.numeric(coef(summary(model))[,'Pr(>|t|)'][1])
  
  df <- data.frame(population = l, 
                   coef_lm = coef, 
                   pvalue = pvalue)
  pop_pre <- bind_rows(pop_pre, df)
  
}

write.csv(x = pop_pre, file= "./processed_data/20_aut_mig/climate/rainfall/23_AM_rainfall_minmax_annualrainfall_grid4_trends_lm.csv", row.names = F)

# Save plot

df <- left_join(erlob_trend_short, pop_pre) |>
  dplyr::rename(var = coef_lm,
                trend = short_trend) |>
  dplyr::filter(population != "Emb_hor_BLR" & #2 pts
                  population != "Cor_gar_AUT" & #1 pts
                  population != "Cap_eur_FRA" & #5 pts
                  population != "Str_tur_FRA")# No starting pts

main_title <- "Mean annual rainfall trends during fall migration"
y_axis <- "Coefficients from LR min-max"

fp <- file.path("./plots/20_aut_mig/climate/rainfall/", paste0("AM_trends_annualrainfall_minmax_lm", ".png"))

p <- plot_boxplot(df, main_title, y_axis, test_y = -2.5,fp)
p
