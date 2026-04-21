# 33. Rainfall ----

## a. Monthly rainfall ----

{

  data <- data_mig |>
    # No trends for Italian osprey and Kaliningrad white storks 
    dplyr::filter(population != "Pan_hal_ITA" & population != "Cic_cic_KAL")
  
  data <- data |>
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
  
  
}


pop_year_month <- data.frame()

list_pop <- unique(data$population)

start <- Sys.time()

for (l in list_pop){

  cat("\n",l, round(match(l,list_pop)*100/length(list_pop), digits=1),"%","\n")

  one_pop <- data |>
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

      cat("\n",y,"\n",m,"\n")

      if(st_crs(one_pop_month) != st_crs(su_moll)){
        one_pop_month <- one_pop_month |>
          sf::st_transform(crs(su_moll))
      }


      # Get the spatial unit and weighted day of presence
      spaceunits <- isolate_pop_space_units(one_pop_month, su_moll)


      #' Import raster rainfall
      #' Source:
      raster <- extract_6month(month = m, year = y)
      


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
# 12,7 

write.csv(x = pop_year_month, file= "./processed_data/spr_mig/climate/rainfall/21_SM_6monthrainfall_minmax_pop_month.csv", row.names = F)

pop_year_pre <- pop_year_month |>
  dplyr::group_by(population, year) |>
  dplyr::summarise(mean_w_pre = stats::weighted.mean(x= w_mean,
                                                     w=day_hmonth,
                                                     na.rm = TRUE)) |>
  dplyr::ungroup() |>
  dplyr::mutate(year = as.numeric(year))

write.csv(x = pop_year_pre, file= "./processed_data/spr_mig/climate/rainfall/22_SM_6monthrainfall_minmax_pop_year.csv", row.names = F)
pop_year_pre <- read.csv("./processed_data/spr_mig/climate/rainfall/22_SM_6monthrainfall_minmax_pop_year.csv")

## c. Extract precipitation rate trends: lm(pre_med~year) ----

list_pop <- unique(pop_year_pre$population)

pop_year_pre <- select_minmax(list_pop,erlob_trend_short,pop_year_pre)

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

write.csv(x = pop_pre, file= "./processed_data/spr_mig/climate/rainfall/23_SM_6monthrainfall_minmax_grid4_trends_lm.csv", row.names = F)

# Save plot

df <- left_join(erlob_trend_short, pop_pre) |>
  dplyr::rename(var = coef_lm,
                trend = short_trend)

main_title <- "Mean 6 month rainfall trends during spring migration"
y_axis <- "Coefficients from LR min-max"

fp <- file.path("./plots/spr_mig/climate/rainfall/", paste0("SM_trends_6monthrainfall_minmax_lm", ".png"))

p <- plot_boxplot(df, main_title, y_axis, test_y = -4,fp)
p


## b. Annual rainfall ----

su_moll <- mig_pop_space_units |>
  dplyr::select(seqnum)

if(st_crs(data) != st_crs(su_moll)){
  one_pop <- one_pop |>
    sf::st_transform(crs(su_moll))
}

pop_year <- data.frame()

list_pop <- unique(data$population)

start <- Sys.time()

for (l in list_pop){ 
  
  cat("\n",l, round(match(l,list_pop)*100/length(list_pop), digits=1),"%","\n")
  
  one_pop <- data |>
    dplyr::filter(population == l)
  
  erlob_pop <- erlob_trend_short |>
    dplyr::filter(population == l)
  
  trend_period <- as.numeric(seq(erlob_pop$min, erlob_pop$max))
  
  list_m <- as.character(unique(one_pop$month))
  
  for (y in trend_period){
  
    cat("\n",y,"\n")

    # Get the spatial unit and weighted day of presence 
    spaceunits <- isolate_pop_space_units(one_pop, su_moll)
    
    
    #' Import raster rainfall
    #' Source: 
    #' 
    
    raster <- extract_6month(month = m, year = as.character(y))

    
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
# Save data

write.csv(x = pop_year, file= "./processed_data/spr_mig/climate/rainfall/21_SM_rainfall_minmax_annualrainfall_.csv", row.names = F)


### c. Extract precipitation rate trends: lm(pre_med~year) ----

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

write.csv(x = pop_pre, file= "./processed_data/spr_mig/climate/rainfall/23_SM_rainfall_minmax_annualrainfall_grid4_trends_lm.csv", row.names = F)

# Save plot

df <- left_join(erlob_trend_short, pop_pre) |>
  dplyr::rename(var = coef_lm,
                trend = short_trend)

main_title <- "Mean rainfall trends during spring migration"
y_axis <- "Coefficients from LR min-max"

fp <- file.path("./plots/spr_mig/climate/rainfall/", paste0("SM_trends_annualrainfall_minmax_lm", ".png"))

p <- plot_boxplot(df, main_title, y_axis, test_y = -10,fp)
p