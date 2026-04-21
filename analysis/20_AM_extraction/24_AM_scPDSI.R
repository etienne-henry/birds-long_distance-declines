# 24. scPDSI ----

## a. Data processing ----
{
  data <- data_mig
  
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
  data$month[data$month == 10] <- "10"
  data$month[data$month == 11] <- "11"
  data$month[data$month == 12] <- "12"
  
  rm(data_mig)
  
}

## b. Start the extraction loop  ----

list_pop <- unique(data$population)

su_moll <- grids_4_moll

pop_year_month <- data.frame()

for (l in list_pop){ 
  
  #l = "Cir_gal_ESP"
  cat("\n",l, round(match(l,list_pop)*100/length(list_pop), digits=1),"%","\n")
  
  one_pop <- data |>
    dplyr::filter(population == l)
  
  erlob_pop <- erlob_trend_short |>
    dplyr::filter(population == l)
  
  trend_period <- as.numeric(seq(erlob_pop$min, erlob_pop$max))
  
  for (y in trend_period){
    
    #y = 2016
    
    list_r <- as.character(unique(one_pop$month))
    
    for (m in list_r){
      
      #m = "10"
      
      one_pop_month <- one_pop |>
        dplyr::filter(month == m)
      
      m <- unique(one_pop_month$month)
      
      # Extract value for year n-1 
      year_extract <- y - 1
      
      cat("\n",year_extract,"\n",m,"\n")
      
      # Get the spatial unit and weighted day of presence 
      spaceunits <- isolate_pop_space_units(one_pop_month, su_moll)
      
      #Import raster
      raster <- terra::rast(paste0("./data/climate/drought/scPDSI_cru_ts4_",
                                   paste0(year_extract,sep="-",m),
                                   ".tif"))
      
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

# Save 
write.csv(x = pop_year_month, file= "./processed_data/20_aut_mig/climate/scPDSI/21_pop_year_minmax_scPDSI.csv", row.names = F)

pop_year_month <- read.csv("./processed_data/20_aut_mig/climate/scPDSI/21_pop_year_minmax_scPDSI.csv")


pop_year_scPDSI <- pop_year_month |>
  dplyr::group_by(population, year) |>
  dplyr::summarise(mean_scPDSI = stats::weighted.mean(x= mean_w_scPDSI,w=day_month,na.rm = TRUE)) |>
  #dplyr::summarise(Q10_scPDSI = stats::weighted.mean(x= Q10_w_scPDSI,w=day_month,na.rm = TRUE)) |>
  dplyr::ungroup() |>
  dplyr::mutate(year = as.numeric(year))

## c. Extract drought intensity trends: lm(mean_scPDSI~year) ----

list_pop <- unique(pop_year_scPDSI$population)

pop_scPDSI <- data.frame()

for (l in list_pop){
  
  cat("\n",l, round(match(l,list_pop)*100/length(list_pop), digits=1),"%","\n")
  
  #l <- "Cir_gal_ESP"
  one_pop <- pop_year_scPDSI |>
    dplyr::filter(population == l) 
  
  model <- lm(formula = mean_scPDSI ~ year, data = one_pop )
  
  coef <- as.numeric(coef(summary(model))[,'Estimate'][2])
  
  pvalue <- as.numeric(coef(summary(model))[,'Pr(>|t|)'][1])
  
  df <- data.frame(population = l, 
                   coef_lm_scPDSI = coef, 
                   pvalue = pvalue)
  pop_scPDSI <- bind_rows(pop_scPDSI, df)
  
}

# Save data
write.csv(x = pop_scPDSI, file= "./processed_data/20_aut_mig/climate/scPDSI/22_AM_scPDSI_grid4_minmax_trends_lm.csv", row.names = F)

df <- left_join(erlob_trend_short, pop_scPDSI) |>
  dplyr::rename(var = coef_lm_scPDSI,
                trend = short_trend) |>
  dplyr::filter(population != "Emb_hor_BLR" & #2 pts
                  population != "Cor_gar_AUT" & #1 pts
                  population != "Cap_eur_FRA" & #5 pts
                  population != "Str_tur_FRA")# No starting pts


# Save plot
main_title <- "Mean annual scPDSI trends during fall migration"
y_axis <- "Coefficients from LR min-max"

fp <- file.path("./plots/20_aut_mig/climate/scPDSI/", paste0("AM_trends_scPDSI_minmax_lm.csv", ".png"))

p <- plot_boxplot(df, main_title, y_axis, test_y = -0.5,fp)
p