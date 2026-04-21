# 46. scPDSI ----

## a. Start the extraction loop  ----

pop_BD <- unique(BD_pop_space_units$population)

pop_year_month <- data.frame()

for (l in pop_BD){ 
  
  cat("\n",l, round(match(l,pop_BD)*100/length(pop_BD), digits=1),"%","\n")
  
  one_pop <- BD_pop_space_units |>
    dplyr::filter(population == l)
  
  erlob_pop <- erlob_trend |>
    dplyr::filter(population == l)
  
  # Select longest period for extracting predictor
  period_max <- max(as.numeric(erlob_pop$pecbms_max), as.numeric(erlob_pop$erlob_short_max),na.rm =T)
  trend_period <- as.numeric(seq(1991, period_max))
 
  for (y in trend_period){
    
    for (m in BD_months){
      
      cat("\n",y,"\n",m,"\n")
      
      #Import raster
      raster <- terra::rast(paste0("data/00_raw_data/climate/drought/scPDSI_cru_ts4_",
                                   paste0(y,sep="-",m),
                                   ".tif"))
      
      one_pop <- one_pop |>
        sf::st_transform(terra::crs(raster))
      
      one_pop[c("mean_scPDSI")] <- exactextractr::exact_extract(x = raster,
                                                                y = one_pop,
                                                                fun = c('mean'),
                                                                progress = FALSE)
      
      df <- data.frame(population = l) |>
        dplyr::mutate(year = y,
                      month = m,
                      mean_scPDSI = one_pop$mean_scPDSI )
      
      pop_year_month <- rbind(pop_year_month,df)
    }
  }
}
print( Sys.time() - start )

# Save intermediate data
write.csv(x = pop_year_month, file= "data/01_derived_data/40_breeding/climate/drought/41_BD_1991max_pop_year_month_scPDSI.csv", row.names = F)
pop_year_month <- read.csv(file= "data/01_derived_data/40_breeding/climate/drought/41_BD_1991max_pop_year_month_scPDSI.csv")

pop_year_scPDSI <- pop_year_month |>
  dplyr::group_by(population, year) |>
  dplyr::summarise(mean_scPDSI = mean(x= mean_scPDSI,na.rm = TRUE)) |>
  dplyr::ungroup() |>
  dplyr::mutate(year = as.numeric(year))

# Save intermediate data
write.csv(x = pop_year_scPDSI, file= "data/01_derived_data/40_breeding/climate/drought/42_BD_1991max_pop_year_scPDSI.csv", row.names = F)

## b. Extract drought intensity trends: lm(mean_scPDSI~year) ----

scpdsi_minmax <- select_minmax_trend(
  list_pop = pop_BD,
  erlob_trend_df = erlob_trend,
  trend = "erlob_short",
  spatial_units_year_var = pop_year_scPDSI)

pop_scPDSI <- data.frame()

for (l in pop_BD){
  
  cat("\n",l, round(match(l,pop_BD)*100/length(pop_BD), digits=1),"%","\n")
  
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
write.csv(x = pop_scPDSI, file= "data/01_derived_data/40_breeding/climate/drought/43_BD_minmax_trends_scPDSI.csv", row.names = F)

# d. Plot boxplot ----

df <- dplyr::left_join(erlob_trend, pop_scPDSI) |>
  dplyr::rename(var = coef_lm_scPDSI,
                trend = short_trend)

# Save plot
main_title <- "Mean annual scPDSI trends over BD grounds"
y_axis <- "Coefficients from LR min-max"

fp <- file.path("figures/40_breeding/climate/drought/", paste0("BD_trends_scPDSI_NB_minmax_lm.csv", ".png"))

p <- plot_boxplot(df, main_title, y_axis, test_y = -0.25,fp)
p
