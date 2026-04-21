# 45. Rainfall ----

## a. Extract total precipitation per year within each spatial unit ----

pop_BD <- unique(BD_pop_space_units$population)

spatial_units_pp <- data.frame()

for (l in pop_BD){
  
  cat(l, round(match(l,pop_BD)*100/length(pop_BD), digits=1),"%")

  one_pop <- BD_pop_space_units |>
    dplyr::filter(population == l)
  
  erlob_pop <- erlob_trend |>
    dplyr::filter(population == l)
  
  # Select longest period for extracting predictor
  period_max <- max(as.numeric(erlob_pop$pecbms_max), as.numeric(erlob_pop$erlob_short_max))
  trend_period <- as.numeric(seq(1991, period_max))
  
  for (year in trend_period){
    
    cat("\n",year,"\n")
    
    # Rainfall raster
    raster <- terra::rast(paste0("data/00_raw_data/climate/rainfall/cru_ts4_07_",
                                 as.character(year),
                                 "_pre.tif"))
    
    d_sf <- one_pop |>
      sf::st_transform(crs = terra::crs(raster)) |>
      dplyr::mutate(population = l)
    
    mean_su <- data.frame(mean_pre = exactextractr::exact_extract(x = raster , 
                                                                  y = d_sf, 
                                                                  fun = "mean",
                                                                  progress = FALSE))
    
    
    pop_mean <- data.frame(mean_pre =mean_su$mean_pre)
    
    pop_mean <- pop_mean |>
      dplyr::mutate(population = l, year = year ) |>
      dplyr::select(population, year, mean_pre)
    
    spatial_units_pp <- rbind(spatial_units_pp,pop_mean)
  }
  
  spatial_units_pp <- spatial_units_pp |>
    dplyr::arrange(year) |>
    dplyr::mutate(mean_pre = round(mean_pre, digits = 8)) |>
    dplyr::mutate(year = as.numeric(year))
  
}

# Save intermediate data
write.csv(spatial_units_pp, "data/01_derived_data/40_breeding/climate/rainfall/41_BD_minmax_pop_year_rainfall.csv",row.names = F)
spatial_units_pp <- read.csv( "data/01_derived_data/40_breeding/climate/rainfall/41_BD_minmax_pop_year_rainfall.csv")

spatial_units_pp_minmax <- select_minmax_trend(
  list_pop = pop_BD,
  erlob_trend_df = erlob_trend,
  trend = "erlob_short",
  spatial_units_year_var = spatial_units_pp)


## b. Extract precipitation rate trends: lm(pre_med~year) ----

pop_rain <- data.frame()

for (l in pop_BD){
  
  cat("\n",l, round(match(l,pop_BD)*100/length(pop_BD), digits=1),"%","\n")
  
  one_pop <- spatial_units_pp_minmax |>
    dplyr::filter(population == l) 
  
  model <- lm(formula = mean_pre ~ year, data = one_pop )
  
  coef <- as.numeric(coef(summary(model))[,'Estimate'][2])
  
  pvalue <- as.numeric(coef(summary(model))[,'Pr(>|t|)'][1])
  
  df <- data.frame(population = l, 
                   coef_lm = coef, 
                   pvalue = pvalue)
  pop_rain <- dplyr::bind_rows(pop_rain, df)
  
}

# Save fina data
write.csv(pop_rain, "data/01_derived_data/40_breeding/climate/rainfall/42_BD_minmax_annualrainfall_trends.csv",row.names = F)

# c. Plot boxplot ----
pop_rain <- read.csv("data/01_derived_data/40_breeding/climate/rainfall/42_BD_minmax_annualrainfall_trends.csv")

df <- dplyr::left_join(erlob_trend, pop_rain) |>
  dplyr::rename(var = coef_lm,
                trend = short_trend)

# Save plot
main_title <- "Mean annual rainfall trends over BD grounds"
y_axis <- "Coefficients from LR min-max"

fp <- file.path("figures/breeding/climate/rainfall/", paste0("BD_trends_annualrainfall_minmax_lm.csv", ".png"))

p <- plot_boxplot(df, main_title, y_axis, test_y = -20,fp)
p
