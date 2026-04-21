# 15. Rainfall ----

## a. Extract total precipitation per year within each spatial unit ----

pop_winter <- unique(winter_pop_space_units$population)

spatial_units_pp <- data.frame()

for (l in pop_winter){
  
  cat(l, round(match(l,pop_winter)*100/length(pop_winter), digits=1),"%")
    
  one_pop <- winter_pop_space_units |>
    dplyr::filter(population == l)
  
  erlob_pop <- erlob_trend |>
    dplyr::filter(population == l)
  
  # Select longest period for extracting predictor
  period_min <- min(as.numeric(erlob_pop$pecbms_min), as.numeric(erlob_pop$erlob_short_min), na.rm =T)
  period_max <- max(as.numeric(erlob_pop$pecbms_max), as.numeric(erlob_pop$erlob_short_max), na.rm =T)
  trend_period <- as.numeric(seq(period_min, period_max))
  
  for (year in trend_period){
    
    cat("\n",year,"\n")
    
    # bird census on breeding grounds year n depends on annual precipitation from the year n-1 
    year_extract <- year - 1
    
    # Rainfall raster
    raster <- terra::rast(paste0("data/00_raw_data/climate/rainfall/cru_ts4_07_",
                                 as.character(year_extract),
                                 "_pre.tif"))
    
    d_sf <- one_pop |>
      sf::st_transform(crs = crs(raster)) |>
      dplyr::mutate(population = l)
    
    mean_su <- data.frame(mean_pre = exactextractr::exact_extract(x = raster , 
                                                                  y = d_sf, 
                                                                  fun = "mean",
                                                                  progress = FALSE))
    
    mean_su$day_presence_w <- d_sf$day_presence_w
    
    pop_mean <- data.frame(mean_pre = mean(mean_su$mean_pre, na.rm= TRUE),
                           mean_w_pre = weighted.mean(mean_su$mean_pre, mean_su$day_presence_w, na.rm = TRUE)) 
    
    pop_mean <- pop_mean |>
      dplyr::mutate(population = l, year = year ) |>
      dplyr::select(population, year, mean_pre,mean_w_pre)
    
    spatial_units_pp <- rbind(spatial_units_pp,pop_mean)
  }
  
  spatial_units_pp <- spatial_units_pp |>
    dplyr::arrange(year) |>
    dplyr::mutate(mean_pre = round(mean_pre, digits = 8)) |>
    dplyr::mutate(mean_w_pre = round(mean_w_pre, digits = 8)) |>
    dplyr::mutate(year = as.numeric(year))
  
}

# Save intermediate data
write.csv(spatial_units_pp, "data/01_derived_data/10_winter/climate/rainfall/11_NB_minmax_year_annualrainfall.csv",row.names = F)
spatial_units_pp <- read.csv("data/01_derived_data/10_winter/climate/rainfall/11_NB_minmax_year_annualrainfall.csv")

## b. Extract precipitation rate trends: lm(pre_med~year) ----

pp_minmax <- select_minmax_trend(
  list_pop = pop_winter,
  erlob_trend_df = erlob_trend,
  trend = "erlob_short",
  spatial_units_year_var = spatial_units_pp)

pop_rain <- data.frame()

for (l in pop_winter){
  
  cat("\n",l, round(match(l,pop_winter)*100/length(pop_winter), digits=1),"%","\n")
  
  one_pop <- pp_minmax |>
    dplyr::filter(population == l) 
  
  model <- lm(formula = mean_w_pre ~ year, data = one_pop )
  
  coef <- as.numeric(coef(summary(model))[,'Estimate'][2])
  
  pvalue <- as.numeric(coef(summary(model))[,'Pr(>|t|)'][1])
  
  df <- data.frame(population = l, 
                   coef_lm = coef, 
                   pvalue = pvalue)
  pop_rain <- dplyr::bind_rows(pop_rain, df)
  
}

# Save final data
write.csv(pop_rain, "data/01_derived_data/10_winter/climate/rainfall/12_NB_minmax_annualrainfall_trends.csv",row.names = F)

# c. Plot boxplot ----
pop_rain <- read.csv("data/01_derived_data/10_winter/climate/rainfall/12_NB_minmax_annualrainfall_trends.csv")

df <- dplyr::left_join(erlob_trend, pop_rain) |>
  dplyr::rename(var = coef_lm,
                trend = short_trend)

# Save plot
main_title <- "Mean annual rainfall trends over NB grounds"
y_axis <- "Coefficients from LR min-max"

fp <- file.path("figures/10_winter/rainfall/", paste0("NB_trends_annualrainfall_minmax_lm.csv", ".png"))

p <- plot_boxplot(df, main_title, y_axis, test_y = -20,fp)
p
  