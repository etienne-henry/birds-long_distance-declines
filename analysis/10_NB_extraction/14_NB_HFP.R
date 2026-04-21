# 14. HFP ----

## a. Extract land cover fraction within each spatial unit ----

pop_winter <- unique(winter_pop_space_units$population)

spatial_units_hfp <- data.frame()

for (l in pop_winter){
  
  cat(l, round(match(l,pop_winter)*100/length(pop_winter), digits=1),"%")
   
  one_pop <- winter_pop_space_units |>
    dplyr::filter(population == l)
  
  erlob_pop <- erlob_trend |>
    dplyr::filter(population == l)
  
  # Select longest period for extracting predictor
  period_max <- max(as.numeric(erlob_pop$pecbms_max), as.numeric(erlob_pop$erlob_short_max), na.rm =T)
  trend_period <- as.character(seq(2000, period_max))
  
  for (year in trend_period){

    cat("\n",year,"\n")
    
    if (year == 2000) { next }
    
    year_extract <- as.numeric(year) - 1

    raster <- terra::rast(paste0("data/00_raw_data/human_footprint/hfp",
                                        as.character(year_extract),
                                        ".tif"))

    d_sf <- one_pop |>
      sf::st_transform(crs = crs(raster)) |>
      dplyr::mutate(population = l)

    mean_su <- data.frame(mean_hfp = exactextractr::exact_extract(x = raster ,
                                                                  y = d_sf,
                                                                  fun = "mean",
                                                                  progress = FALSE))

    mean_su$day_presence_w <- d_sf$day_presence_w

    pop_mean <- data.frame(mean_hfp = mean(mean_su$mean_hfp, na.rm= TRUE),
                           mean_w_hfp = weighted.mean(mean_su$mean_hfp, mean_su$day_presence_w, na.rm = TRUE))

    pop_mean <- pop_mean |>
      dplyr::mutate(population = l, year = year ) |>
      dplyr::select(population, year, mean_hfp,mean_w_hfp)

    spatial_units_hfp <- rbind(spatial_units_hfp,pop_mean)}

}

# Save intermediate data
write.csv(spatial_units_hfp, "data/01_derived_data/10_winter/HFP/11_NB_2000max_pop_year_HFP.csv",row.names = F)
spatial_units_hfp <- read.csv( "data/01_derived_data/10_winter/HFP/11_NB_2000max_pop_year_HFP.csv")

## b. Extract hfp rate trends: lm(hfp_mean ~year) ----

pop_hfp <- data.frame()

for (l in pop_winter){
  
  cat("\n",l, round(match(l,pop_winter)*100/length(pop_winter), digits=1),"%","\n")
  
  one_pop <- spatial_units_hfp |>
    dplyr::filter(population == l) 
  
  model <- lm(formula = mean_w_hfp ~ as.numeric(year), data = one_pop )
  
  coef <- as.numeric(coef(summary(model))[,'Estimate'][2])
  
  pvalue <- as.numeric(coef(summary(model))[,'Pr(>|t|)'][2])
  
  df <- data.frame(population = l, 
                   coef_lm = coef, 
                   pvalue = pvalue)
  pop_hfp <- dplyr::bind_rows(pop_hfp, df)
  
}

# Save final data
write.csv(pop_hfp, "data/01_derived_data/10_winter/HFP/12_NB_2000max_pop_trends_HFP.csv",row.names = F)
pop_hfp <- read.csv("data/01_derived_data/10_winter/HFP/12_NB_2000max_pop_trends_HFP.csv")

## c. Extract hfp mean over the demographic trend period ----

# Select period over which we want to calculate mean
spatial_units_hfp <- select_minmax_trend(
  list_pop = pop_winter,
  erlob_trend_df = erlob_trend,
  trend = "erlob_short",
  spatial_units_year_var = spatial_units_hfp)

abs_hfp <- spatial_units_hfp |>
  dplyr::group_by(population) |>
  dplyr::summarize(mean_w_hfp = mean(mean_w_hfp) )

# Save final data
write.csv(abs_hfp, "data/01_derived_data/10_winter/HFP/13_NB_mean_pop_trends_HFP.csv",row.names = F)

abs_hfp <- read.csv("data/01_derived_data/10_winter/HFP/13_NB_mean_pop_trends_HFP.csv")

## d. Boxplot ----

df <- dplyr::left_join(erlob_trend, pop_hfp) |>
  dplyr::rename(var = coef_lm,
                trend = short_trend)

# Save plot 
main_title <- "HFP trends during non-breeding period"
y_axis <- "coef_lm"

path <- "figures/10_winter/HFP"

fp <- file.path(path, paste0("trend_minmax_HFP", ".png"))

p <- plot_boxplot(df, main_title, y_axis, test_y = -0.015,fp)
p
