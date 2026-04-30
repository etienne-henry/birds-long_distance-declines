# 35. HFP ----

## a. Extract mean HFP within each spatial unit ----

pop_mig <- unique(mig_pop_space_units$population)

spatial_units_hfp <- data.frame()

for (l in pop_mig){
  
  cat(l, round(match(l,pop_mig)*100/length(pop_mig), digits=1),"%")
  
  #l <- "Acr_aru_CZE"
  
  one_pop <- mig_pop_space_units |>
    dplyr::filter(population == l)
  
  erlob_pop <- erlob_trend |>
    dplyr::filter(population == l)
  
  trend_period <- as.character(seq(2000, erlob_pop$max))
  
  for (year in trend_period){
    
    cat("\n",year,"\n")
    
    raster <- terra::rast(paste0("data/00_raw_data/human_footprint/hfp",
                                 as.character(year),
                                 ".tif"))
    
    d_sf <- one_pop |>
      st_transform(crs = crs(raster)) |>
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
    
    spatial_units_hfp <- rbind(spatial_units_hfp,pop_mean)
  }
}


# Save data
write.csv(spatial_units_hfp, "data/01_derived_data/30_spr_mig/HFP/31_SM_HFP__2000max.csv",row.names = F)
spatial_units_hfp <- read.csv( "data/01_derived_data/30_spr_mig/HFP/31_SM_HFP__2000max.csv")

## b. Extract hfp rate trends: lm(hfp_mean ~year) ----

list_pop <- unique(spatial_units_hfp$population)

pop_hfp <- data.frame()

for (l in list_pop){
  
  cat("\n",l, round(match(l,pop_mig)*100/length(list_pop), digits=1),"%","\n")
  
  #l <- "Mil_mig_SVK"
  one_pop <- spatial_units_hfp |>
    dplyr::filter(population == l) 
  
  model <- lm(formula = mean_w_hfp ~ year, data = one_pop )
  
  coef <- as.numeric(coef(summary(model))[,'Estimate'][2])
  
  pvalue <- as.numeric(coef(summary(model))[,'Pr(>|t|)'][1])
  
  df <- data.frame(population = l, 
                   coef_lm = coef, 
                   pvalue = pvalue)
  pop_hfp <- dplyr::bind_rows(pop_hfp, df)
  
}

# Save data
write.csv(pop_hfp, "data/01_derived_data/30_spr_mig/HFP/32_SM_HFP__2000max_trends_grids4.csv",row.names = F)
pop_hfp <- read.csv("data/01_derived_data/spr30_spr_mig_mig/HFP/32_SM_HFP__2000max_trends_grids4.csv")

df <- dplyr::left_join(erlob_trend, pop_hfp) |>
  dplyr::rename(var = coef_lm,
                trend = short_trend) 

# Save plot 
main_title <- "Annual HFP trends during spring migration"
y_axis <- "Coefficients from linear regression 2000-max"

path <- "figures/30_spr_mig/HFP"

fp <- file.path(path, paste0("Trends_wmean_2000max_HFP", ".png"))

p <- plot_boxplot(df, main_title, y_axis, test_y = -0.2,fp)
p

## c. mean HFP year ----

list_pop <- unique(spatial_units_hfp$population)
spatial_units_hfp <- select_minmax(list_pop = list_pop,
                                   erlob_trend = erlob_trend,
                                   spatial_units_year_var = spatial_units_hfp)

mean_pop_HFP <- spatial_units_hfp |>
  dplyr::group_by(population) |>
  dplyr::summarise(mean_hfp = mean(mean_w_hfp))

write.csv(mean_pop_HFP, "data/01_derived_data/30_spr_mig/HFP/32_SM_HFP__mean_grids4.csv",row.names = F)

# Save plot 

df <- left_join(erlob_trend_short, mean_pop_HFP) |>
  dplyr::rename(var = mean_hfp,
                trend = short_trend)

main_title <- "Mean HFP  during spring migration"
y_axis <- "Mean HFP across trend period"

path <- "figures/30_spr_mig/HFP/"

fp <- file.path(path, paste0("SM_Mean_wmean_HFP", ".png"))

p <- plot_boxplot(df, main_title, y_axis, test_y = 5,fp)
p
