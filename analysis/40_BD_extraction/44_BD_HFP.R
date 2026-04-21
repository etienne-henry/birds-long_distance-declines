# 44. HFP ----

## a. Extract land cover fraction within each spatial unit ----

pop_BD <- unique(BD_pop_space_units$population)

spatial_units_hfp <- data.frame()

for (l in pop_BD){
  
  cat(l, round(match(l,pop_BD)*100/length(pop_BD), digits=1),"%")
  
  #l <- "Acr_aru_CZE"
  
  one_pop <- BD_pop_space_units |>
    dplyr::filter(population == l)
  
  erlob_pop <- erlob_trend |>
    dplyr::filter(population == l)
  
  # Select longest period for extracting predictor
  period_max <- max(as.numeric(erlob_pop$pecbms_max), as.numeric(erlob_pop$erlob_short_max), na.rm =T)
  trend_period <- as.character(seq(2000, period_max))
  
   for (year in trend_period){
     
     cat("\n",year,"\n")
     
     raster <- terra::rast(paste0("data/00_raw_data/human_footprint/hfp",
                                         as.character(year),
                                         ".tif"))
   
     d_sf <- one_pop |>
       sf::st_transform(crs = crs(raster)) |>
       dplyr::mutate(population = l)
     
     mean_su <- data.frame(mean_hfp = exactextractr::exact_extract(x = raster , 
                                                                   y = d_sf, 
                                                                   fun = "mean",
                                                                   progress = FALSE))
     
     
     pop_mean <- data.frame(mean_hfp = mean(mean_su$mean_hfp, na.rm= TRUE)) 
     
     pop_mean <- pop_mean |>
       dplyr::mutate(population = l, year = year ) |>
       dplyr::select(population, year, mean_hfp)
     
     spatial_units_hfp <- rbind(spatial_units_hfp,pop_mean)
  }
}

# Save intermediate data
write.csv(spatial_units_hfp, "data/01_derived_data/40_breeding/HFP/41_BD_2000max_pop_year_HFP.csv",row.names = F)
spatial_units_hfp <- read.csv( "data/01_derived_data/40_breeding/HFP/41_BD_2000max_pop_year_HFP.csv")

## b. Extract hfp rate trends: lm(hfp_mean ~year) ----

pop_hfp <- data.frame()

for (l in pop_BD){
  
  cat("\n",l, round(match(l,pop_BD)*100/length(pop_BD), digits=1),"%","\n")
  
  #l <- "Mil_mig_SVK"
  one_pop <- spatial_units_hfp |>
    dplyr::filter(population == l) 
  
  model <- lm(formula = mean_hfp ~ year, data = one_pop )
  
  coef <- as.numeric(coef(summary(model))[,'Estimate'][2])
  
  pvalue <- as.numeric(coef(summary(model))[,'Pr(>|t|)'][1])
  
  df <- data.frame(population = l, 
                   coef_lm = coef, 
                   pvalue = pvalue)
  pop_hfp <- dplyr::bind_rows(pop_hfp, df)
  
}

# Save final data 1
write.csv(pop_hfp, "data/01_derived_data/40_breeding/HFP/42_BD_2000max_pop_trends_HFP.csv",row.names = F)

## c. Extract hfp mean ----

spatial_units_hfp_minmax <- select_minmax_trend(
  list_pop = pop_BD,
  erlob_trend_df = erlob_trend,
  trend = "erlob_short",
  spatial_units_year_var = spatial_units_hfp)

hfp_mean <- spatial_units_hfp_minmax |>
  dplyr::group_by(population) |>
  dplyr::summarise(mean_hfp = mean(mean_hfp))

# Save final data 3
write.csv(hfp_mean, "data/01_derived_data/breeding/HFP/43_BD_mean_HFP.csv",row.names = F)

## d. Boxplot ----

df <- dplyr::left_join(erlob_trend, hfp_mean) |>
  dplyr::rename(var = mean_hfp,
                trend = short_trend)

# Save plot 
main_title <- "Mean HFP during breeding period"
y_axis <- "mean"

path <- "figures/40_breeding/HFP"

fp <- file.path(path, paste0("Mean_minmax_HFP", ".png"))

p <- plot_boxplot(df, main_title, y_axis, test_y = 10,fp)
p
