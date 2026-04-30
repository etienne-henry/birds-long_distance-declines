# 21. Nighttime light ----

# Path raster Nighttime light
raster_ntl <- function(year_extract){
  ifelse(year_extract %in% c(2014,2015,2016,2017,2018,2019),
         raster <- terra::rast(paste0("data/00_raw_data/nighttime_light/Harmonized_DN_NTL_",
                                      as.character(year_extract),
                                      "_simVIIRS.tif")),
         raster <- terra::rast(paste0("data/00_raw_data/nighttime_light/Harmonized_DN_NTL_",
                                      as.character(year_extract),
                                      "_calDMSP.tif")))
  return(raster)
} 

## Trends in NTL ----

### a. Extract mean NTL per year within each spatial unit ----

pop_aut_mig <- unique(mig_pop_space_units$population)

spatial_units_pp <- extract_wmean_peryear(list_pop = pop_aut_mig, 
                                          pop_space_units = mig_pop_space_units,
                                          erlob_trend = erlob_trend,
                                          min = 1992,
                                          RASTER = raster_ntl, 
                                          year_extract = "n_1")

# Save data
write.csv(spatial_units_pp, "data/01_derived_data/20_aut_mig/nightlight/22_AM_NTL_1992max_grid4_year.csv",row.names = F)
spatial_units_pp <- read.csv("data/01_derived_data/20_aut_mig/nightlight/22_AM_NTL_1992max_grid4_year.csv")
### b. Extract NTL trends: lm(ntl~year) ----

list_pop <- unique(spatial_units_pp$population)

pop_ntl <- data.frame()

for (l in list_pop){
  
  cat("\n",l, round(match(l,list_pop)*100/length(list_pop), digits=1),"%","\n")
  
  one_pop <- spatial_units_pp |>
    dplyr::filter(population == l) 
  
  model <- lm(formula = mean_w_var ~ year, data = one_pop )
  
  coef <- as.numeric(coef(summary(model))[,'Estimate'][2])
  
  pvalue <- as.numeric(coef(summary(model))[,'Pr(>|t|)'][1])
  
  df <- data.frame(population = l, 
                   coef_lm = coef, 
                   pvalue = pvalue)
  pop_ntl <- bind_rows(pop_ntl, df)
  
}

# Save data
#write.csv(pop_ntl, "data/01_derived_data/20_aut_mig/nightlight/23_AM_NTL_1992max_grid4_trends_lm.csv",row.names = F)

# Plot

ntl <- read.csv("data/01_derived_data/20_aut_mig/nightlight/23_AM_NTL_minmax_grid4_trends_lm.csv")

df <- left_join(erlob_trend_short, ntl) |>
  dplyr::rename(var = coef_lm,
                trend = short_trend) |>
  dplyr::filter(population != "Emb_hor_BLR" & #2 pts
                  population != "Cor_gar_AUT" & #1 pts
                  population != "Cap_eur_FRA" & #5 pts
                  population != "Str_tur_FRA")# No starting pts

main_title <- "Annual Nightlight trends during fall migration"
y_axis <- "Coefficients from LR 1992-max"

path <- "figures/20_aut_mig/nightlight/"

fp <- file.path(path, paste0("Trends_wmean_1992max_NTL", ".png"))

p <- plot_boxplot(df, main_title, y_axis, test_y = -0.05,fp)
p


### c. Mean NTL ---- 

pop_aut_mig <- unique(spatial_units_pp$population)

spatial_units_pp <- select_minmax(list_pop = pop_aut_mig,
                                  erlob_trend = erlob_trend_short,
                                  spatial_units_year_var = spatial_units_pp)

abs_NTL <- spatial_units_pp |>
  dplyr::group_by(population) |>
  dplyr::summarise(mean_NTL = mean(mean_w_var))
  
#write.csv(abs_NTL, "data/01_derived_data/20_aut_mig/nightlight/24_AM_NTL_min_grid4.csv",row.names = F)

df <- left_join(erlob_trend_short, abs_NTL) |>
  dplyr::rename(var = mean_NTL,
                trend = short_trend) |>
  dplyr::filter(population != "Emb_hor_BLR" & #2 pts
                  population != "Cor_gar_AUT" & #1 pts
                  population != "Cap_eur_FRA" & #5 pts
                  population != "Str_tur_FRA")# No starting pts

main_title <- "Mean annual Nightlight during fall migration"
y_axis <- "Mean across trend period"
path <- "figures/20_aut_mig/nightlight/"
fp <- file.path(path, paste0("Mean_wmean_NTL", ".png"))

p <- plot_boxplot(df, main_title, y_axis, test_y = 6,fp)
p
