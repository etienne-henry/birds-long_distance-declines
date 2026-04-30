# 26. Hunting ----

## a. Extract mean hunting risk within each spatial unit ----

# NEEDS CORRECTION
sps_list <- read.csv2("data/00_raw_data/species/population_to_species.csv") |>
  dplyr::select(Code,Size)

pop_mig <- unique(mig_pop_space_units$population)

spatial_units_hunt <- data.frame()

for (l in pop_mig){
  
  cat(l, round(match(l,pop_mig)*100/length(pop_mig), digits=1),"%")
  
  one_pop <- mig_pop_space_units |>
    dplyr::filter(population == l)
  
  erlob_pop <- erlob_trend |>
    dplyr::filter(population == l)
  
  sps_s <- sps_list |>
    dplyr::filter(grepl(str_split(l, "_(?=[:upper:])")[[1]][1], Code))
  
  #' Buchan, Claire; M. A. Franco, Aldina; Catry, Inês; Gamero, Anna; Klvaňová, Alena; Gilroy, James (2022). 
  #' Relative hunting risk for large- and small-bodied Afro-Palaearctic migratory birds. figshare. 
  #' Dataset. https://doi.org/10.6084/m9.figshare.19745830.v3
  
  if(sps_s$Size == "S"){
    raster <- terra::rast("data/00_raw_data/hunting/hunt_small_01.tif")

  } else if (sps_s$Size == "L") {
    
    raster <- terra::rast("data/00_raw_data/hunting/hunt_large_01.tif")
  }
  
  d_sf <- one_pop |>
    st_transform(crs = crs(raster)) |>
    dplyr::mutate(population = l)
  
  mean_su <- data.frame(mean_hunt = exactextractr::exact_extract(x = raster , 
                                                                y = d_sf, 
                                                                fun = "mean",
                                                                progress = FALSE))
  
  mean_su$day_presence_w <- d_sf$day_presence_w
  
  pop_mean <- data.frame(mean_hunt = mean(mean_su$mean_hunt, na.rm= TRUE),
                         mean_w_hunt = weighted.mean(mean_su$mean_hunt, mean_su$day_presence_w, na.rm = TRUE)) 
  
  pop_mean <- pop_mean |>
    dplyr::mutate(population = l ) |>
    dplyr::select(population, mean_hunt,mean_w_hunt)
  
  spatial_units_hunt <- rbind(spatial_units_hunt,pop_mean)

}               

write.csv(spatial_units_hunt, "data/01_derived_data/20_aut_mig/hunting/21_AM_hunting_grids4.csv",row.names = F)



## b. Relationship to population trends ----

df <- left_join(erlob_trend_short, spatial_units_hunt) |>
  dplyr::rename(var = mean_w_hunt,
                trend = short_trend) |>
  dplyr::filter(population != "Emb_hor_BLR" & #2 pts
                  population != "Cor_gar_AUT" & #1 pts
                  population != "Cap_eur_FRA" & #5 pts
                  population != "Str_tur_FRA")# No starting pts


# Save plot 
main_title <- "Relative hunting risk during fall migration"
y_axis <- "Weighted mean"

path <- "figures/20_aut_mig/hunting"

fp <- file.path(path, paste0("Relative_huntingrisk_wmean", ".png"))

p <- plot_boxplot(df, main_title, y_axis, test_y = 0.05,fp)
p

