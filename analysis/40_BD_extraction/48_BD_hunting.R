# 48. Hunting ----

## a. Data processing ----

## a. Extract mean hunting risk within each spatial unit ----

sps_list <- read.csv2("./data/sps_list.csv") |>
  dplyr::select(Code,Size)

pop_BD <- unique(BD_pop_space_units$population)

spatial_units_hunt <- data.frame()

for (l in pop_BD){
  
  cat(l, round(match(l,pop_BD)*100/length(pop_BD), digits=1),"%")
  
  one_pop <- BD_pop_space_units |>
    dplyr::filter(population == l)
  
  erlob_pop <- erlob_trend_short |>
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

  pop_mean <- data.frame(mean_hunt = mean_su$mean_hunt) 
  
  pop_mean <- pop_mean |>
    dplyr::mutate(population = l ) |>
    dplyr::select(population, mean_hunt)
  
  spatial_units_hunt <- rbind(spatial_units_hunt,pop_mean)
  
}            

# Save final data
write.csv(x = spatial_units_hunt, file= "data/01_derived_data/40_breeding/hunting/41_BD_hunting.csv", row.names = F)

## b. Relationship to population trends ----

df <- left_join(erlob_trend, spatial_units_hunt) |>
  dplyr::rename(var = mean_hunt,
                trend = short_trend)


# Save plot 
main_title <- "Relative hunting risk during BD season"
y_axis <- "Weighted mean"

path <- "figures/40_breeding/hunting"

fp <- file.path(path, paste0("BD_Relative_huntingrisk_mean", ".png"))

p <- plot_boxplot(df, main_title, y_axis, test_y = 0.80,fp)
p
