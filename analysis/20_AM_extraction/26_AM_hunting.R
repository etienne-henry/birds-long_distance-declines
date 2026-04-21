# 26. Hunting ----

## a. Extract mean hunting risk within each spatial unit ----

sps_list <- read.csv2("./data/sps_list.csv") |>
  dplyr::select(Code,Size)

pop_mig <- unique(mig_pop_space_units$population)

spatial_units_hunt <- data.frame()

for (l in pop_mig){
  
  cat(l, round(match(l,pop_mig)*100/length(pop_mig), digits=1),"%")
  
  one_pop <- mig_pop_space_units |>
    dplyr::filter(population == l)
  
  erlob_pop <- erlob_trend_short |>
    dplyr::filter(population == l)
  
  sps_s <- sps_list |>
    dplyr::filter(grepl(str_split(l, "_(?=[:upper:])")[[1]][1], Code))
  
  #' Buchan, Claire; M. A. Franco, Aldina; Catry, Inês; Gamero, Anna; Klvaňová, Alena; Gilroy, James (2022). 
  #' Relative hunting risk for large- and small-bodied Afro-Palaearctic migratory birds. figshare. 
  #' Dataset. https://doi.org/10.6084/m9.figshare.19745830.v3
  
  if(sps_s$Size == "S"){
    raster <- terra::rast("./data/hunting/hunt_small_01.tif")

  } else if (sps_s$Size == "L") {
    
    raster <- terra::rast("./data/hunting/hunt_large_01.tif")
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

write.csv(spatial_units_hunt, "./processed_data/20_aut_mig/hunting/21_AM_hunting_grids4.csv",row.names = F)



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

path <- "./plots/20_aut_mig/hunting"

fp <- file.path(path, paste0("Relative_huntingrisk_wmean", ".png"))

p <- plot_boxplot(df, main_title, y_axis, test_y = 0.05,fp)
p

# VIII. Powerlines ----

## a. Extract powerlines km risk within each spatial unit ----

list_pop <- unique(mig_pop_space_units$population)

power_lines <- sf::st_read(dsn="./data/powerlines/osm_power_tmm/osm_power_tmm.shp") |>
  st_transform(crs = "ESRI:54009") 

pop_power <- data.frame()

for (l in list_pop){
  
  cat(l, round(match(l,list_pop)*100/length(list_pop), digits=1),"%")
  
  one_pop <- mig_pop_space_units |>
    dplyr::filter(population == l)
  
  int <- st_intersection(power_lines,one_pop) |>
    group_by(population,seqnum,day_presence_w) |>
    summarize(geometry = st_union(geometry)) |>
    ungroup() |>
    mutate(len = tapply(st_length(.), .$seqnum,sum) ) |> st_drop_geometry()
  
  power <- data.frame(population = l, 
                      mean_w_pl = weighted.mean(int$len,
                                                int$day_presence_w,
                                                na.rm = TRUE),
                      med_pl = median(int$len,
                                      na.rm = TRUE)) 
  
  pop_power <- rbind(pop_power,power)
  
}               
write.csv(x = pop_power, file= "./processed_data/20_aut_mig/powerlines/21_AM_powerlines.csv", row.names = F)


## b. Relation to population trends ----
{
  df <- left_join(erlob_trend_short, pop_power) |>
    dplyr::rename(var = mean_w_pl,
                  trend = short_trend)
  
  # Save plot 
  main_title <- "KM powerlines over fall migration route "
  y_axis <- "Median"
  
  path <- "./plots/20_aut_mig/powerlines/"
  
  fp <- file.path(path, paste0("AM_kmpowerlines_wmean", ".png"))
  
  p <- plot_boxplot(df, main_title, y_axis, test_y = 4e+07,fp)
  p
}
                     