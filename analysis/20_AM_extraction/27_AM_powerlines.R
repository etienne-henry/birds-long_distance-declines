# 27 Powerlines ----

## a. Extract powerlines km risk within each spatial unit ----

list_pop <- unique(mig_pop_space_units$population)

power_lines <- sf::st_read(dsn="data/00_raw_data/powerlines/osm_power_tmm/osm_power_tmm.shp") |>
  sf::st_transform(crs = "ESRI:54009") 

pop_power <- data.frame()

for (l in list_pop){
  
  cat(l, round(match(l,list_pop)*100/length(list_pop), digits=1),"%")
  
  one_pop <- mig_pop_space_units |>
    dplyr::filter(population == l)
  
  ## NEEDS CORRECTION
  int <- sf::st_intersection(power_lines,one_pop) |>
    dplyr::group_by(population,seqnum,day_presence_w) |>
    dplyr::summarize(geometry = sf::st_union(geometry)) |>
    dplyr::ungroup() |>
    dplyr::mutate(len = tapply(sf::st_length(.), .$seqnum,sum) ) |> 
    sf::st_drop_geometry()
  
  power <- data.frame(population = l, 
                      mean_w_pl = weighted.mean(int$len,
                                                int$day_presence_w,
                                                na.rm = TRUE),
                      med_pl = median(int$len,
                                      na.rm = TRUE)) 
  
  pop_power <- rbind(pop_power,power)
  
}               
write.csv(x = pop_power, file= "data/01_derived_data/20_aut_mig/powerlines/21_AM_powerlines.csv", row.names = F)

## b. Relation to population trends ----

df <- dplyr::left_join(erlob_trend_short, pop_power) |>
  dplyr::rename(var = mean_w_pl,
                trend = short_trend)

# Save plot 
main_title <- "KM powerlines over fall migration route "
y_axis <- "Median"

path <- "figures/20_aut_mig/powerlines/"

fp <- file.path(path, paste0("AM_kmpowerlines_wmean", ".png"))

p <- plot_boxplot(df, main_title, y_axis, test_y = 4e+07,fp)
p

                     