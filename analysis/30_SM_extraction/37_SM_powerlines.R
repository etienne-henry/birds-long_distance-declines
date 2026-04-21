# 37. Powerlines ----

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
write.csv(x = pop_power, file= "./processed_data/spr_mig/powerlines/31_SM_powerlines.csv", row.names = F)


## b. Relation to population trends ----
{
  df <- left_join(erlob_trend_short, pop_power) |>
    dplyr::rename(var = med_pl,
                  trend = short_trend)
  
  # Save plot 
  main_title <- "KM powerlines over spring migration route "
  y_axis <- "Median"
  
  path <- "./plots/spr_mig/powerlines/"
  
  fp <- file.path(path, paste0("SM_kmpowerlines_med", ".png"))
  
  p <- plot_boxplot(df, main_title, y_axis, test_y = 4e+07,fp)
  p
}






