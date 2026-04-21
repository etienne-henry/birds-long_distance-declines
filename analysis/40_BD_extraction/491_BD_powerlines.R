# 491. Powerlines ----

## a. Extract powerlines km risk within each spatial unit ----

# Read power lines and transform CRS
power_lines <- sf::st_read(dsn = "./data/powerlines/osm_power_tmm/osm_power_tmm.shp") |>
  sf::st_transform(crs = "ESRI:54009")

# Initialize an empty list to collect data
pop_power_list <- list()

# Get unique population values
list_pop <- unique(BD_pop_space_units$population)

# Iterate over each unique population
for (i in seq_along(list_pop)) {
  l <- list_pop[i]
  
  # Print progress
  cat(l, round(i * 100 / length(list_pop), digits = 1), "%\n")
  
  # Filter data for one population
  one_pop <- BD_pop_space_units |>
    dplyr::filter(population == l)
  
  # Calculate intersection and summarize lengths
  int <- sf::st_intersection(power_lines, one_pop) |>
    dplyr::group_by(population, country) |>
    dplyr::summarize(geometry = sf::st_union(geometry), .groups = 'drop') |>
    dplyr::mutate(len = sf::st_length(geometry)) |>
    dplyr::group_by(country) |>
    dplyr::summarize(len = sum(len), .groups = 'drop') |>
    dplyr::ungroup() |>
    sf::st_drop_geometry()
  
  # Create data frame for the current population
  power <- data.frame(
    population = l,
    mean_pl = mean(int$len, na.rm = TRUE)
  )
  
  # Append to the list
  pop_power_list[[i]] <- power
}

require(units)
# Combine all data frames
pop_power <- dplyr::bind_rows(pop_power_list)

pop_power$mean_pl <-units::set_units(pop_power$mean_pl, km)

# Write the output to CSV
write.csv(pop_power, file = "./processed_data/breeding/powerlines/41_BD_powerlines.csv", row.names = FALSE)

## b. Relation to population trends ----
{
  df <- left_join(erlob_trend_short, pop_power) |>
    dplyr::rename(var = mean_pl,
                  trend = short_trend)
  
  # Save plot 
  main_title <- "km powerlines over BD grounds "
  y_axis <- "Mean"
  
  path <- "./plots/breeding/powerlines/"
  
  fp <- file.path(path, paste0("BD_kmpowerlines_mean", ".png"))
  
  p <- plot_boxplot(df, main_title, y_axis, test_y = 6e+07,fp)
  p
}
