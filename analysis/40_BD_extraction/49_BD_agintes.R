# 49. Agricultural intensification ----

## a. Extract "country" use of intrants ----

# Unique populations
pop_BD <- unique(BD_pop_space_units$population)

# Initialize empty dataframe to store results
pop_year_ag <- data.frame()

# Loop through each population
for (l in pop_BD) {
  #l <- pop_BD[1]
  # Filter data for the current population
  one_pop <- BD_pop_space_units |>
    dplyr::filter(population == l)
  
  erlob_pop <- erlob_trend |>
    dplyr::filter(population == l)

  # Select longest period for extracting predictor
  period_max <- max(as.numeric(erlob_pop$pecbms_max), as.numeric(erlob_pop$erlob_short_max), na.rm = T)
  trend_period <- as.numeric(seq(1991, period_max))
  
  # Loop through each year in the trend period
  for (y in trend_period) {
    
    cat(l, round(match(l, pop_BD) * 100 / length(pop_BD), 1), "%", "\nProcessing year:", y, "\n")
    
    # Load fertilizer and pesticide raster files for the current year
    raster_fert <- terra::rast(paste0("data/00_raw_data/ag_intensification/Inputs_FertilizersNutrient_E_All_Data_(Normalized)/fertilizer_perarea_", y, ".tif"))
    raster_pest <- terra::rast(paste0("data/00_raw_data/ag_intensification/Inputs_Pesticides_Use_E_All_Data_(Normalized)/pesticides_perarea_", y, ".tif"))
    
    # Calculate mean fertilizer and pesticide values for the current population
    pop_ag <- data.frame(
      mean_fert = exactextractr::exact_extract(raster_fert, one_pop, fun = "mean", progress = FALSE),
      mean_pest = exactextractr::exact_extract(raster_pest, one_pop, fun = "mean", progress = FALSE)
    )
    
    # Add population and year information
    pop_ag <- pop_ag |>
      dplyr::mutate(population = l, year = y) |>
      dplyr::select(population, year, mean_fert, mean_pest)
    
    # Append results to the main dataframe
    pop_year_ag <- dplyr::bind_rows(pop_year_ag, pop_ag)
  }
}

# Calculate mean intrants (fertilizer and pesticide)
pop_year_ag <- pop_year_ag |>
  dplyr::mutate(mean_intrants = (mean_fert + mean_pest) / 2)

# Save the results to a CSV file
write.csv(pop_year_ag, file = "data/01_derived_data/40_breeding/ag_intensification/41_BD_1991max_pop_year_intrants.csv", row.names = FALSE)
pop_year_ag <- read.csv("data/01_derived_data/40_breeding/ag_intensification/41_BD_minmax_pop_year_intrants.csv")


## b. Extract agricultural intensity trends: lm(mean_intrants ~ year) ----

# List of unique populations in the results
list_pop <- unique(pop_year_ag$population)

# Initialize empty dataframe to store trend results
pop_ag <- data.frame()

# Loop through each population
for (l in list_pop) {
  
  cat("\n", l, round(match(l, list_pop) * 100 / length(list_pop), 1), "%\n")
  
  # Filter data for the current population
  one_pop <- pop_year_ag |>
    dplyr::filter(population == l) 
  
  # Linear models for fertilizer and pesticide
  model_fert <- lm(mean_fert ~ year, data = one_pop)
  model_pest <- lm(mean_pest ~ year, data = one_pop)
  
  # Extract coefficients and p-values
  coef_fert <- coef(summary(model_fert))['year', 'Estimate']
  pvalue_fert <- coef(summary(model_fert))['year', 'Pr(>|t|)']
  
  coef_pest <- coef(summary(model_pest))['year', 'Estimate']
  pvalue_pest <- coef(summary(model_pest))['year', 'Pr(>|t|)']
  
  # Create dataframe for the current population
  df <- data.frame(
    population = l, 
    coef_fert = coef_fert, 
    pvalue_fert = pvalue_fert,
    coef_pest = coef_pest,
    pvalue_pest = pvalue_pest
  )
  
  # Append results to the main dataframe
  pop_ag <- dplyr::bind_rows(pop_ag, df)
}

# Calculate mean coefficient for fertilizer and pesticide
pop_ag <- pop_ag |>
  dplyr::mutate(mean_coef = (coef_fert + coef_pest) / 2)

# Save the trend results to a CSV file
write.csv(pop_ag, file = "data/01_derived_data/breeding/ag_intensification/42_BD_minmax_trends_intrants.csv", row.names = FALSE)

## c. Extract agricultural intensity means ----

mean_ag <- pop_year_ag |>
  dplyr::group_by(population) |>
  dplyr::summarise(mean_fert = mean(mean_fert),
                   mean_pest = mean(mean_pest))
  
write.csv(mean_ag, file = "data/01_derived_data/breeding/ag_intensification/43_BD_mean_intrants.csv", row.names = FALSE)


# Merge trend data with the erlob trend data
df <- dplyr::left_join(erlob_trend_short, mean_ag) |>
  dplyr::rename(var = mean_pest, trend = short_trend)

# Define plot parameters
main_title <- "Mean fertilizers use/SAU over BD grounds"
y_axis <- "Mean"
fp <- file.path("figures/40_breeding/ag_intensification/", "BD_mean_fert.png")

# Plot the results
p <- plot_boxplot(df, main_title, y_axis, test_y = -5, fp)
print(p)