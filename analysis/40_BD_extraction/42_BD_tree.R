# 42. Tree canopy ----

## a. Extract mean tree canopy coverage per year ----

# List population
pop_BD <- unique(BD_pop_space_units$population)

# Extraction of tree canopy density from Remelgado et al. 2023
raster_tcc <- function(year_extract){
  raster <- terra::rast(paste0("data/00_raw_data/habitat_loss/canopy_density/GTCCC_Remelgado/GTCCC_canopyDensity/GTCCC-canopyDensity_",
                               as.character(year_extract),
                               "0000_300m.tif"))
  return(raster)
}


# Initialize an empty data frame to store the results
spatial_units_tree <- data.frame()

# Loop over each population in the list
for (l in pop_BD) {
  cat(l, round(match(l, pop_BD) * 100 / length(pop_BD), digits=1), "%", "\n")  # Print progress
  
  # Filter spatial units for the current population
  one_pop <- BD_pop_space_units |>
    dplyr::filter(population == l)
  
  # Filter trend information for the current population
  erlob_pop <- erlob_trend |>
    dplyr::filter(population == l)
  
  # Determine the trend period based on the 'min' argument
  max_p <- as.numeric(erlob_pop$erlob_short_max, erlob_pop$pecbms_max, na.rm=T)
  trend_period <- as.numeric(seq(1992, max_p))
  
  # Loop over each year in the trend period
  for (y in trend_period) {
    cat("\n", y, "\n")
    year <- y
    
    if(year != 2019) {
      raster <- raster_tcc(year)  # Retrieve raster data for the current year,
    
      # Transform spatial units to match the raster CRS and add population identifier
      d_sf <- one_pop |>
        sf::st_transform(crs = crs(raster)) |>
        dplyr::mutate(population = l)
    
      # Extract mean values from the raster data
      mean_su <- data.frame(mean_tree = exactextractr::exact_extract(x = raster, 
                                                                    y = d_sf, 
                                                                    fun = "mean",
                                                                    progress = FALSE))
      # Calculate the mean of the extracted values
      pop_mean <- data.frame(
        population = l, 
        year = year, 
        mean_w_var = mean(mean_su$mean_tree, na.rm = TRUE))
    } else {
      pop_mean <- data.frame(
        population = l, 
        year = year, 
        mean_w_var = NA)
    }     
  }
  # Append the results to the main data frame
  pop_year_tree <- rbind(pop_year_tree, pop_mean)
  }
  
# Arrange the results by year and format the numeric values
pop_year_tree <- pop_year_tree |>
  dplyr::arrange(year) |>
  dplyr::mutate(mean_w_var = round(mean_w_var, digits = 8)) |>
  dplyr::mutate(year = as.numeric(year))

# divide by 100 = pourcentage
pop_year_tree$mean_tree <- pop_year_tree$mean_tree /100

# Save intermediate data
#write.csv(pop_year_tree, "data/01_derived_data/40_breeding/habitat_loss/GTCCC/42_BD_GTCCC_country_1992max.csv",row.names = F)
pop_year_tree <- read.csv("data/01_derived_data/40_breeding/habitat_loss/GTCCC/42_BD_GTCCC_country_1992max.csv")

# Select period over which we want to calculate trends
pop_year_tree_minmax <- select_minmax_trend(
  list_pop = pop_BD,
  erlob_trend_df = erlob_trend,
  trend = "erlob_short",
  spatial_units_year_var = pop_year_tree)

## b. Extract canopy density trends: glm(tcc~year) ----

# Start loop
pop_tcc <- data.frame()

for (l in pop_BD){
  
  cat("\n",l, round(match(l,pop_BD)*100/length(pop_BD), digits=1),"%","\n")
  
  one_pop <- pop_year_tree_minmax |>
    dplyr::filter(population == l) 
    
  model <- glm(formula = mean_w_var ~ year,  family=binomial(link="logit"), data = one_pop)
    
  coef <- as.numeric(coef(summary(model))[,'Estimate'][2])
  
  pvalue <- as.numeric(coef(summary(model))[,'Pr(>|z|)'][2])
  
  df <- data.frame(population = l, 
                   coef_glm = coef, 
                   pvalue = pvalue)
  pop_tcc <- dplyr::bind_rows(pop_tcc, df)
  
}

# Save final data
write.csv(pop_tcc, "data/01_derived_data/40_breeding/habitat_loss/GTCCC/43_BD_GTCCC_country_minmax.csv",row.names = F)
#write.csv(pop_tcc, "data/01_derived_data/40_breeding/habitat_loss/GTCCC/43_BD_GTCCC_country_1992max.csv",row.names = F)

## c. Extract canopy density mean ----

mean_tree <- pop_year_tree |>
  dplyr::group_by(population) |>
  dplyr::summarise(mean_t = mean(mean_w_var))

# Save final data 2
#write.csv(mean_tree, "data/01_derived_data/40_breeding/habitat_loss/GTCCC/44_BD_GTCCC_country_mean.csv",row.names = F)


# d. Plot boxplot ----
df <- dplyr::left_join(erlob_trend, pop_tcc) |>
  dplyr::rename(var = coef_glm,
                trend = short_trend)
# Save plot
main_title <- "GTCCC in BD grounds"
y_axis <- "Coefficients from glm"

fp <- file.path("figures/40_breeding/habitat_loss/GTCCC_Remelgado/", paste0("Trends_BD_mean_minmax_GTCCC", ".png"))

p <- plot_boxplot(df, main_title, y_axis, test_y = -0.01,fp)
p


