# 12. Tree canopy ----

## a. Extract mean tree canopy coverage per year and weight by ndays within each spatial unit ----

# List population
pop_winter <- unique(winter_pop_space_units$population)

# Extraction of tree canopy density from Remelgado et al. 2023
raster_tcc <- function(year_extract){
  raster <- terra::rast(paste0("data/00_raw_data/habitat_loss/canopy_density/GTCCC_Remelgado/GTCCC_canopyDensity/GTCCC-canopyDensity_",
                               as.character(year_extract),
                               "0000_300m.tif"))
  return(raster)
}


# Initialize an empty data frame to store the results
pop_year_tree <- data.frame()

# Loop over each population in the list
for (l in pop_winter) {
  cat(l, round(match(l, pop_winter) * 100 / length(pop_winter), digits=1), "%", "\n")  # Print progress
  
  # Filter spatial units for the current population
  one_pop <- winter_pop_space_units |>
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
    year <- y - 1
    
    if(year != 1991) {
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
      
      # Include the day presence weight for weighted mean calculation
      mean_su$day_presence_w <- d_sf$day_presence_w
        
      # Calculate the mean and weighted mean of the extracted values
      pop_mean <- data.frame(
        population = l,
        year = year,
        mean_var = mean(mean_su$mean_var, na.rm = TRUE),
        mean_w_var = weighted.mean(mean_su$mean_var, mean_su$day_presence_w, na.rm = TRUE))
      
    } else {
      pop_mean <- data.frame(
        population = l, 
        year = year, 
        mean_var = NA, 
        mean_w_var = NA)
    }     
  }
  # Append the results to the main data frame
  pop_year_tree <- rbind(pop_year_tree, pop_mean)
  }
  
# Arrange the results by year and format the numeric values
pop_year_tree <- pop_year_tree |>
  dplyr::arrange(year) |>
  dplyr::mutate(mean_var = round(mean_var, digits = 8),
                mean_w_var = round(mean_w_var, digits = 8)) |>
  dplyr::mutate(year = as.numeric(year))

pop_year_tree$mean_w_var <- pop_year_tree$mean_w_var /100

# Save intermediate data
#write.csv(pop_year_tree, "data/01_derived_data/10_winter/habitat_loss/GTCCC/12_grid4_pop_1992max_GTCCC.csv",row.names = F)
pop_year_tree <- read.csv( "data/01_derived_data/10_winter/habitat_loss/GTCCC/12_grid4_pop_1992max_GTCCC.csv")

# divide by 100 = pourcentage
pop_year_tree$mean_w_var <- pop_year_tree$mean_w_var /100

# Select period over which we want to calculate trends
pop_year_tree_minmax <- select_minmax_trend(
  list_pop = pop_winter,
  erlob_trend_df = erlob_trend, 
  trend = "erlob_short",
  spatial_units_year_var = pop_year_tree)

## b. Extract canopy density trends: lm(tcc~year) ----

# Start loop
pop_tcc <- data.frame()

for (l in pop_winter){
  
  cat("\n",l, round(match(l,pop_winter)*100/length(pop_winter), digits=1),"%","\n")
  
  one_pop <- pop_year_tree |>
    dplyr::filter(population == l) 
  
  model <- glm(formula = mean_w_var ~ year,  family=binomial(link="logit"), data = one_pop )
    
  coef <- as.numeric(coef(summary(model))[,'Estimate'][2])
  
  pvalue <- as.numeric(coef(summary(model))[,'Pr(>|z|)'][2])
  
  df <- data.frame(population = l, 
                   coef_glm = coef, 
                   pvalue = pvalue)
  pop_tcc <- dplyr::bind_rows(pop_tcc, df)
  
}

# Save final data 1
write.csv(pop_tcc, "data/01_derived_data/10_winter/habitat_loss/GTCCC/13_grid4_pop_minmax_GTCCC.csv",row.names = F)

## c. Extract canopy density mean across all populations ----

mean_tree <- pop_year_tree_minmax |>
  dplyr::group_by(population) |>
  dplyr::summarize(mean_pops = mean(mean_w_var),
            sd_pops = sd(mean_w_var))

# Save final data 2
write.csv(mean_tree, "data/01_derived_data/10_winter/habitat_loss/GTCCC/14_grid4_pop_mean_GTCCC.csv",row.names = F)

# d. Plot boxplot ----

df <- dplyr::left_join(erlob_trend, pop_tcc) |>
  dplyr::rename(var = coef_glm,
                trend = short_trend)

# Save plot
main_title <- "GTCCC in NB grounds"
y_axis <- "Coefficients from glm 1992-max"

fp <- file.path("figures/10_winter/habitat_loss/GTCCC/", paste0("Trends_wmean_1992max_NB_GTCCC", ".png"))

p <- plot_boxplot(df, main_title, y_axis, test_y = -0.05,fp)
p

## e. Song et al. 2018, change in tree canopy 1982-2016  ----

spatial_units_pp <- data.frame()
raster <- terra::rast("data/00_raw_data/habitat_loss/canopy_density/Song_1982_2016/Tree_canopy_change_1982-2016.tif")

for (l in pop_winter){
  
  cat(l, round(match(l,pop_winter)*100/length(pop_winter), digits=1),"%")

  one_pop <- winter_pop_space_units |>
    dplyr::filter(population == l)
  
  mean_su <- data.frame(mean_tcc = exactextractr::exact_extract(x = raster , 
                                                                y = one_pop, 
                                                                fun = "mean",
                                                                progress = FALSE))
  
  mean_su$day_presence_w <- one_pop$day_presence_w
  
  pop_mean <- data.frame(mean_tcc = mean(mean_su$mean_tcc, na.rm= TRUE),
                         mean_w_tcc = weighted.mean(mean_su$mean_tcc, mean_su$day_presence_w, na.rm = TRUE)) 
  
  pop_mean <- pop_mean |>
    dplyr::mutate(population = l) |>
    dplyr::select(population, mean_tcc,mean_w_tcc)
  
  spatial_units_pp <- rbind(spatial_units_pp,pop_mean)
    
}

df <- spatial_units_pp
df <- dplyr::left_join(erlob_trend, df)

anova = aov(mean_w_tcc~long_trend, data = df |> 
  dplyr::filter(long_trend != "Fluctuating"))

my_comparisons <- list(c("Increasing","Stable"),c("Stable","Decreasing"),c("Increasing","Decreasing"))
