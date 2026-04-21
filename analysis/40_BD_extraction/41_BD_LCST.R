# 41. Breeding Land Cover Suitability Trends ----

## a. Extract land cover fraction within each spatial unit ----

# List population
pop_BD <- unique(BD_pop_space_units$population)

# Start loop
spatial_units_hab <- data.frame()

for (p in pop_BD){
  
  cat(p, round(match(p,pop_BD)*100/length(pop_BD), digits=1),"%")

  one_pop <- BD_pop_space_units |>
    dplyr::filter(population == p)

  erlob_pop <- erlob_trend |>
    dplyr::filter(population == p)

  max_p <- as.numeric(max(erlob_pop$erlob_short_max, erlob_pop$pecbms_max, na.rm=T))

  trend_period <- as.character(seq(1992, max_p))
  
  for (year in trend_period){
    
    cat("\n",year,"\n")
    
    ifelse(year %in% c("2016","2017","2018","2019"),
           raster <- terra::rast(paste0("data/00_raw_data/habitat_loss/ESA_CCI_LC/C3S-LC-L4-LCCS-Map-300m-P1Y-",
                                        as.character(year),
                                        "-v2.1.1.tif")),
           
           raster <- terra::rast(paste0("data/00_raw_data/habitat_loss/ESA_CCI_LC/ESACCI-LC-L4-LCCS-Map-300m-P1Y-",
                                        as.character(year),
                                        "-v2.0.7.tif")))
  
    frac_su <- exactextractr::exact_extract(x = raster, 
                                            y= one_pop,
                                            fun = "frac",
                                            progress = F)
    
    su_ESA_hab <- frac_su |>
      dplyr::mutate(spatial_u = seqnum) |>
      tidyr::pivot_longer(!spatial_u)  |>
      tidyr::separate(name, c("frac", "ESACCI_code"), "_") |>
      dplyr::select(-frac)
    
    su_ESA_hab$value <-   round(su_ESA_hab$value, digits = 8)
    
    pop_year_su_ESA_hab <- su_ESA_hab |>
      dplyr::mutate(population = p, year = year ) |>
      dplyr::select(population, year, spatial_u, ESACCI_code, value)
        
    spatial_units_hab <- rbind(spatial_units_hab,pop_year_su_ESA_hab)
  }
  
  spatial_units_hab <- spatial_units_hab |>
    dplyr::arrange(year) |>
    dplyr::mutate(value = round(value, digits = 8)) |>
    dplyr::mutate(year = as.numeric(year))
  
}

# Save intermediate step
write.csv(spatial_units_hab, "data/01_derived_data/40_breeding/habitat_loss/ESA_CCI_LC/42_BD_ESACCI_country_1992max.csv",row.names = F)

## b. Filter for breeding suitable habitats ----
spatial_units_hab <- read.csv( "data/01_derived_data/40_breeding/habitat_loss/ESA_CCI_LC/42_BD_ESACCI_country_1992max.csv")

# Correspondance between population to species
population_to_species <- read.csv2('data/00_raw_data/species/population_to_species.csv')

# Import BD habitats from Storchova2018
BD_hab <- read.delim("data/00_raw_data/habitat_loss/classification/Storchova2018/life_history_characteristics_euro_birds.txt") |>
  dplyr::mutate(
    Forest = pmax(Deciduous.forest, Coniferous.forest, Woodland, na.rm = TRUE),
    Shrubland = Shrub,
    Savannah = Savanna,
    Grassland = pmax(Tundra, Grassland, na.rm = TRUE),
    Wetlands = pmax(Mountain.meadows, Reed, Swamps, Marine, Freshwater, na.rm = TRUE),
    Bare_areas = pmax(Desert, Rocks, na.rm = TRUE),
    Urban = Human.settlements) |>
  dplyr::select(
    Latin = Species,
    Forest, Shrubland, Savannah, Grassland,
    Wetlands, Bare_areas, Urban) |>
  dplyr::filter(Latin %in% population_to_species$Latin)

# Oenanthe cypriaca 
oen_cyp <- data.frame(Latin = "Oenanthe cypriaca",
            Forest = 1, 
            Shrubland  = 1, 
            Grassland = 1, 
            Bare_areas = 1)

BD_hab <- dplyr::bind_rows(BD_hab, oen_cyp)
BD_hab[is.na(BD_hab)] <- 0

# Crosswalk between ESA CCI Land Cover classes and habitat classification
crosswalk_hab_ESACCI <- readxl::read_excel("data/00_raw_data/habitat_loss/classification/Lumbierres_hab_ESACCI_crosswalk.xlsx") |>
  dplyr::mutate(ESA_CCI_code = as.character(ESA_CCI_code))

# Start loop
su_suit_hab <- data.frame()

for (p in pop_BD){

  cat("\n",p, round(match(p,pop_BD)*100/length(pop_BD), digits=1),"%","\n")

  one_pop_hab <- spatial_units_hab |>
    dplyr::filter(population == p)
  
  pop <- sub("(.*?_.*?)_.*", "\\1", p)
  
  species <- population_to_species$Latin[population_to_species$Code == pop]
  
  habitats_BD_sps <- BD_hab |>
    dplyr::filter(Latin == species) |>
    tidyr::pivot_longer(!Latin, names_to = "habitats", values_to = "values") |>
    dplyr::filter(values == 1)
  
  habitats_BD_sps$habitats <- factor(habitats_BD_sps$habitats) 
  
  habitats_suit_BD <- unique(as.character(habitats_BD_sps$habitats))
  
  habitats_ESACCI <- crosswalk_hab_ESACCI |>
    dplyr::filter(Habitat %in% habitats_suit_BD) |>
    dplyr::filter(!is.na(ESA_CCI_code))
  
  habitats  <- habitats_ESACCI$ESA_CCI_code
  
  df_cover_frac_suit <- one_pop_hab |>
    dplyr::filter(as.character(ESACCI_code) %in% habitats )

  su_ESA_frac_hab_suit <- df_cover_frac_suit[order(df_cover_frac_suit$year,df_cover_frac_suit$ESACCI_code),]

  su_suit_hab <- rbind(su_suit_hab,su_ESA_frac_hab_suit)
}

pop_suit_hab <- su_suit_hab |>
  dplyr::group_by(population, year) |>
  dplyr::summarize(value = sum(value)) |>
  dplyr::arrange(population, year)

# Save intermediate step
write.csv(pop_suit_hab, "data/01_derived_data/40_breeding/habitat_loss/ESA_CCI_LC/43_BD_ESACCI_suit_country_1992max.csv",row.names = F)

# Select period over which we want to calculate trends
pop_suit_hab_minmax <- select_minmax_trend(
  list_pop = pop_BD,
  erlob_trend_df = erlob_trend,
  trend = "erlob_short",
  spatial_units_year_var = pop_suit_hab)

# Save intermediate data
write.csv(pop_suit_hab_minmax, "data/01_derived_data/40_breeding/habitat_loss/ESA_CCI_LC/43_BD_ESACCI_suit_country_minmax.csv",row.names = F)
pop_suit_hab_minmax <- read.csv( "data/01_derived_data/40_breeding/habitat_loss/ESA_CCI_LC/43_BD_ESACCI_suit_county_minmax.csv")

## c. Extract land cover suitability trends: glm(frac_suit_hab~year, family=binomial(link="logit") ) per spatial unit, per land cover class ----

# Start loop
df_tot <- data.frame()
  
for (l in pop_BD){

  cat("\n",l, round(match(l,pop_BD)*100/length(pop_BD), digits=1),"%","\n")
  
  one_pop <- pop_suit_hab |>
    dplyr::filter(population == l) 

  model <- glm(formula = value ~ year,  family=binomial(link="logit"), data = one_pop )
    
  coef <- as.numeric(coef(summary(model))[,'Estimate'][2])
    
  pvalue <- as.numeric(coef(summary(model))[,'Pr(>|z|)'][2])
    
  df <- data.frame(population = l, 
                   coef_glm = coef, 
                   pvalue = pvalue)
  df_tot <- dplyr::bind_rows(df_tot, df)

}

# Save final data
write.csv(df_tot, "data/01_derived_data/40_breeding/habitat_loss/ESA_CCI_LC/44_BD_ESACCI_LCST_1992max.csv",row.names = F)

## d. Plot boxplot ----

df <- dplyr::left_join(erlob_trend, df_tot) |>
  dplyr::rename(var = coef_glm,
                trend = short_trend)

main_title <- "Non weighted LCST during breeding period"
y_axis <- "Coefficients from GLM 1992-max"

path <- "figures/40_breeding/habitat_loss/ESA_CCI_LC"

fp <- file.path(path, paste0("BD_nw_LCST_minmax", ".png"))

p <- plot_boxplot(df, main_title, y_axis, test_y = 0.025,fp)

