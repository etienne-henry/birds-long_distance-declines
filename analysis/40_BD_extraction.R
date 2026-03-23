################ Title: 00_explore  ################ 

## Author: Etienne G. Henry
## Date: 15 November 2023

# Initialization ----

## Import require ----
{
  require(tidyverse)
  require(sf)
  require(lubridate)
  require(grid)
  require(stringr)
  require(sfheaders)
  require(RColorBrewer)
  require(rnaturalearth)
  require(dggridR)
  require(raster)
  require(tidyterra)
  require(terra)
  require(exactextractr)
  require(ggpubr)
  require("readxl")
}



## Import data set ----


{
  ### THIS LAYER WAS CHANGED TO NOW FOLLOW DINERSTEIN ET AL. 2017 ###
  sahara_arabian <- sf::st_read(dsn="./data/GIS_layers/sahara_arabian_desert_simple.shp") |>
    st_transform(crs = "ESRI:54009")

  AE_flyway <- sf::st_read(dsn="./data/GIS_layers/st_area_50m.shp") |>
    sf::st_transform(crs = "ESRI:54009")
  
  ## Tracks 
  data_moll <-  sf::st_read(dsn="data/00_raw_data/tracking_data/ds_final_25MAY2022a.gpkg") |>
    dplyr::select(fix, sensor,species = sps, country, population = final_ds_id,id, f_bio_yr, period = bhvr1, dt, year, yday)
  
  # Import extractions functions
  source("./code/00_extraction_functions.R")
}

# I. Create spatial units polygons: country for NB ----

pop_BD <- data_moll |>
  sf::st_drop_geometry() |>
  dplyr::filter(f_bio_yr !=  "data_001_Cir_gal_ESP.a80423_bioyr_2011_2012" | yday >= 275 ) |>
  dplyr::group_by(population, country) |>
  dplyr::summarise(n = n()) |> # count number in each group
  dplyr::select(-n) |>
  dplyr::filter(country != "Kaliningrad")


AE_flyway <- AE_flyway |>
  group_by(NAME) |> 
  summarize(geometry = st_union(geometry))  |>
  dplyr::rename(country = NAME)


BD_pop_space_units <- dplyr::left_join(pop_BD,AE_flyway)

# Breeding season

bio_year <- str_split("data_001_Cir_gal_ESP.a80423_bioyr_2011_2012", "(?<=[:lower:])_(?=[:digit:])")[[1]][3]

n <- as.numeric(str_split(bio_year,"_")[[1]][1])
n_1 <- as.numeric(str_split(bio_year,"_")[[1]][2])

#st_write(obj = BD_pop_space_units, dsn = "./processed_data/breeding/shape_pop/41_BD_pop_country_space_units.shp")

## Import data ----

{
  erlob_trend_short <- read.csv("./data/ERLoB_2021/erlob_track_short.csv")|>
    # Delete Cic_cic_DEU trend stable, keep increasing according to PECBMS data (from index 89 in 2004 to 179 in 2016)
    
    dplyr::filter(population != "Cic_cic_DEU" | short_trend != "Stable")
  
  erlob_trend_short$short_trend <- factor(erlob_trend_short$short_trend,
                                          levels=c("Increasing","Stable","Fluctuating","Decreasing","Unknown" ))
  
  erlob_trend_short <- erlob_trend_short |>
    tidyr::separate(col = short_period, into = c("min", "max"), sep = "\\-")
  
  #Months of breeding season considered in the analysis 
  BD_months <- c("03","04","05","06","07","08")
  
  BD_pop_space_units <- st_read("./processed_data/40_breeding/shape_pop/41_BD_pop_country_space_units.shp") |> 
    # No trends for Italian Osprey
    dplyr::filter(population != "Pan_hal_ITA")
  
  #' Import extraction functions
  source("./code/00_extraction_functions.R")

}
# II. Habitat loss ----

# II.A. LCST ----

## a. Extract land cover fraction within each spatial unit ----

source("./code/41_BD_landcover_functions.R")

pop_BD <- unique(BD_pop_space_units$population)

spatial_units_hab <- data.frame()

for (l in pop_BD){
  
  cat(l, round(match(l,pop_BD)*100/length(pop_BD), digits=1),"%")
  
  #l <- "Acr_aru_CZE"
  
  one_pop <- BD_pop_space_units |>
    dplyr::filter(population == l)
  
  erlob_pop <- erlob_trend_short |>
    dplyr::filter(population == l)
  
  #trend_period <- as.numeric(seq(erlob_pop$min, erlob_pop$max))
  trend_period <- as.character(seq(1992, erlob_pop$max))
  
  for (year in trend_period){
    
    cat("\n",year,"\n")
    
    #year <- 2016
    
    ifelse(year %in% c("2016","2017","2018","2019"),
           raster <- terra::rast(paste0("./data/habitat_loss/ESA_CCI_LC/C3S-LC-L4-LCCS-Map-300m-P1Y-",
                                        as.character(year),
                                        "-v2.1.1.tif")),
           
           raster <- terra::rast(paste0("./data/habitat_loss/ESA_CCI_LC/ESACCI-LC-L4-LCCS-Map-300m-P1Y-",
                                        as.character(year),
                                        "-v2.0.7.tif")))
  
    one_pop_frac_hab <- extract_hab_per_pop(one_pop, raster, l, year)
    
    spatial_units_hab <- rbind(spatial_units_hab,one_pop_frac_hab)
  }
  
  spatial_units_hab <- spatial_units_hab |>
    dplyr::arrange(year) |>
    dplyr::mutate(value = round(value, digits = 8)) |>
    dplyr::mutate(year = as.numeric(year))
  
}

rm(one_pop_frac_hab,one_pop,raster,l,year,erlob_pop,trend_period)

# Save data
write.csv(spatial_units_hab, "./processed_data/breeding/habitat_loss/ESA_CCI_LC/42_BD_ESACCI_country_1992max.csv",row.names = F)

spatial_units_hab <- read.csv( "./processed_data/breeding/habitat_loss/ESA_CCI_LC/42_BD_ESACCI_country_1992max.csv")

## b. Filter for suitable habitats during breeding season ----

# BD habitat from Storchova2018

population_to_species <- read.csv2("./data/sps_list.csv")

BD_hab <- read.delim("./data/habitat_loss/classification/Storchova2018/life_history_characteristics_euro_birds.txt") |>
  dplyr::select(Latin = Species,
                Forest = Deciduous.forest,
                Forest = Coniferous.forest, 
                Forest = Woodland,
                Shrubland = Shrub, 
                Savannah = Savanna,
                Grassland = Tundra, 
                Grassland = Grassland, 
                Wetlands = Mountain.meadows, 
                Wetlands = Reed, 
                Wetlands = Swamps,
                Bare_areas = Desert, 
                Wetlands = Marine, 
                Wetlands = Freshwater,
                Bare_areas = Rocks, 
                Urban = Human.settlements) |>
  dplyr::filter(Latin %in% population_to_species$Latin)

# Oenanthe cypriaca 

oen_cyp <- data.frame(Latin = "Oenanthe cypriaca",
            cforest = 1, 
            shrub  = 1, 
            grassland = 1, 
            rocks = 1)

BD_hab <- bind_rows(BD_hab, oen_cyp) |>
  dplyr::replace(is.na(.), 0)
rm(oen_cyp)

crosswalk_hab_ESACCI <- readxl::read_excel("./data/habitat_loss/classification/Lumbierres_hab_ESACCI_crosswalk.xlsx") |>
  dplyr::mutate(ESA_CCI_code = as.character(ESA_CCI_code))

pop_BD <- unique(spatial_units_hab$population)

spatial_units_suitable_hab <- data.frame()

for (p in pop_BD){

  cat("\n",p, round(match(p,pop_BD)*100/length(pop_BD), digits=1),"%","\n")

  #p<- "Per_api_LTU"
  one_pop_hab <- spatial_units_hab |>
    dplyr::filter(population == p)
  
  pop <- sub("(.*?_.*?)_.*", "\\1", p)
  
  species <- population_to_species$Latin[population_to_species$Code == pop]
  
  habitats_BD_sps <- BD_hab |>
    dplyr::filter(Latin == species) |>
    tidyr::pivot_longer(!Latin, names_to = "habitats", values_to = "values") |>
    dplyr::filter(values == 1)
  
  
  habitats_BD_sps$habitats <- factor(habitats_BD_sps$habitats,
                                     levels = levels_hab,
                                     labels = labels_hab) 
  
  habitats_suit_BD <- unique(as.character(habitats_BD_sps$habitats))
  
  habitats_ESACCI <- crosswalk_hab_ESACCI |>
    dplyr::filter(Habitat %in% habitats_suit_BD) |>
    dplyr::filter(!is.na(ESA_CCI_code))
  
  habitats  <- habitats_ESACCI$ESA_CCI_code
  
  df_cover_frac_suit <- one_pop_hab |>
    dplyr::filter(as.character(ESACCI_code) %in% habitats )

  #df_cover_frac_suit <- df_cover_frac_suit[order(df_cover_frac_suit$ESACCI_code),]
  su_ESA_frac_hab_suit <- df_cover_frac_suit[order(df_cover_frac_suit$year,df_cover_frac_suit$ESACCI_code),]

  spatial_units_suitable_hab <- rbind(spatial_units_suitable_hab,su_ESA_frac_hab_suit)
}

rm(l,pop,pop_BD,one_pop_hab,su_ESA_frac_hab_suit,
   population_to_species,habitats_BD_IUCN,crosswalk_IUCN_ESACCI,spatial_units_hab)

#write.csv(spatial_units_suitable_hab, "./processed_data/breeding/habitat_loss/ESA_CCI_LC/43_BD_ESACCI_suit_country_1992max.csv",row.names = F)
#spatial_units_suitable_hab <- read.csv( "./processed_data/breeding/habitat_loss/ESA_CCI_LC/43_BD_ESACCI_suit_county_minmax.csv")


spatial_units_suitable_hab <- spatial_units_suitable_hab |>
  group_by(population, year) |>
  summarize(value = sum(value))
## c. Extract land cover suitability trends: glm(frac_suit_hab~year, family=binomial(link="logit") ) per spatial unit, per land cover class ----

list_pop <- unique(spatial_units_suitable_hab$population)

df_tot <- data.frame()
  
for (l in list_pop){

  cat("\n",l, round(match(l,list_pop)*100/length(list_pop), digits=1),"%","\n")
  
  #l <- "Apu_apu_DEU"
  one_pop <- spatial_units_suitable_hab |>
    dplyr::filter(population == l) 

  model <- glm(formula = value ~ year,  family=binomial(link="logit"), data = one_pop )
    
  coef <- as.numeric(coef(summary(model))[,'Estimate'][2])
    
  pvalue <- as.numeric(coef(summary(model))[,'Pr(>|z|)'][2])
    
  df <- data.frame(population = l, 
                   coef_glm = coef, 
                   pvalue = pvalue)
  df_tot <- bind_rows(df_tot, df)

}

#rm(df,pvalue,model, coef, imp_value, one_pop_hab, code, l , list_pop,one_pop, ESACCI,spatial_units_suitable_hab)


write.csv(df_tot, "./processed_data/breeding/habitat_loss/ESA_CCI_LC/44_BD_ESACCI_LCST_1992max.csv",row.names = F)


## d. Non weighted land use suitability trends ----

{
  df <- left_join(erlob_trend_short, df_tot) |>
    dplyr::rename(var = coef_glm,
                  trend = short_trend)
  
  main_title <- "Non weighted LCST during breeding period"
  y_axis <- "Coefficients from GLM 1992-max"
  
  path <- "./plots/breeding/habitat_loss/ESA_CCI_LC"
  
  fp <- file.path(path, paste0("BD_nw_LCST_1992max", ".png"))
  
  p <- plot_boxplot(df, main_title, y_axis, test_y = 0.02,fp)
  p
}

## e. Importance weighted land cover suitability trends ----

{
  df <- left_join(erlob_trend_short, impweighted_LCST) |>
    dplyr::rename(var = mean_coef_glm_imp_w,
                  trend = short_trend)
  
  main_title <- "Importance weighted LCST during breeding period"
  y_axis <- "Coefficients from GLM 1992-max"
  
  path <- "./plots/breeding/habitat_loss/ESA_CCI_LC"
  
  fp <- file.path(path, paste0("BD_impw_LCST_1992max", ".png"))
  
  p <- plot_boxplot(df, main_title, y_axis, test_y = -0.03,fp)
  p

}


# II.B. Tree canopy ----


## a. Extract mean tree canopy coverage per year and weight by ndays within each spatial unit ----

pop_BD <- unique(BD_pop_space_units$population)

#' Extraction of tree canopy density 
#' Remelgado et al. 2023

raster_tcc <- function(year_extract){
  raster <- terra::rast(paste0("./data/habitat_loss/canopy_density/GTCCC_Remelgado/GTCCC_canopyDensity/GTCCC-canopyDensity_",
                               as.character(year_extract),
                               "0000_300m.tif"))
  return(raster)
}

spatial_units_pp <- extract_wmean_peryear(list_pop = pop_BD, 
                                          pop_space_units = BD_pop_space_units,
                                          erlob_trend = erlob_trend_short,
                                          min = 1992,
                                          RASTER = raster_tcc,
                                          year_extract = "n")

# divide by 100 = pourcentage
spatial_units_pp$mean_w_var <- spatial_units_pp$mean_w_var /100

rm(raster_tcc,pop_BD)

#write.csv(spatial_units_pp, "./processed_data/breeding/habitat_loss/GTCCC/42_BD_GTCCC_country_1992max.csv",row.names = F)

spatial_units_pp <- read.csv("./processed_data/breeding/habitat_loss/GTCCC/42_BD_GTCCC_country_1992max.csv")

list_pop <- unique(spatial_units_pp$population)

spatial_units_pp <- select_minmax(list_pop = list_pop,
                                  erlob_trend =  erlob_trend_short, 
                                  spatial_units_year_var = spatial_units_pp)

## b. Extract canopy density trends: lm(tcc~year) ----
  
pop_tcc <- data.frame()

for (l in list_pop){
  
  cat("\n",l, round(match(l,list_pop)*100/length(list_pop), digits=1),"%","\n")
  
  one_pop <- spatial_units_pp |>
    dplyr::filter(population == l) 
  
  
  model <- glm(formula = mean_w_var ~ year,  family=binomial(link="logit"), data = one_pop )
  
  #model <- lm(formula = log(value) ~ year, data = one_pop_su_hab )
  
  coef <- as.numeric(coef(summary(model))[,'Estimate'][2])
  
  pvalue <- as.numeric(coef(summary(model))[,'Pr(>|z|)'][2])
  
  df <- data.frame(population = l, 
                   coef_glm = coef, 
                   pvalue = pvalue)
  pop_tcc <- bind_rows(pop_tcc, df)
  
}

#write.csv(pop_tcc, "./processed_data/breeding/habitat_loss/GTCCC/43_BD_GTCCC_country_minmax.csv",row.names = F)
#write.csv(pop_tcc, "./processed_data/breeding/habitat_loss/GTCCC/43_BD_GTCCC_country_1992max.csv",row.names = F)

df <- left_join(erlob_trend_short, pop_tcc) |>
  dplyr::rename(var = coef_glm,
                trend = short_trend)
rm(pop_tcc,coef,pvalue, model,one_pop,l,list_pop)
# Save plot
main_title <- "GTCCC in BD grounds"
y_axis <- "Coefficients from glm min-max"

fp <- file.path("./plots/breeding/habitat_loss/GTCCC_Remelgado/", paste0("Trends_BD_wmean_minmax_GTCCC", ".png"))

p <- plot_boxplot(df, main_title, y_axis, test_y = -0.01,fp)
p

## c. Extract canopy density mean ----

mean_tree <- spatial_units_pp |>
  dplyr::group_by(population) |>
  dplyr::summarise(mean_t = mean(mean_w_var))
#write.csv(mean_tree, "./processed_data/breeding/habitat_loss/GTCCC/44_BD_GTCCC_country_mean.csv",row.names = F)


# III. NDVI ---- 

## a. Start the loop ---- 

list_pop <- unique(BD_pop_space_units$population)

pop_year_month <- data.frame()

BD_months <- c("03","04","05","06","07","08")

start <- Sys.time()

for (l in list_pop){ 
  
  #l = "Cic_cic_PRT"
  cat("\n",l, round(match(l,list_pop)*100/length(list_pop), digits=1),"%","\n")
  
  one_pop <- BD_pop_space_units |>
    dplyr::filter(population == l)
  
  erlob_pop <- erlob_trend_short |>
    dplyr::filter(population == l)
  
  trend_period <- as.numeric(seq(erlob_pop$min, erlob_pop$max))
  
  for (y in trend_period){
    
    cat("\n", y, "\n")

    for (m in BD_months){
      
      
      #Import the corresponding raster
      # Import the raster corresponding to the specific year and month
      raster_path <- paste0("./data/NDVI/NDVI_month/", as.character(y), "_", m, "_NDVI.tif")

      raster_data <- tryCatch({
        raster <- terra::rast(raster_path)
        
        # Transform spatial units to match the raster's CRS
        spaceunits <- sf::st_transform(spaceunits, crs = terra::crs(raster))
        
        # Extract mean NDVI values within each spatial unit
        spaceunits[c("mean_su")] <- exactextractr::exact_extract(
          x = raster, 
          y = spaceunits, 
          fun = "mean",
          progress = FALSE
        )
        
        # Calculate mean of mean NDVI values 
        mean_ndvi <- mean(spaceunits$mean_su, na.rm = TRUE)
        
        # Create data frame with results for current population, year, and month
        data.frame(
          mean_ndvi = mean_ndvi,
          population = l,
          year = y,
          month = m
        )
        
      }, error = function(e) {
        # If error, return NA for this month and year
        data.frame(w_mean = NA, population = l, year = y, month = m)
      })
      
      
      pop_year_month <- rbind(pop_year_month,raster_data)
    }
  }
}
print( Sys.time() - start )
# 12 min

rm(df,spaceunits,one_pop,raster, m,y,trend_period,erlob_pop)

# Save data
write.csv(x = pop_year_month, file= "./processed_data/40_breeding/NDVI/41_BD_1992max_pop_year_month_NDVI.csv", row.names = F)
pop_year_month <- read.csv("./processed_data/40_breeding/NDVI/41_BD_1992max_pop_year_month_NDVI.csv")


pop_year_NDVI <- pop_year_month |>
  st_drop_geometry() |>
  dplyr::group_by(population, year) |>
  dplyr::summarise(mean_NDVI = mean(x= mean_ndvi,na.rm = TRUE)) |>
  dplyr::ungroup() |>
  dplyr::mutate(year = as.numeric(year))


## c. Extract NDVI rate trends: lm(mean_w_NDVI~year) ----

pop_year_NDVI <- select_minmax(list_pop = list_pop, 
                               erlob_trend = erlob_trend_short, 
                               spatial_units_year_var = pop_year_NDVI)

list_pop <- unique(pop_year_NDVI$population)

pop_NDVI <- data.frame()

for (l in list_pop){
  
  cat("\n",l, round(match(l,list_pop)*100/length(list_pop), digits=1),"%","\n")
  
  #l <- "Mil_mig_SVK"
  one_pop <- pop_year_NDVI |>
    dplyr::filter(population == l) 
  
  model <- lm(formula = mean_NDVI ~ year, data = one_pop )
  
  coef <- as.numeric(coef(summary(model))[,'Estimate'][2])
  
  pvalue <- as.numeric(coef(summary(model))[,'Pr(>|t|)'][1])
  
  df <- data.frame(population = l, 
                   coef_lm = coef, 
                   pvalue = pvalue)
  pop_NDVI <- bind_rows(pop_NDVI, df)
  
}

write.csv(x = pop_NDVI, file= "./processed_data/breeding/NDVI/42_BD_minmax_pop_NDVI.csv", row.names = F)

# Save plot
{
  df <- left_join(erlob_trend_short, pop_NDVI) |>
    dplyr::rename(var = coef_lm,
                  trend = short_trend)
  
  
  main_title <- "Annual NDVI during BD season"
  y_axis <- "Coefficients LR min-max"
  
  path <- "./plots/breeding/NDVI"
  
  fp <- file.path(path, paste0("Trends_BD_wmean_minmax_NTL", ".png"))
  
  p <- plot_boxplot(df, main_title, y_axis, test_y = 5,fp)
  p
  
}

# IV. HFP ----

## a. Extract land cover fraction within each spatial unit ----

pop_BD <- unique(BD_pop_space_units$population)

spatial_units_hfp <- data.frame()

for (l in pop_BD){
  
  cat(l, round(match(l,pop_BD)*100/length(pop_BD), digits=1),"%")
  
  #l <- "Acr_aru_CZE"
  
  one_pop <- BD_pop_space_units |>
    dplyr::filter(population == l)
  
  erlob_pop <- erlob_trend_short |>
    dplyr::filter(population == l)
  
  #year <- as.numeric(erlob_pop$max) - 1
  trend_period <- as.character(seq(2000, erlob_pop$max))
  
   for (year in trend_period){
     
     cat("\n",year,"\n")
     
     raster <- terra::rast(paste0("./data/human_footprint/hfp",
                                         as.character(year),
                                         ".tif"))
   
     d_sf <- one_pop |>
       st_transform(crs = crs(raster)) |>
       dplyr::mutate(population = l)
     
     mean_su <- data.frame(mean_hfp = exactextractr::exact_extract(x = raster , 
                                                                   y = d_sf, 
                                                                   fun = "mean",
                                                                   progress = FALSE))
     
     
     pop_mean <- data.frame(mean_hfp = mean(mean_su$mean_hfp, na.rm= TRUE)) 
     
     pop_mean <- pop_mean |>
       dplyr::mutate(population = l, year = year ) |>
       dplyr::select(population, year, mean_hfp)
     
     spatial_units_hfp <- rbind(spatial_units_hfp,pop_mean)
     }
  
  # raster <- terra::rast(paste0("./data/human_footprint/hfp",
  #                              as.character(year),
  #                              ".tif"))
  # 
  # d_sf <- one_pop |>
  #   st_transform(crs = crs(raster)) |>
  #   dplyr::mutate(population = l)
  # 
  # mean_su <- data.frame(mean_hfp = exactextractr::exact_extract(x = raster , 
  #                                                               y = d_sf, 
  #                                                               fun = "mean",
  #                                                               progress = FALSE))
  # 
  # pop_mean <- data.frame(mean_hfp = mean(mean_su$mean_hfp, na.rm= TRUE)) 
  # 
  # pop_mean <- pop_mean |>
  #   dplyr::mutate(population = l, year = year ) |>
  #   dplyr::select(population, year, mean_hfp)
  # 
  # spatial_units_hfp <- rbind(spatial_units_hfp,pop_mean)
  
  
}

# Save data
write.csv(spatial_units_hfp, "./processed_data/breeding/HFP/41_BD_2000max_pop_year_HFP.csv",row.names = F)
spatial_units_hfp <- read.csv( "./processed_data/breeding/HFP/41_BD_2000max_pop_year_HFP.csv")

## b. Extract hfp rate trends: lm(hfp_mean ~year) ----

list_pop <- unique(spatial_units_hfp$population)

pop_hfp <- data.frame()

for (l in list_pop){
  
  cat("\n",l, round(match(l,list_pop)*100/length(list_pop), digits=1),"%","\n")
  
  #l <- "Mil_mig_SVK"
  one_pop <- spatial_units_hfp |>
    dplyr::filter(population == l) 
  
  model <- lm(formula = mean_hfp ~ year, data = one_pop )
  
  coef <- as.numeric(coef(summary(model))[,'Estimate'][2])
  
  pvalue <- as.numeric(coef(summary(model))[,'Pr(>|t|)'][1])
  
  df <- data.frame(population = l, 
                   coef_lm = coef, 
                   pvalue = pvalue)
  pop_hfp <- bind_rows(pop_hfp, df)
  
}

# Save data
write.csv(pop_hfp, "./processed_data/breeding/HFP/42_BD_2000max_pop_trends_HFP.csv",row.names = F)
hfp <- read.csv("./processed_data/breeding/HFP/42_BD_2000max_pop_trends_HFP.csv")


## c. Extract hfp mean ----


spatial_units_hfp <- select_minmax(list_pop = list_pop,
                                  erlob_trend =  erlob_trend_short, 
                                  spatial_units_year_var = spatial_units_hfp)

hfp_mean <- spatial_units_hfp |>
  dplyr::group_by(population) |>
  dplyr::summarise(mean_hfp = mean(mean_hfp))
write.csv(hfp_mean, "./processed_data/breeding/HFP/43_BD_mean_HFP.csv",row.names = F)




df <- left_join(erlob_trend_short, hfp_mean) |>
  dplyr::rename(var = mean_hfp,
                trend = short_trend)

# Save plot 
main_title <- "Mean HFP during breeding period"
y_axis <- "mean"

path <- "./plots/breeding/HFP"

fp <- file.path(path, paste0("Mean_minmax_HFP", ".png"))

p <- plot_boxplot(df, main_title, y_axis, test_y = 10,fp)
p



# V. Rainfall ----

## a. Extract total precipitation per year within each spatial unit ----

pop_BD <- unique(BD_pop_space_units$population)

spatial_units_pp <- data.frame()

for (l in pop_BD){
  
  cat(l, round(match(l,pop_BD)*100/length(pop_BD), digits=1),"%")
  
  #l <- "Cuc_can_DNK"
  
  one_pop <- BD_pop_space_units |>
    dplyr::filter(population == l)
  
  erlob_pop <- erlob_trend_short |>
    dplyr::filter(population == l)
  
  trend_period <- as.numeric(seq(erlob_pop$min, erlob_pop$max))
  
  for (year in trend_period){
    
    cat("\n",year,"\n")
    
    #' Rainfall raster
    #' CRU TS4
    #' Source: 
    raster <- terra::rast(paste0("./data/climate/rainfall/cru_ts4_07_",
                                 as.character(year),
                                 "_pre.tif"))
    
    d_sf <- one_pop |>
      st_transform(crs = crs(raster)) |>
      dplyr::mutate(population = l)
    
    mean_su <- data.frame(mean_pre = exactextractr::exact_extract(x = raster , 
                                                                  y = d_sf, 
                                                                  fun = "mean",
                                                                  progress = FALSE))
    
    
    pop_mean <- data.frame(mean_pre =mean_su$mean_pre)
    
    pop_mean <- pop_mean |>
      dplyr::mutate(population = l, year = year ) |>
      dplyr::select(population, year, mean_pre)
    
    spatial_units_pp <- rbind(spatial_units_pp,pop_mean)
  }
  
  spatial_units_pp <- spatial_units_pp |>
    dplyr::arrange(year) |>
    dplyr::mutate(mean_pre = round(mean_pre, digits = 8)) |>
    dplyr::mutate(year = as.numeric(year))
  
}

# Save data
write.csv(spatial_units_pp, "./processed_data/breeding/climate/rainfall/41_minmax_pop_year_rainfall.csv",row.names = F)
spatial_units_pp <- read.csv( "./processed_data/breeding/climate/rainfall/41_BD_minmax_pop_year_rainfall.csv")


## b. Extract precipitation rate trends: lm(pre_med~year) ----

list_pop <- unique(spatial_units_pp$population)

pop_rain <- data.frame()

for (l in list_pop){
  
  cat("\n",l, round(match(l,list_pop)*100/length(list_pop), digits=1),"%","\n")
  
  #l <- "Mil_mig_SVK"
  one_pop <- spatial_units_pp |>
    dplyr::filter(population == l) 
  
  model <- lm(formula = mean_pre ~ year, data = one_pop )
  
  coef <- as.numeric(coef(summary(model))[,'Estimate'][2])
  
  pvalue <- as.numeric(coef(summary(model))[,'Pr(>|t|)'][1])
  
  df <- data.frame(population = l, 
                   coef_lm = coef, 
                   pvalue = pvalue)
  pop_rain <- bind_rows(pop_rain, df)
  
}

# Save

write.csv(pop_rain, "./processed_data/breeding/climate/rainfall/42_BD_minmax_annualrainfall_trends.csv",row.names = F)

pop_rain <- read.csv("./processed_data/breeding/climate/rainfall/42_BD_minmax_annualrainfall_trends.csv")

df <- left_join(erlob_trend_short, pop_rain) |>
  dplyr::rename(var = coef_lm,
                trend = short_trend)

# Save plot
main_title <- "Mean annual rainfall trends over BD grounds"
y_axis <- "Coefficients from LR min-max"

fp <- file.path("./plots/breeding/climate/rainfall/", paste0("BD_trends_annualrainfall_minmax_lm.csv", ".png"))

p <- plot_boxplot(df, main_title, y_axis, test_y = -20,fp)
p

# V.b Temperature ----

list_pop <- unique(BD_pop_space_units$population)

pop_year_month <- data.frame()

BD_months <- c("03","04","05","06","07","08")

start <- Sys.time()

for (l in list_pop){ 
  
  #l = "Cic_cic_PRT"
  cat("\n",l, round(match(l,list_pop)*100/length(list_pop), digits=1),"%","\n")
  
  one_pop <- BD_pop_space_units |>
    dplyr::filter(population == l)
  
  erlob_pop <- erlob_trend_short |>
    dplyr::filter(population == l)
  
  trend_period <- as.numeric(seq(erlob_pop$min, erlob_pop$max))
  
  for (y in trend_period){
    
    cat("\n", y, "\n")
    
    for (m in BD_months){
      
      
      #Import the corresponding raster
      # Import the raster corresponding to the specific year and month
      raster_path <- paste0("./data/climate/temperature/cru_ts4_07_", as.character(y), "_", m, "_tmp.tif")
      
      raster_data <- tryCatch({
        raster <- terra::rast(raster_path)
        
        # Transform spatial units to match the raster's CRS
        spaceunits <- sf::st_transform(spaceunits, crs = terra::crs(raster))
        
        # Extract mean NDVI values within each spatial unit
        spaceunits[c("mean_su")] <- exactextractr::exact_extract(
          x = raster, 
          y = spaceunits, 
          fun = "mean",
          progress = FALSE
        )
        
        # Calculate mean of mean NDVI values 
        mean_tmp <- mean(spaceunits$mean_su, na.rm = TRUE)
        
        # Create data frame with results for current population, year, and month
        data.frame(
          mean_tmp = mean_tmp,
          population = l,
          year = y,
          month = m
        )
        
      }, error = function(e) {
        # If error, return NA for this month and year
        data.frame(mean_tmp = NA, population = l, year = y, month = m)
      })
      
      
      pop_year_month <- rbind(pop_year_month,raster_data)
    }
  }
}
print( Sys.time() - start )
# 12 min

rm(df,spaceunits,one_pop,raster, m,y,trend_period,erlob_pop)

# Save data
write.csv(x = pop_year_month, file= "./processed_data/40_breeding/climate/temperature/41_BD_minmax_pop_year_month_tmp.csv", row.names = F)
pop_year_month <- read.csv("./processed_data/40_breeding/climate/temperature/41_BD_minmax_pop_year_month_tmp.csv")


pop_year_tmp <- pop_year_month |>
  st_drop_geometry() |>
  dplyr::group_by(population, year) |>
  dplyr::summarise(sum_tmp = sum(x= mean_tmp,na.rm = TRUE)) |>
  dplyr::ungroup() |>
  dplyr::mutate(year = as.numeric(year))


## c. Extract NDVI rate trends: lm(mean_w_NDVI~year) ----

pop_year_tmp <- select_minmax(list_pop = list_pop, 
                               erlob_trend = erlob_trend_short, 
                               spatial_units_year_var = pop_year_tmp)

list_pop <- unique(pop_year_tmp$population)

pop_tmp <- data.frame()

for (l in list_pop){
  
  cat("\n",l, round(match(l,list_pop)*100/length(list_pop), digits=1),"%","\n")
  
  #l <- "Mil_mig_SVK"
  one_pop <- pop_year_tmp |>
    dplyr::filter(population == l) 
  
  model <- lm(formula = sum_tmp ~ as.numeric(year), data = one_pop )
  
  coef <- as.numeric(coef(summary(model))[,'Estimate'][2])
  
  pvalue <- as.numeric(coef(summary(model))[,'Pr(>|t|)'][1])
  
  df <- data.frame(population = l, 
                   coef_lm = coef, 
                   pvalue = pvalue)
  pop_tmp <- bind_rows(pop_tmp, df)
  
}

write.csv(x = pop_tmp, file= "./processed_data/40_breeding/climate/temperature/42_BD_minmax_pop_tmp.csv", row.names = F)


# VI. scPDSI ----

## a. Start the extraction loop  ----

list_pop <- unique(BD_pop_space_units$population)
pop_year_month <- data.frame()

for (l in list_pop){ 
  
  #l = "Cir_gal_ESP"
  cat("\n",l, round(match(l,list_pop)*100/length(list_pop), digits=1),"%","\n")
  
  one_pop <- BD_pop_space_units |>
    dplyr::filter(population == l)
  
  erlob_pop <- erlob_trend_short |>
    dplyr::filter(population == l)
  
  trend_period <- as.numeric(seq(erlob_pop$min, erlob_pop$max))
  
  for (y in trend_period){
    
    #y = 2016
    
    for (m in BD_months){
      
      #m = "10"
      
      cat("\n",y,"\n",m,"\n")
      
      #Import raster
      raster <- terra::rast(paste0("./data/climate/drought/scPDSI_cru_ts4_",
                                   paste0(y,sep="-",m),
                                   ".tif"))
      
      one_pop <- one_pop |>
        sf::st_transform(crs(raster))
      
      one_pop[c("mean_scPDSI")] <- exactextractr::exact_extract(x = raster,
                                                                y = one_pop,
                                                                fun = c('mean'),
                                                                progress = FALSE)
      
      df <- data.frame(population = l) |>
        dplyr::mutate(year = y,
                      month = m,
                      mean_scPDSI = one_pop$mean_scPDSI )
      
      pop_year_month <- rbind(pop_year_month,df)
    }
  }
}
print( Sys.time() - start )

# Save 
write.csv(x = pop_year_month, file= "./processed_data/breeding/climate/drought/41_BD_minmax_pop_year_scPDSI.csv", row.names = F)
pop_year_month <- read.csv(file= "./processed_data/breeding/climate/drought/41_BD_minmax_pop_year_scPDSI.csv")

pop_year_scPDSI <- pop_year_month |>
  dplyr::group_by(population, year) |>
  dplyr::summarise(mean_scPDSI = mean(x= mean_scPDSI,na.rm = TRUE)) |>
  dplyr::ungroup() |>
  dplyr::mutate(year = as.numeric(year))

## b. Extract drought intensity trends: lm(mean_scPDSI~year) ----

list_pop <- unique(pop_year_scPDSI$population)

pop_scPDSI <- data.frame()

for (l in list_pop){
  
  cat("\n",l, round(match(l,list_pop)*100/length(list_pop), digits=1),"%","\n")
  
  #l <- "Cir_gal_ESP"
  one_pop <- pop_year_scPDSI |>
    dplyr::filter(population == l) 
  
  model <- lm(formula = mean_scPDSI ~ year, data = one_pop )
  
  coef <- as.numeric(coef(summary(model))[,'Estimate'][2])
  
  pvalue <- as.numeric(coef(summary(model))[,'Pr(>|t|)'][1])
  
  df <- data.frame(population = l, 
                   coef_lm_scPDSI = coef, 
                   pvalue = pvalue)
  pop_scPDSI <- bind_rows(pop_scPDSI, df)
  
}

# Save data
write.csv(x = pop_scPDSI, file= "./processed_data/breeding/climate/drought/42_BD_minmax_trends_scPDSI.csv", row.names = F)

df <- left_join(erlob_trend_short, pop_scPDSI) |>
  dplyr::rename(var = coef_lm_scPDSI,
                trend = short_trend)

# Save plot
main_title <- "Mean annual scPDSI trends over BD grounds"
y_axis <- "Coefficients from LR min-max"

fp <- file.path("./plots/breeding/climate/drought/", paste0("BD_trends_scPDSI_NB_minmax_lm.csv", ".png"))

p <- plot_boxplot(df, main_title, y_axis, test_y = -0.25,fp)
p

# VII. Hunting ----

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

  pop_mean <- data.frame(mean_hunt = mean_su$mean_hunt) 
  
  pop_mean <- pop_mean |>
    dplyr::mutate(population = l ) |>
    dplyr::select(population, mean_hunt)
  
  spatial_units_hunt <- rbind(spatial_units_hunt,pop_mean)
  
}               
write.csv(x = spatial_units_hunt, file= "./processed_data/breeding/hunting/41_BD_hunting.csv", row.names = F)


## b. Relationship to population trends ----


df <- left_join(erlob_trend_short, spatial_units_hunt) |>
  dplyr::rename(var = mean_hunt,
                trend = short_trend)


# Save plot 
main_title <- "Relative hunting risk during BD season"
y_axis <- "Weighted mean"

path <- "./plots/breeding/hunting"

fp <- file.path(path, paste0("BD_Relative_huntingrisk_mean", ".png"))

p <- plot_boxplot(df, main_title, y_axis, test_y = 0.80,fp)
p


# VIII. Agricultural intensification ----

## a. Extract "country" use of intrants ----

# Unique populations
pop_BD <- unique(BD_pop_space_units$population)

# Initialize empty dataframe to store results
pop_year_ag <- data.frame()

# Loop through each population
for (l in pop_BD) {
  
  # Filter data for the current population
  one_pop <- BD_pop_space_units |>
    filter(population == l)
  
  erlob_pop <- erlob_trend_short |>
    filter(population == l)
  
  # Get trend period
  trend_period <- seq(erlob_pop$min, erlob_pop$max)
  
  # Loop through each year in the trend period
  for (y in trend_period) {
    
    cat(l, round(match(l, pop_BD) * 100 / length(pop_BD), 1), "%", "\nProcessing year:", y, "\n")
    
    # Load fertilizer and pesticide raster files for the current year
    raster_fert <- rast(paste0("./data/ag_intensification/Inputs_FertilizersNutrient_E_All_Data_(Normalized)/fertilizer_perarea_", y, ".tif"))
    raster_pest <- rast(paste0("./data/ag_intensification/Inputs_Pesticides_Use_E_All_Data_(Normalized)/pesticides_perarea_", y, ".tif"))
    
    # Calculate mean fertilizer and pesticide values for the current population
    pop_ag <- data.frame(
      mean_fert = exact_extract(raster_fert, one_pop, fun = "mean", progress = FALSE),
      mean_pest = exact_extract(raster_pest, one_pop, fun = "mean", progress = FALSE)
    )
    
    # Add population and year information
    pop_ag <- pop_ag |>
      mutate(population = l, year = y) |>
      select(population, year, mean_fert, mean_pest)
    
    # Append results to the main dataframe
    pop_year_ag <- bind_rows(pop_year_ag, pop_ag)
  }
}

# Calculate mean intrants (fertilizer and pesticide)
pop_year_ag <- pop_year_ag |>
  mutate(mean_intrants = (mean_fert + mean_pest) / 2)

# Save the results to a CSV file
write.csv(pop_year_ag, file = "./processed_data/breeding/ag_intensification/41_BD_minmax_pop_year_intrants.csv", row.names = FALSE)
pop_year_ag <- read.csv("./processed_data/breeding/ag_intensification/41_BD_minmax_pop_year_intrants.csv")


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
    filter(population == l) 
  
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
  pop_ag <- bind_rows(pop_ag, df)
}

# Calculate mean coefficient for fertilizer and pesticide
pop_ag <- pop_ag |>
  mutate(mean_coef = (coef_fert + coef_pest) / 2)

# Save the trend results to a CSV file
write.csv(pop_ag, file = "./processed_data/breeding/ag_intensification/42_BD_minmax_trends_intrants.csv", row.names = FALSE)

## c. Extract agricultural intensity means ----

mean_ag <- pop_year_ag |>
  dplyr::group_by(population) |>
  dplyr::summarise(mean_fert = mean(mean_fert),
                   mean_pest = mean(mean_pest))
  
write.csv(mean_ag, file = "./processed_data/breeding/ag_intensification/43_BD_mean_intrants.csv", row.names = FALSE)




# Merge trend data with the erlob trend data
df <- left_join(erlob_trend_short, mean_ag) |>
  rename(var = mean_pest, trend = short_trend)

# Define plot parameters
main_title <- "Mean fertilizers use/SAU over BD grounds"
y_axis <- "Mean"
fp <- file.path("./plots/breeding/ag_intensification/", "BD_mean_fert.png")

# Plot the results
p <- plot_boxplot(df, main_title, y_axis, test_y = -5, fp)
print(p)


# IX. Powerlines ----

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

# End ----
rm(list = ls())
graphics.off()

