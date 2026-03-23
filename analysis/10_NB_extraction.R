################ Title: 10_winter_extraction  ################ 

## Author: Etienne G. Henry
## Date: 15 November 2023

# Initialization ----

## Import libraries ----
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
  require(readxl)
  require(gridExtra)
  `%notin%` <- Negate(`%in%`)
}



## Raw data ----


{
  ### THIS LAYER WAS CHANGED TO NOW FOLLOW DINERSTEIN ET AL. 2017 ###
  sahara_arabian <- sf::st_read(dsn="./data/GIS_layers/sahara_arabian_desert_simple.shp") |>
    sf::st_transform(crs = "ESRI:54009")

  AE_flyway <- sf::st_read(dsn="./data/GIS_layers/st_area_50m.shp") |>
    sf::st_transform(crs = "ESRI:54009")
  
  #AE_flyway_WGS84 <- sf::st_read(dsn="./data/GIS_layers/st_area_50m.shp") |>
  #  st_transform(crs = "epsg:4326")

  # Croping box
  #box <- c(xmin = -30, ymin = -36, xmax = 62, ymax = 74)

  # Construct grid 
  #grids_6 <- dgconstruct(res=6)
  #grids_6 <-  dgearthgrid(grids_6)
  #grids_6_crop <- st_crop(grids_6,box)
  
  #grids_6_WGS84 <- sf::st_read(dsn="./data/grids/grids_6_WGS84_crop.shp")
  
  grids_6_moll <- sf::st_read(dsn="./data/grids/grids_6_WGS84_crop.shp") |>
    sf::st_transform(crs = "ESRI:54009")
  
  ## Tracks points Mollweid projection
  data_moll <-  sf::st_read(dsn="data/00_raw_data/tracking_data/ds_final_25MAY2022a.gpkg") |>
    dplyr::select(fix, sensor,species = sps, population = final_ds_id,id, f_bio_yr, period = bhvr1, dt, year, yday) |>
    sf::st_transform(crs = "ESRI:54009")
  
  # Import extractions functions
  source("./code/00_extraction_functions.R")
  
}

# Lambert azimuthal equal-area projection PROJ WKT
# Center latitude: 11.99º N
# Center longitude: 16.17º E
# --> st_transform(crs = '+proj=laea +lon_0=16.17 +lat_0=11.99 +datum=WGS84 +units=m +no_defs')

# I. Create spatial units polygons ----

data_wint <- data_moll |>
  dplyr::filter(period == "winter")
rm(data_moll)


# Filter for tracks that have 1 point
# weak_tracks <- data_wint |>
#   sf::st_drop_geometry() |>
#   dplyr::group_by(f_bio_yr) |>
#   dplyr::summarise(n= n()) |>
#   dplyr::filter(n <= 2)
# weak_tracks <- weak_tracks$f_bio_yr
# 
# # n =  tracks
# data_wint <- data_wint |>
#   dplyr::filter(f_bio_yr %notin% weak_tracks)
# rm(weak_tracks)

# Start the loop
su_moll <- grids_6_moll

pop_winter <- unique(data_wint$population)

winter_pop_space_units <- data.frame()


if(st_crs(data_wint) != st_crs(su_moll)){
  data_wint <- data_wint |>
    st_transform(st_crs(su_moll))
  
}
       
start <- Sys.time()

for (l in pop_winter){
  
  #l = "Acr_aru_CZE"
  
  cat(l, round(match(l,pop_winter)*100/length(pop_winter), digits=1),"%")
  
  one_pop <- data_wint |>
    dplyr::filter(population == l)
 
  d_sf <- isolate_pop_space_units(one_pop, su_moll)
  
  d_sf <- d_sf |>
    dplyr::mutate(population = l)
  
  winter_pop_space_units <- rbind(winter_pop_space_units,d_sf) 

}

print( Sys.time() - start )

# Save shape file

sf::write_sf(obj = winter_pop_space_units,
         dsn = "./processed_data/10_winter/shape_hex/1_winter_pop_grid6_space_units.shp",
         delete_layer = T) 
rm(winter_pop_space_units)


## Import data ----

{
  erlob_trend_short <- read.csv("./data/ERLoB_2021/erlob_track_short.csv")
  
  erlob_trend_short$short_trend <- factor(erlob_trend_short$short_trend,
                                          levels=c("Increasing","Stable","Fluctuating","Decreasing","Unknown" ))
  
  erlob_trend_short <- erlob_trend_short |>
    tidyr::separate(col = short_period, into = c("min", "max"), sep = "\\-")
  
  
  #pop_list <- scan("./data/populations_list.txt", what="", sep="")
  
  winter_pop_space_units <- st_read("./processed_data/10_winter/shape_hex/1_winter_pop_grid6_space_units.shp") |> 
    rename(day_presence_w = dy_prs_,
           population = popultn) |>
    # No trends for Italian osprey and Kaliningrad white storks 
    dplyr::filter(population != "Pan_hal_ITA" & population != "Cic_cic_KAL")
  
  #' Import extraction functions
  source("./code/00_extraction_functions.R")
  
}


# II. Habitat loss ----

# II.A. LCST ----

## a. Extract land cover fraction within each spatial unit ----

#' Import land cover suitability extraction functions
source("./code/11_NB_landcover_functions.R")


pop_winter <- unique(winter_pop_space_units$population)

spatial_units_hab <- data.frame()

for (l in pop_winter){
  
  cat(l, round(match(l,pop_winter)*100/length(pop_winter), digits=1),"%")
  #l <- "Cap_eur_GBR"
  
  one_pop <- winter_pop_space_units |>
    dplyr::filter(population == l)
  
  seqnum <- one_pop$seqnum 
  
  erlob_pop <- erlob_trend_short |>
    dplyr::filter(population == l)
  
  #trend_period <- as.numeric(seq(erlob_pop$min, erlob_pop$max))
  trend_period <- as.character(seq(1992, erlob_pop$max))
  
  for (year in trend_period){
    
    cat("\n",year,"\n")
    
    if (year == 1992) { next }
    
    year_extract <- as.numeric(year) - 1
    
    #' Extraction of land cover ESA CCI
    #' 
    
    ifelse(year_extract %in% c("2016","2017","2018","2019"),
           raster <- terra::rast(paste0("./data/habitat_loss/ESA_CCI_LC/C3S-LC-L4-LCCS-Map-300m-P1Y-",
                                        as.character(year_extract),
                                        "-v2.1.1.tif")),
           
           raster <- terra::rast(paste0("./data/habitat_loss/ESA_CCI_LC/ESACCI-LC-L4-LCCS-Map-300m-P1Y-",
                                        as.character(year_extract),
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
      dplyr::mutate(population = l, year = year ) |>
      dplyr::select(population, year, spatial_u, ESACCI_code, value)
    
    spatial_units_hab <- rbind(spatial_units_hab,pop_year_su_ESA_hab)
  }
  
  spatial_units_hab <- spatial_units_hab |>
    dplyr::arrange(year) |>
    dplyr::mutate(value = round(value, digits = 8)) |>
    dplyr::mutate(year = as.numeric(year))
  
}


#write.csv(spatial_units_hab, "./processed_data/10_winter/habitat_loss/ESA_CCI_LC/12_NB_ESACCI_hab_1993max.csv",row.names = F)
spatial_units_hab <- read.csv( "./processed_data/10_winter/habitat_loss/ESA_CCI_LC/12_NB_ESACCI_hab_minmax.csv")


spatial_units_hab <- select_minmax(list_pop = pop_winter,
                                   erlob_trend= erlob_trend_short,
                                   spatial_units_year_var=spatial_units_hab)
 
#' Filter for suitable habitats

population_to_species <- read.csv2('./data/sps_list.csv')

habitats_NB <- readxl::read_excel("./data/habitat_loss/classification/NB_habitats.xlsx") |>
  dplyr::rename(rational = 'Rational from Bird of the World')

crosswalk_hab_ESACCI <- readxl::read_excel("./data/habitat_loss/classification/Lumbierres_hab_ESACCI_crosswalk.xlsx") |>
  dplyr::mutate(ESA_CCI_code = as.character(ESA_CCI_code))

pop_winter <- unique(spatial_units_hab$population)

su_suit_hab <- data.frame()

for (l in pop_winter){

  cat("\n",l, round(match(l,pop_winter)*100/length(pop_winter), digits=1),"%","\n")

  one_pop_hab <- spatial_units_hab |>
    dplyr::filter(population == l)
  
  pop <- sub("(.*?_.*?)_.*", "\\1", l)
  
  species <- population_to_species$Latin[population_to_species$Code == pop]
  
  habitats_suit_NB <- habitats_NB |>
    dplyr::filter(Latin == species) |>
    dplyr::select(-rational) |>
    tidyr::pivot_longer(!Latin, names_to = "habitats", values_to = "values") |>
    dplyr::filter(values == 1) |>
    dplyr::pull(habitats)
  
  habitats_ESACCI <- crosswalk_hab_ESACCI |>
    dplyr::filter(Habitat %in% habitats_suit_NB) |>
    dplyr::filter(!is.na(ESA_CCI_code)) |>
    dplyr::pull(ESA_CCI_code)  
  
  
  df_cover_frac_suit <- one_pop_hab |>
    dplyr::filter(as.character(ESACCI_code) %in% habitats_ESACCI )
  
  #df_cover_frac_suit <- df_cover_frac_suit[order(df_cover_frac_suit$ESACCI_code),]
  su_ESA_frac_hab_suit <- df_cover_frac_suit[order(df_cover_frac_suit$spatial_u,df_cover_frac_suit$ESACCI_code),]

  su_suit_hab <- rbind(su_suit_hab,su_ESA_frac_hab_suit)
}

pop_suit_hab <- su_suit_hab |>
  dplyr::group_by(population, year, spatial_u) |>
  dplyr::summarise(suit_cov = sum(value)) |>
  dplyr::arrange(population, year)

#write.csv(pop_suit_hab, "./processed_data/10_winter/habitat_loss/ESA_CCI_LC/13_NB_ESACCI_suithab_minmax.csv",row.names = F)

pop_suit_hab <- read.csv( "./processed_data/10_winter/habitat_loss/ESA_CCI_LC/13_NB_ESACCI_suithab_minmax.csv")


## Test with prop suitable habtiat averaged across hexagons ############################

su_w <- winter_pop_space_units |>
  sf::st_drop_geometry() |>
  dplyr::mutate(pop_su = paste(population, seqnum, sep = "-")) |>
  dplyr::select(pop_su, day_presence_w)


pop_suit_hab_paste <- pop_suit_hab |>
  dplyr::mutate(pop_su = paste(population, spatial_u, sep = "-")) |>
  dplyr::select(-population, -spatial_u)

pop_suit_hab_suw <- left_join(pop_suit_hab_paste,su_w, keep=F) |>
  tidyr::separate(col = pop_su, into = c("population", "spatial_u"), sep="-") |>
  dplyr::select(population, year, suit_cov, day_presence_w) |>
  dplyr::mutate(day_presence_w =  round(day_presence_w, digits = 4))

pop_suit_hab_w <- pop_suit_hab_suw |>
  dplyr::group_by(population,year) |>
  summarize(w_suit_hab = round(weighted.mean(suit_cov, day_presence_w,na.rm=T), digits = 5),
            suit_hab  = round(mean(suit_cov,na.rm=T), digits = 5)  )

list_pop <- unique(pop_suit_hab_w$population)

df_tot_w <- data.frame()

for (l in list_pop){
  
  cat("\n",l, round(match(l,list_pop)*100/length(list_pop), digits=1),"%","\n")
  
  #l <- "Cuc_can_GBR"
  one_pop <- pop_suit_hab_w |>
    dplyr::filter(population == l) 

  model <- glm(formula = w_suit_hab ~ year,  
               family=binomial(link="logit"), 
               data = one_pop )
  
  coef <- as.numeric(coef(summary(model))[,'Estimate'][2])
  
  pvalue <- as.numeric(coef(summary(model))[,'Pr(>|z|)'][2])

  
  df <- data.frame(population = l, 
                   coef_glm = coef, 
                   pvalue = pvalue)
  df_tot_w <- bind_rows(df_tot_w, df)

}

#' --------------------------------------------------------

## b. Extract land cover suitability trends: glm(frac_suit_hab~year, family=binomial(link="logit") ) per spatial unit, per land cover class ----
list_pop <- unique(pop_suit_hab$population)

df_tot <- data.frame()
  
for (l in list_pop){
  
  cat("\n",l, round(match(l,list_pop)*100/length(list_pop), digits=1),"%","\n")
  
  #l <- "Cuc_can_GBR"
  one_pop <- pop_suit_hab |>
    dplyr::filter(population == l) 
  
  su_pop <- unique(one_pop$spatial_u)
  
  for (su in su_pop){
    
    #su <- as.integer(1686)
    one_pop_su <- one_pop |>
      dplyr::filter(spatial_u == su)
    
    one_pop_su$suit_cov[one_pop_su$suit_cov > 0.99999] <- 1
    
    if (as.integer(sum(one_pop_su$suit_cov)) == nrow(one_pop_su) |
        sum(one_pop_su$suit_cov) == 0){
      
      coef <-  0
      pvalue <- 1
      
    } else {
      model <- glm(formula = suit_cov ~ year,  
                   family=binomial(link="logit"), 
                   data = one_pop_su )
      
      coef <- as.numeric(coef(summary(model))[,'Estimate'][2])
      
      pvalue <- as.numeric(coef(summary(model))[,'Pr(>|z|)'][2])
      
    }
    
    df <- data.frame(population = l, 
                     spatial_u = su, 
                     coef_glm = coef, 
                     pvalue = pvalue)
    df_tot <- bind_rows(df_tot, df)
    
  }
}

write.csv(df_tot, "./processed_data/10_winter/habitat_loss/ESA_CCI_LC/14_NB_ESACCI_su_trends_minmax.csv",row.names = F)

df_tot <- read.csv("./processed_data/10_winter/habitat_loss/ESA_CCI_LC/14_NB_ESACCI_su_trends_minmax.csv")

# Check

a <- pop_suit_hab |>
  dplyr::filter(population == "Cuc_can_GBR",
                spatial_u == 1686)
model <- glm(formula = suit_cov ~ year,  family=binomial(link="logit"), data = a )

as.numeric(coef(summary(model))[,'Estimate'][2])
as.numeric(coef(summary(model))[,'Pr(>|z|)'][2])


# Add day of presence
{
  su_w <- winter_pop_space_units |>
    st_drop_geometry() |>
    dplyr::mutate(pop_su = paste(population, seqnum, sep = "-")) |>
    dplyr::select(pop_su, day_presence_w)
  
  
  df_tot_paste <- df_tot |>
    dplyr::mutate(pop_su = paste(population, spatial_u, sep = "-")) |>
    dplyr::select(-population, -spatial_u)
  
  df_tot_suw <- left_join(df_tot_paste,su_w, keep=F) |>
    tidyr::separate(col = pop_su, into = c("population", "spatial_u"), sep="-") |>
    dplyr::select(population, spatial_u, day_presence_w, coef_glm, pvalue) |>
    dplyr::mutate(day_presence_w =  round(day_presence_w, digits = 4))

  df_tot_w <- df_tot_suw |>
    dplyr::group_by(population) |>
    summarize(daywmean_LCST = round(weighted.mean(coef_glm, day_presence_w,na.rm=T), digits = 5),
              mean_LCST = round(mean(coef_glm,na.rm=T), digits = 5)  )
  
  rm(su_w,df_tot_paste,df_tot_suw)
}
   
write.csv(df_tot_w, "./processed_data/10_winter/habitat_loss/ESA_CCI_LC/15_NB_ESACCI_LCST_minmax.csv",row.names = F)

y <- x |> na.omit()
cor(y$daywmean_LCST,y$old_daywmean_LCST)


# Test: mean and wmean before regression
# 
# pop_suit_hab <- read.csv( "./processed_data/winter/habitat_loss/ESA_CCI_LC/13_NB_ESACCI_suithab_minmax.csv")
# su_w <- winter_pop_space_units |>
#   st_drop_geometry() |>
#   dplyr::mutate(pop_su = paste(population, seqnum, sep = "-")) |>
#   dplyr::select(pop_su, day_presence_w)
# df_tot_paste <- pop_suit_hab |>
#   dplyr::mutate(pop_su = paste(population, spatial_u, sep = "-")) |>
#   dplyr::select(-population, -spatial_u)
# df_tot_suw <- left_join(df_tot_paste,su_w, keep=F) |>
#   tidyr::separate(col = pop_su, into = c("population", "spatial_u"), sep="-") |>
#   dplyr::select(population, spatial_u, day_presence_w, year, suit_cov) |>
#   dplyr::mutate(day_presence_w =  round(day_presence_w, digits = 4))
# a <- df_tot_suw |>
#   group_by(population, year) |>
#   summarize(mean_suit_cov = mean(suit_cov, na.rm =T),
#             wmean_suit_cov = weighted.mean(suit_cov,day_presence_w, na.rm =T))
# list_pop <- unique(a$population)
# df_test <- data.frame()
# for (l in list_pop){
# 
#   one_pop <- a |>
#     dplyr::filter(population == l) 
#   model <- glm(formula = wmean_suit_cov ~ year,  family=binomial(link="logit"), data = one_pop )
#   coef <- as.numeric(coef(summary(model))[,'Estimate'][2])
#   pvalue <- as.numeric(coef(summary(model))[,'Pr(>|z|)'][2])
#   df <- data.frame(population = l, 
#                      coef_glm = coef, 
#                      pvalue = pvalue)
#   df_test <- bind_rows(df_test, df)
# }

# II.B. Tree canopy ----


## a. Extract mean tree canopy coverage per year and weight by ndays within each spatial unit ----


pop_winter <- unique(winter_pop_space_units$population)

#' Extraction of tree canopy density 
#' Remelgado et al. 2023

raster_tcc <- function(year_extract){
  raster <- terra::rast(paste0("./data/habitat_loss/canopy_density/GTCCC_Remelgado/GTCCC_canopyDensity/GTCCC-canopyDensity_",
                               as.character(year_extract),
                               "0000_300m.tif"))
  return(raster)
}

spatial_units_pp <- extract_wmean_peryear(list_pop = pop_winter, 
                                          pop_space_units = winter_pop_space_units,
                                          erlob_trend = erlob_trend_short,
                                          min = 1992,
                                          RASTER = raster_tcc,
                                          year_extract = "n_1")

spatial_units_pp$mean_w_var <- spatial_units_pp$mean_w_var /100

#write.csv(spatial_units_pp, "./processed_data/10_winter/habitat_loss/GTCCC/12_grid4_pop_1992max_GTCCC.csv",row.names = F)
spatial_units_pp <- read.csv( "./processed_data/10_winter/habitat_loss/GTCCC/12_grid4_pop_1992max_GTCCC.csv")

spatial_units_pp$mean_w_var <- spatial_units_pp$mean_w_var /100
list_pop <- unique(spatial_units_pp$population)
spatial_units_pp <- select_minmax(list_pop = list_pop, 
                                  erlob_trend = erlob_trend_short, 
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

#write.csv(pop_tcc, "./processed_data/10_winter/habitat_loss/GTCCC/13_grid4_pop_minmax_GTCCC.csv",row.names = F)

## c. Extract canopy density mean across all populations ----


mean_tree <- spatial_units_pp |>
  group_by(population) |>
  summarize(mean_pops = mean(mean_w_var),
            sd_pops = sd(mean_w_var))
#write.csv(mean_tree, "./processed_data/10_winter/habitat_loss/GTCCC/14_grid4_pop_mean_GTCCC.csv",row.names = F)




{
  df <- left_join(erlob_trend_short, pop_tcc) |>
    dplyr::rename(var = coef_glm,
                  trend = short_trend)

  # Save plot
  main_title <- "GTCCC in NB grounds"
  y_axis <- "Coefficients from glm 1992-max"
  
  fp <- file.path("./plots/10_winter/habitat_loss/GTCCC/", paste0("Trends_wmean_1992max_NB_GTCCC", ".png"))
  
  p <- plot_boxplot(df, main_title, y_axis, test_y = -0.05,fp)
  p
  
  
}

## d. Song et al. 2018, change in tree canopy 1982-2016  ----

pop_winter <- unique(winter_pop_space_units$population)

spatial_units_pp <- data.frame()
raster <- terra::rast("./data/habitat_loss/canopy_density/Song_1982_2016/Tree_canopy_change_1982-2016.tif")


for (l in pop_winter){
  
  cat(l, round(match(l,pop_winter)*100/length(pop_winter), digits=1),"%")
  
  #l <- "Cuc_can_DNK"
  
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

# Test
df <- spatial_units_pp
df <- left_join(erlob_trend_long, df)

anova = aov(mean_w_tcc~long_trend, data = df |> filter(long_trend != "Fluctuating"))
summary(anova)
names(df)
my_comparisons <- list(c("Increasing","Stable"),c("Stable","Decreasing"),c("Increasing","Decreasing"))


# III. NDVI ---- 

## a. Process data ---- 

{
  data <- data_moll |>
    dplyr::filter(period == "winter") |>
    # No trends for Italian osprey and Kaliningrad white storks 
    dplyr::filter(population != "Pan_hal_ITA" & population != "Cic_cic_KAL")
  
  data <- data |>
    mutate(month = lubridate::month(ymd(dt))) 
  
  data$month[data$month == 1] <- "01"
  data$month[data$month == 2] <- "02"
  data$month[data$month == 3] <- "03"
  data$month[data$month == 4] <- "04"
  data$month[data$month == 5] <- "05"
  data$month[data$month == 6] <- "06"
  data$month[data$month == 7] <- "07"
  data$month[data$month == 8] <- "08"
  data$month[data$month == 9] <- "09"
  data$month[data$month == 10] <- "10"
  data$month[data$month == 11] <- "11"
  data$month[data$month == 12] <- "12"
  
  rm(data_moll)
  
}


## b. Start the extraction loop ---- 
# List of unique population values
list_pop <- unique(data$population)

# Mollweide grid for spatial transformation
su_moll <- grids_6_moll

# Data frame to store population, year, month, and other values
pop_year_month <- data.frame()

# Define vectors for monthly categorization
year_n <- c("01","02","03","04","05","06")  # Months for current year
year_n_1 <- c("07","08","09","10","11","12")  # Months for previous year


# Start timing the loop process
start <- Sys.time()

# Loop over each population in the dataset


for (l in list_pop[124:length(list_pop)]) { 
  # Print progress for each population
  cat("\n", l, round(match(l, list_pop) * 100 / length(list_pop), digits = 1), "%", "\n")
  
  # Filter data for the current population
  one_pop <- data |> 
    dplyr::filter(population == l)
  
  # Filter erlob trend data for the current population
  erlob_pop <- erlob_trend_short |> 
    dplyr::filter(population == l)
  
  # Generate sequence of years based on trend period
  trend_period <- seq(from = as.numeric(erlob_pop$min), to = as.numeric(erlob_pop$max))
  
  # Loop over each year in the trend period
  for (y in trend_period) {
    
    cat(y,"\n")
    
    
    # Extract unique months for the current population
    unique_months <- unique(one_pop$month)
    
    # Loop over each month
    for (m in unique_months) {
      
      cat(m,"\n")
      
      # Filter the population data for the current month
      one_pop_month <- one_pop |> 
        dplyr::filter(month == m)
      
      # Determine the year to extract NDVI data based on month
      year_extract <- ifelse(m %in% year_n_1, y - 1, y)
      
      # Isolate spatial units and calculate weighted day of presence for the population and month
      spaceunits <- isolate_pop_space_units(one_pop_month, su_moll)
      
      # Import the raster corresponding to the specific year and month
      raster_path <- paste0("./data/NDVI/NDVI_month/", as.character(year_extract), "_", m, "_NDVI.tif")
      
      # Try to load the raster and calculate the mean NDVI, catch any errors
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
        
        # Calculate weighted mean of mean NDVI values based on day presence weights
        weighted_mean_ndvi <- weighted.mean(spaceunits$mean_su, spaceunits$day_presence_w, na.rm = TRUE)
        
        # Create data frame with results for current population, year, and month
        data.frame(
          w_mean = weighted_mean_ndvi,
          population = l,
          year = y,
          month = m,
          day_month = nrow(one_pop_month)
        )
        
      }, error = function(e) {
        # If error, return NA for this month and year
        data.frame(w_mean = NA, population = l, year = y, month = m, day_month = NA)
      })
      
      # Append the monthly data frame to pop_year_month
      pop_year_month <- dplyr::bind_rows(pop_year_month, raster_data)
    }
  }
}

pop_year_montha <- pop_year_month

# Calculate and print the total elapsed time
print(Sys.time() - start)
# 12,7 h

# Save data
write.csv(x = pop_year_month, file= "./processed_data/10_winter/NDVI/11_NB_pop__month_minmax_NDVI.csv", row.names = F)

pop_year_month <- read.csv("./processed_data/10_winter/NDVI/11_NB_pop__month_minmax_NDVI.csv")

pop_year_NDVI <- pop_year_month |>
  dplyr::group_by(population, year) |>
  dplyr::summarise(mean_w_NDVI = stats::weighted.mean(x= w_mean,w=day_month,na.rm = TRUE)) |>
  dplyr::ungroup() |>
  dplyr::mutate(year = as.numeric(year))

## c. Extract NDVI rate trends: lm(mean_w_NDVI~year) ----

list_pop <- unique(pop_year_NDVI$population)

pop_NDVI <- data.frame()

for (l in list_pop){
  
  cat("\n",l, round(match(l,list_pop)*100/length(list_pop), digits=1),"%","\n")
  
  #l <- "Mil_mig_SVK"
  one_pop <- pop_year_NDVI |>
    dplyr::filter(population == l) 
  
  model <- lm(formula = mean_w_NDVI ~ as.numeric(year), data = one_pop )
  
  coef <- as.numeric(coef(summary(model))[,'Estimate'][2])
  
  pvalue <- as.numeric(coef(summary(model))[,'Pr(>|t|)'][2])
  
  df <- data.frame(population = l, 
                   coef_lm = coef, 
                   pvalue = pvalue)
  pop_NDVI <- bind_rows(pop_NDVI, df)
  
}

# Save data
write.csv(x = pop_NDVI, file= "./processed_data/10_winter/NDVI/12_NB_pop_month_minmax_NDVI.csv", row.names = F)

# IV. HFP ----

## a. Extract land cover fraction within each spatial unit ----

pop_winter <- unique(winter_pop_space_units$population)

spatial_units_hfp <- data.frame()


for (l in pop_winter){
  
  cat(l, round(match(l,pop_winter)*100/length(pop_winter), digits=1),"%")
  
  #l <- "Acr_aru_CZE"
  
  one_pop <- winter_pop_space_units |>
    dplyr::filter(population == l)
  
  erlob_pop <- erlob_trend_short |>
    dplyr::filter(population == l)
  
  #year <- as.numeric(erlob_pop$max) - 1
  trend_period <- as.character(seq(2000, erlob_pop$max))
  
  for (year in trend_period){

    cat("\n",year,"\n")
    
    if (year == 2000) { next }
    
    year_extract <- as.numeric(year) - 1

    raster <- terra::rast(paste0("./data/human_footprint/hfp",
                                        as.character(year_extract),
                                        ".tif"))

    d_sf <- one_pop |>
      st_transform(crs = crs(raster)) |>
      dplyr::mutate(population = l)

    mean_su <- data.frame(mean_hfp = exactextractr::exact_extract(x = raster ,
                                                                  y = d_sf,
                                                                  fun = "mean",
                                                                  progress = FALSE))

    mean_su$day_presence_w <- d_sf$day_presence_w

    pop_mean <- data.frame(mean_hfp = mean(mean_su$mean_hfp, na.rm= TRUE),
                           mean_w_hfp = weighted.mean(mean_su$mean_hfp, mean_su$day_presence_w, na.rm = TRUE))

    pop_mean <- pop_mean |>
      dplyr::mutate(population = l, year = year ) |>
      dplyr::select(population, year, mean_hfp,mean_w_hfp)

    spatial_units_hfp <- rbind(spatial_units_hfp,pop_mean)}


}

# Save data
#write.csv(spatial_units_hfp, "./processed_data/10_winter/HFP/11_NB_2000max_pop_year_HFP.csv",row.names = F)

spatial_units_hfp <- read.csv( "./processed_data/10_winter/HFP/11_NB_2000max_pop_year_HFP.csv")
list_pop <- unique(spatial_units_hfp$population)

## b. Extract hfp rate trends: lm(hfp_mean ~year) ----

pop_hfp <- data.frame()

for (l in list_pop){
  
  cat("\n",l, round(match(l,pop_winter)*100/length(list_pop), digits=1),"%","\n")
  
  #l <- "Mil_mig_SVK"
  one_pop <- spatial_units_hfp |>
    dplyr::filter(population == l) 
  
  model <- lm(formula = mean_w_hfp ~ as.numeric(year), data = one_pop )
  
  coef <- as.numeric(coef(summary(model))[,'Estimate'][2])
  
  pvalue <- as.numeric(coef(summary(model))[,'Pr(>|t|)'][2])
  
  df <- data.frame(population = l, 
                   coef_lm = coef, 
                   pvalue = pvalue)
  pop_hfp <- bind_rows(pop_hfp, df)
  
}

#write.csv(pop_hfp, "./processed_data/10_winter/HFP/12_NB_2000max_pop_trends_HFP.csv",row.names = F)


## c. Extract hfp mean over the demographic trend period ----

spatial_units_hfp <- select_minmax(list_pop = list_pop, 
                                  erlob_trend = erlob_trend_short, 
                                  spatial_units_year_var = spatial_units_hfp)

abs_hfp <- spatial_units_hfp |>
  dplyr::group_by(population) |>
  dplyr::summarize(mean_w_hfp = mean(mean_w_hfp) )


# Save data
#write.csv(abs_hfp, "./processed_data/10_winter/HFP/13_NB_mean_pop_trends_HFP.csv",row.names = F)

# Save data
hfp <- read.csv("./processed_data/10_winter/HFP/12_NB_2000max_pop_trends_HFP.csv")

{
  
  df <- left_join(erlob_trend_short, hfp) |>
    dplyr::rename(var = coef_lm,
                  trend = short_trend)  |> 
    dplyr::filter(trend != "Fluctuating")
  
  main_title <- "day-weighted NB HFP absolute mean"
  y_axis <- "Average HFP"
  label_x <- 2.4
  label_y <- 0.2
  
  path <- "./plots/10_winter/HFP/"
  
  fp <- file.path(path, paste0("Averagew_HFP", ".png"))
  
  # Filter out rows where 'var' column has NA values
  df <- df |> dplyr::filter(!is.na(var))
  
  # Get the number of rows in the filtered data frame = number of population
  n <- nrow(df)
  
  # Define pairwise comparisons for statistical testing
  my_comparisons <- list(
    c("Increasing", "Stable"),
    c("Stable", "Decreasing"),
    c("Increasing", "Decreasing")
  )
  
  # Perform t-tests grouped by the 'trend' variable
  stat.test <- df |>
    dplyr::group_by(trend) |>
    rstatix::t_test(var ~ 1) |>
    rstatix::adjust_pvalue() |>
    rstatix::add_significance("p.adj") |>
    rstatix::add_xy_position(x = "trend")
  
  # Create the boxplot
  p <- ggplot(df, aes(x = trend, y = var)) +
    geom_hline(yintercept = 0, linetype = 3, color = "grey20") +  # Add a horizontal line at y = 0
    geom_violin(aes(fill = factor(trend), col = factor(trend)),alpha=0.8) + 
    
    geom_boxplot(width=0.1)+
    
    # Create the boxplot with color fill based on 'trend'
    labs(
      title = paste0(main_title, " (N= ", as.character(n), ")"),  # Main title with sample size
      x = "",  # No label for x-axis
      y = y_axis  # Label for y-axis
    ) +
    scale_fill_manual(values = c("#1a9641", "#a6d96a", "#ca0020", "#999999")) +  # Custom colors
    scale_color_manual(values=c("#12692D", "#74974a", "#8d0016","black"))+
    theme_bw() +  # Use the bw theme
    theme(
      axis.text.y = element_text(size = 10),
      axis.text.x = element_text(size = 11, color = "black", face = "bold"),
      legend.position = "none",
      plot.title = element_text(hjust = 0.5)
    ) +
    ggpubr::stat_compare_means(
      comparison = my_comparisons, 
      label = "p.format", 
      method = "t.test"
    ) +  # Add pairwise comparison results
    ggpubr::stat_compare_means(
      method = "anova", 
      label.x = label_x, 
      label.y = label_y
    ) +  # Add ANOVA results
    ggpubr::stat_pvalue_manual(stat.test, x = "trend", label = "p.adj.signif") +  # Add adjusted p-values
    EnvStats::stat_n_text()  # Add sample size text
  
  p
  # Save the plot as a PNG file
  ggsave(plot = p, filename = fp, device = "png", width=7, height=6)
  
}


# V. Rainfall ----

## a. Extract total precipitation per year within each spatial unit ----

pop_winter <- unique(winter_pop_space_units$population)

spatial_units_pp <- data.frame()

for (l in pop_winter){
  
  cat(l, round(match(l,pop_winter)*100/length(pop_winter), digits=1),"%")
  
  #l <- "Cuc_can_DNK"
  
  one_pop <- winter_pop_space_units |>
    dplyr::filter(population == l)
  
  erlob_pop <- erlob_trend_short |>
    dplyr::filter(population == l)
  
  trend_period <- as.numeric(seq(erlob_pop$min, erlob_pop$max))
  
  for (year in trend_period){
    
    cat("\n",year,"\n")
    
    # bird census on breeding grounds year n depends on annual precipitation from the year n-1 
    year_extract <- year - 1
    
    #' Rainfall raster
    #' CRU TS4
    #' Source: 
    raster <- terra::rast(paste0("./data/climate/rainfall/cru_ts4_07_",
                                 as.character(year_extract),
                                 "_pre.tif"))
    
    d_sf <- one_pop |>
      st_transform(crs = crs(raster)) |>
      dplyr::mutate(population = l)
    
    mean_su <- data.frame(mean_pre = exactextractr::exact_extract(x = raster , 
                                                                  y = d_sf, 
                                                                  fun = "mean",
                                                                  progress = FALSE))
    
    mean_su$day_presence_w <- d_sf$day_presence_w
    
    pop_mean <- data.frame(mean_pre = mean(mean_su$mean_pre, na.rm= TRUE),
                           mean_w_pre = weighted.mean(mean_su$mean_pre, mean_su$day_presence_w, na.rm = TRUE)) 
    
    pop_mean <- pop_mean |>
      dplyr::mutate(population = l, year = year ) |>
      dplyr::select(population, year, mean_pre,mean_w_pre)
    
    spatial_units_pp <- rbind(spatial_units_pp,pop_mean)
  }
  
  spatial_units_pp <- spatial_units_pp |>
    dplyr::arrange(year) |>
    dplyr::mutate(mean_pre = round(mean_pre, digits = 8)) |>
    dplyr::mutate(mean_w_pre = round(mean_w_pre, digits = 8)) |>
    dplyr::mutate(year = as.numeric(year))
  
}

#write.csv(spatial_units_pp, "./processed_data/10_winter/climate/rainfall/11_NB_minmax_year_annualrainfall.csv",row.names = F)
spatial_units_pp <- read.csv("./processed_data/10_winter/climate/rainfall/11_NB_minmax_year_annualrainfall.csv")

## b. Extract precipitation rate trends: lm(pre_med~year) ----

list_pop <- unique(spatial_units_pp$population)

pop_rain <- data.frame()

for (l in list_pop){
  
  cat("\n",l, round(match(l,pop_winter)*100/length(list_pop), digits=1),"%","\n")
  
  #l <- "Mil_mig_SVK"
  one_pop <- spatial_units_pp |>
    dplyr::filter(population == l) 
  
  model <- lm(formula = mean_w_pre ~ year, data = one_pop )
  
  coef <- as.numeric(coef(summary(model))[,'Estimate'][2])
  
  pvalue <- as.numeric(coef(summary(model))[,'Pr(>|t|)'][1])
  
  df <- data.frame(population = l, 
                   coef_lm = coef, 
                   pvalue = pvalue)
  pop_rain <- bind_rows(pop_rain, df)
  
}

# Save
#write.csv(pop_rain, "./processed_data/10_winter/climate/rainfall/12_NB_minmax_annualrainfall_trends.csv",row.names = F)
pop_rain <- read.csv("./processed_data/10_winter/climate/rainfall/12_NB_minmax_annualrainfall_trends.csv")

# Plot 
{
  df <- left_join(erlob_trend_short, pop_rain) |>
    dplyr::rename(var = coef_lm,
                  trend = short_trend)
  
  # Save plot
  main_title <- "Mean annual rainfall trends over NB grounds"
  y_axis <- "Coefficients from LR min-max"
  
  fp <- file.path("./plots/10_winter/rainfall/", paste0("NB_trends_annualrainfall_minmax_lm.csv", ".png"))
  
  p <- plot_boxplot(df, main_title, y_axis, test_y = -20,fp)
  p
  
}

# VI. scPDSI ----

## a. Data processing ----
{
  data <- data_wint
  
  data <- data |>
    mutate(month = lubridate::month(ymd(dt))) 
  
  data$month[data$month == 1] <- "01"
  data$month[data$month == 2] <- "02"
  data$month[data$month == 3] <- "03"
  data$month[data$month == 4] <- "04"
  data$month[data$month == 5] <- "05"
  data$month[data$month == 6] <- "06"
  data$month[data$month == 7] <- "07"
  data$month[data$month == 8] <- "08"
  data$month[data$month == 9] <- "09"
  data$month[data$month == 10] <- "10"
  data$month[data$month == 11] <- "11"
  data$month[data$month == 12] <- "12"
  
  rm(data_moll)
  
}

## b. Start the extraction loop  ----

list_pop <- unique(data$population)

su_moll <- grids_6_moll

pop_year_month <- data.frame()

year_n <- c("01","02","03","04","05","06")
year_n_1 <- c("07","08","09","10","11","12")

for (l in list_pop){ 
  
  #l = "Cir_gal_ESP"
  cat("\n",l, round(match(l,list_pop)*100/length(list_pop), digits=1),"%","\n")
  
  one_pop <- data |>
    dplyr::filter(population == l, period == "winter")
  
  erlob_pop <- erlob_trend_short |>
    dplyr::filter(population == l)
  
  trend_period <- as.numeric(seq(erlob_pop$min, erlob_pop$max))
  
  for (y in trend_period){
    
    #y = 2016
    
    list_r <- as.character(unique(one_pop$month))
    
    for (m in list_r){
      
      #m = "10"
      
      one_pop_month <- one_pop |>
        dplyr::filter(month == m)
      
      m <- unique(one_pop_month$month)
      
      # Extract value for year n-1 for beginning of wintering stay
      ifelse(m %in% year_n_1,
             year_extract <- y - 1,
             year_extract <- y)
      
      cat("\n",year_extract,"\n",m,"\n")
      
      # Get the spatial unit and weighted day of presence 
      spaceunits <- weighted_pop_space_units(one_pop_month, su_moll)
      
      #Import raster
      raster <- terra::rast(paste0("./data/climate/drought/scPDSI_cru_ts4_",paste0(year_extract,sep="-",m),".tif"))
      
      spaceunits <- spaceunits |>
        sf::st_transform(crs(raster))
      
      spaceunits[c("mean_scPDSI","Q10_scPDSI")] <- exactextractr::exact_extract(x = raster,
                                                                                y = spaceunits, 
                                                                                fun = c('mean', 'quantile'),
                                                                                quantiles = c(0.10),
                                                                                progress = FALSE)
      
      df <- data.frame(population = l) |>
        dplyr::mutate(year = y,
                      month = m,
                      mean_w_scPDSI = weighted.mean(spaceunits$mean_scPDSI,spaceunits$day_presence_w,na.rm = TRUE),
                      Q10_w_scPDSI = weighted.mean(spaceunits$Q10_scPDSI,spaceunits$day_presence_w,na.rm = TRUE),
                      day_month = nrow(one_pop_month) )
      
      pop_year_month <- rbind(pop_year_month,df)
    }
  }
}
print( Sys.time() - start )

# Save 
write.csv(x = pop_year_month, file= "./processed_data/10_winter/climate/drought/11_NB_minmax_pop_year_scPDSI.csv", row.names = F)
pop_year_month <- read.csv(file= "./processed_data/10_winter/climate/drought/11_NB_minmax_pop_year_scPDSI.csv")

pop_year_scPDSI <- pop_year_month |>
  dplyr::group_by(population, year) |>
  dplyr::summarise(mean_scPDSI = stats::weighted.mean(x= mean_w_scPDSI,w=day_month,na.rm = TRUE)) |>
  #dplyr::summarise(Q10_scPDSI = stats::weighted.mean(x= Q10_w_scPDSI,w=day_month,na.rm = TRUE)) |>
  dplyr::ungroup() |>
  dplyr::mutate(year = as.numeric(year))

## c. Extract drought intensity trends: lm(mean_scPDSI~year) ----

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
#write.csv(x = pop_scPDSI, file= "./processed_data/10_winter/climate/drought/12_NB_minmax_trends_scPDSI.csv", row.names = F)

# Save plot
{
  df <- left_join(erlob_trend_short, pop_scPDSI) |>
    dplyr::rename(var = coef_lm_scPDSI,
                  trend = short_trend)
  
  # Save plot
  main_title <- "Mean annual scPDSI trends over NB grounds"
  y_axis <- "Coefficients from LR min-max"
  
  fp <- file.path("./plots/10_winter/scPDSCI/", paste0("NB_trends_scPDSI_NB_minmax_lm.csv", ".png"))
  
  p <- plot_boxplot(df, main_title, y_axis, test_y = -20,fp)
  p
  
}
# VII. Hunting ----

## a. Extract mean hunting risk within each spatial unit ----

sps_list <- read.csv2("./data/sps_list.csv") |>
  dplyr::select(Code,Size)

pop_wint <- unique(winter_pop_space_units$population)

spatial_units_hunt <- data.frame()

for (l in pop_wint){
  
  cat(l, round(match(l,pop_wint)*100/length(pop_wint), digits=1),"%")
  
  one_pop <- winter_pop_space_units |>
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

write.csv(spatial_units_hunt,"./processed_data/10_winter/hunting/11_NB_hunting.csv",row.names = F)

## b. Relationship to population trends ----

{
  df <- left_join(erlob_trend_short, spatial_units_hunt) |>
    dplyr::rename(var = mean_w_hunt,
                  trend = short_trend)
  
  main_title <- "Relative hunting risk during NB season"
  y_axis <- "Weighted mean"
  
  path <- "./plots/10_winter/hunting/"
  
  fp <- file.path(path, paste0("Relative_huntingrisk_wmean", ".png"))
  
  p <- plot_boxplot(df, main_title, y_axis, test_y = -0.1,fp)
  p
  
}


# VIII. Agricultural intensification ----

## a. Extract mean agricultural use between spatial unit ----

# Unique populations
pop_wint <- unique(winter_pop_space_units$population)

# Initialize empty dataframe to store results
pop_year_ag <- data.frame()

# Loop through each population
for (l in pop_wint) {
  
  # Filter data for the current population
  one_pop <- winter_pop_space_units |>
    filter(population == l)
  
  erlob_pop <- erlob_trend_short |>
    filter(population == l)
  
  # Get trend period
  trend_period <- seq(erlob_pop$min, erlob_pop$max)
  
  # Loop through each year in the trend period
  for (y in trend_period) {
    
    cat(l, round(match(l, pop_wint) * 100 / length(pop_wint), 1), "%", "\nProcessing year:", y, "\n")
    
    # non breeding season year-1 from breeding sensus 
    y_extract <- y-1
    
    # Load fertilizer and pesticide raster files for the current year
    raster_fert <- rast(paste0("./data/ag_intensification/Inputs_FertilizersNutrient_E_All_Data_(Normalized)/fertilizer_perarea_", y_extract, ".tif"))
    raster_pest <- rast(paste0("./data/ag_intensification/Inputs_Pesticides_Use_E_All_Data_(Normalized)/pesticides_perarea_", y_extract, ".tif"))
    
    # Calculate mean fertilizer and pesticide values for the current population
    pop_ag <- data.frame(
      mean_fert = exact_extract(raster_fert, one_pop, fun = "mean", progress = FALSE),
      mean_pest = exact_extract(raster_pest, one_pop, fun = "mean", progress = FALSE)
    )
    
    pop_ag$day_presence_w <- one_pop$day_presence_w
    
    # Calculate weighted mean
    pop_mean <- data.frame(mean_w_fert = weighted.mean(pop_ag$mean_fert, pop_ag$day_presence_w, na.rm = TRUE),
                           mean_w_pest = weighted.mean(pop_ag$mean_pest, pop_ag$day_presence_w, na.rm = TRUE)) 
    
    # Add population and year information
    pop_mean <- pop_mean |>
      dplyr::mutate(population = l,
                    year = y) |>
      dplyr::select(population,year, mean_w_fert,mean_w_pest)
    
    # Append results to the main dataframe
    pop_year_ag <- bind_rows(pop_year_ag, pop_mean)
  }
}


# Save the results to a CSV file
#write.csv(pop_year_ag, file = "./processed_data/10_winter/ag_intensification/11_NB_minmax_pop_year_intrants.csv", row.names = FALSE)
pop_year_ag <- read.csv("./processed_data/10_winter/ag_intensification/11_NB_minmax_pop_year_intrants.csv")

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
  model_fert <- lm(mean_w_fert ~ year, data = one_pop)
  model_pest <- lm(mean_w_pest ~ year, data = one_pop)
  
  # Extract coefficients and p-values
  coef_fert <- coef(summary(model_fert))['year', 'Estimate']
  pvalue_fert <- coef(summary(model_fert))['year', 'Pr(>|t|)']
  
  coef_pest <- coef(summary(model_pest))['year', 'Estimate']
  pvalue_pest <- coef(summary(model_pest))['year', 'Pr(>|t|)']
  
  # Create dataframe for the current population
  df <- data.frame(
    population = l, 
    coef_w_fert = coef_fert, 
    pvalue_fert = pvalue_fert,
    coef_w_pest = coef_pest,
    pvalue_pest = pvalue_pest
  )
  
  # Append results to the main dataframe
  pop_ag <- bind_rows(pop_ag, df)
}

# Calculate mean coefficient for fertilizer and pesticide
pop_ag <- pop_ag |>
  mutate(mean_coef = (coef_w_fert + coef_w_pest) / 2)

# Save the trend results to a CSV file
write.csv(pop_ag, file = "./processed_data/10_winter/ag_intensification/12_NB_minmax_trends_intrants.csv", row.names = FALSE)

## c. Extract mean agricultural intensity ----

mean_ag <- pop_year_ag |>
  dplyr::group_by(population) |>
  dplyr::summarise(mean_fert = mean(mean_w_fert),
                   mean_pest = mean(mean_w_pest))
#write.csv(mean_ag, file = "./processed_data/winter/ag_intensification/13_NB_mean_intrants.csv", row.names = FALSE)


# Merge trend data with the erlob trend data
df <- left_join(erlob_trend_short, pop_ag) |>
  rename(var = mean_coef, trend = short_trend)

# Define plot parameters
main_title <- "Mean intrants use/SAU trends over NB grounds"
y_axis <- "Mean coefficients from LR min-max"
fp <- file.path("./plots/10_winter/ag_intensification/", "NB_trends_meancoef_minmax_lm.csv.png")

# Plot the results
p <- plot_boxplot(df, main_title, y_axis, test_y = 0.8, fp)
print(p)

# End ----
rm(list = ls())
graphics.off()

