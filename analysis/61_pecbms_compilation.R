pecbms_data <- read.csv("data/00_raw_data/PECBMS/trends_year_PECBMS.csv")|>
  dplyr::mutate(pop_year = paste0(population, Year)) |>
    dplyr::rename(year = Year, index = Index, index_se = Index_SE) 

pop_pecbms <- unique(pecbms_data$population)

# Non-breeding ----

## LCST ----
nb_lcst <- read.csv("data/01_derived_data/10_winter/habitat_loss/ESA_CCI_LC/14_NB_ESACCI_LCST_timeseries_1993max.csv") |>
  dplyr::filter(population %in% pop_pecbms) |>
  dplyr::rename(nb_lcst = w_suit_hab) |>
  dplyr::mutate(pop_year = paste0(population, year)) |>
  dplyr::select(-population, -year, -suit_hab)

df <- dplyr::left_join(pecbms_data,nb_lcst, by= "pop_year") 

## Tree canopy ----
nb_tree <- read.csv( "data/01_derived_data/10_winter/habitat_loss/GTCCC/12_grid4_pop_1992max_GTCCC.csv") |>
  dplyr::filter(population %in% pop_pecbms) |>
  dplyr::rename(nb_tree = mean_w_var) |>
  dplyr::mutate(pop_year = paste0(population, year)) |>
  dplyr::select(-population, -year, -mean_var)

df <- dplyr::left_join(df,nb_tree, by= "pop_year") 


## NDVI ----
nb_ndvi <- read.csv("data/01_derived_data/10_winter/NDVI/12_NB_pop_year_minmax_NDVI.csv") |>
  dplyr::filter(population %in% pop_pecbms) |>
  dplyr::rename(nb_ndvi = mean_w_NDVI) |>
  dplyr::mutate(pop_year = paste0(population, year)) |>
  dplyr::select(-population, -year)

df <- dplyr::left_join(df,nb_ndvi, by= "pop_year") 

## HFP ----
nb_hfp <- read.csv( "data/01_derived_data/10_winter/HFP/11_NB_2000max_pop_year_HFP.csv") |>
  dplyr::filter(population %in% pop_pecbms) |>
  dplyr::rename(nb_hfp = mean_w_hfp) |>
  dplyr::mutate(pop_year = paste0(population, year)) |>
  dplyr::select(-population, -year, -mean_hfp)

df <- dplyr::left_join(df,nb_hfp, by= "pop_year") 

## rainfall ----
nb_rain <- read.csv("data/01_derived_data/10_winter/climate/rainfall/11_NB_minmax_year_annualrainfall.csv") |>
  dplyr::filter(population %in% pop_pecbms) |>
  dplyr::rename(nb_rain = mean_w_pre) |>
  dplyr::mutate(pop_year = paste0(population, year)) |>
  dplyr::select(-population, -year,-mean_pre)

df <- dplyr::left_join(df,nb_rain, by= "pop_year") 

## scpdsi
nb_scpdsi <- read.csv("data/01_derived_data/10_winter/climate/drought/12_NB_minmax_pop_year_scPDSI.csv") |>
  dplyr::filter(population %in% pop_pecbms) |>
  dplyr::rename(nb_scpdsi = mean_scPDSI) |>
  dplyr::mutate(pop_year = paste0(population, year),
                nb_drought = - nb_scpdsi) |>
  dplyr::select(-population, -year, -nb_scpdsi)

df <- dplyr::left_join(df,nb_scpdsi, by= "pop_year") 


## temperature
nb_temp <- read.csv("data/01_derived_data/10_winter/climate/temperature/12_NB_minmax_pop_year_temp.csv") |>
  dplyr::filter(population %in% pop_pecbms) |>
  dplyr::rename(nb_tmp = mean_temp, nb_tmp10q = q10_temp, nb_tmp90q = q90_temp) |>
  dplyr::mutate(pop_year = paste0(population, year)) |>
  dplyr::select(-population, -year)

df <- dplyr::left_join(df,nb_temp, by= "pop_year") 

# Breeding ----

## LCST ----
bd_lcst <- read.csv("data/01_derived_data/40_breeding/habitat_loss/ESA_CCI_LC/43_BD_ESACCI_suit_country_1992max.csv") |>
  dplyr::filter(population %in% pop_pecbms) |>
  dplyr::rename(bd_lcst = value) |>
  dplyr::mutate(pop_year = paste0(population, year)) |>
  dplyr::select(-population, -year)

df <- dplyr::left_join(df,bd_lcst, by= "pop_year") 

## Tree canopy ----
bd_tree <- read.csv("data/01_derived_data/40_breeding/habitat_loss/GTCCC/42_BD_GTCCC_country_1992max.csv") |>
  dplyr::filter(population %in% pop_pecbms) |>
  dplyr::rename(bd_tree = mean_w_var) |>
  dplyr::mutate(pop_year = paste0(population, year)) |>
  dplyr::select(-population, -year)

df <- dplyr::left_join(df,bd_tree, by= "pop_year") 

## NDVI ----
bd_ndvi <- read.csv("data/01_derived_data/40_breeding/NDVI/42_BD_1991max_pop_year_NDVI.csv")  |>
  dplyr::filter(population %in% pop_pecbms) |>
  dplyr::rename(bd_ndvi = mean_NDVI) |>
  dplyr::mutate(pop_year = paste0(population, year)) |>
  dplyr::select(-population, -year)

df <- dplyr::left_join(df,bd_ndvi, by= "pop_year") 

## HFP ----
bd_hfp <- read.csv("data/01_derived_data/40_breeding/HFP/41_BD_2000max_pop_year_HFP.csv") |>
  dplyr::filter(population %in% pop_pecbms) |>
  dplyr::rename(bd_hfp = mean_hfp) |>
  dplyr::mutate(pop_year = paste0(population, year)) |>
  dplyr::select(-population, -year)

df <- dplyr::left_join(df,bd_hfp, by= "pop_year") 

## rainfall ----
bd_rain <- read.csv("data/01_derived_data/40_breeding/climate/rainfall/41_BD_minmax_pop_year_rainfall.csv") |>
  dplyr::filter(population %in% pop_pecbms) |>
  dplyr::rename(bd_rain = mean_pre) |>
  dplyr::mutate(pop_year = paste0(population, year)) |>
  dplyr::select(-population, -year)

df <- dplyr::left_join(df,bd_rain, by= "pop_year") 

## scPDSI
bd_scpdsi <- read.csv("data/01_derived_data/40_breeding/climate/drought/42_BD_1991max_pop_year_scPDSI.csv") |>
  dplyr::filter(population %in% pop_pecbms) |>
  dplyr::rename(bd_scpdsi = mean_scPDSI) |>
  dplyr::mutate(pop_year = paste0(population, year),
                bd_drought = - bd_scpdsi) |>
  dplyr::select(-population, -year, -bd_scpdsi)

df <- dplyr::left_join(df,bd_scpdsi, by= "pop_year") 


## temperature
bd_temp <- read.csv("data/01_derived_data/40_breeding/climate/temperature/42_BD_1991max_pop_year_tmp.csv") |>
  dplyr::filter(population %in% pop_pecbms) |>
  dplyr::rename(bd_tmp = mean_tmp, bd_tmp10q = med_q10, bd_tmp90q = med_q90) |>
  dplyr::mutate(pop_year = paste0(population, year)) |>
  dplyr::select(-population, -year, -med_tmp)

df <- dplyr::left_join(df,bd_temp, by= "pop_year") |>
  dplyr::select(-pop_year)


rm(pop_pecbms,pecbms_data, bd_temp,bd_scpdsi,bd_rain,bd_hfp,bd_ndvi, bd_lcst, bd_tree, 
  nb_temp,nb_scpdsi,nb_rain,nb_hfp,nb_ndvi, nb_lcst, nb_tree)
