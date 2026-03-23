################ Title: 50_compilation  ################ 

## Author: Etienne G. Henry
## Date: 15 November 2023

# Initialization ----

## Import library ----
{
  library(tidyverse)
  library(dplyr)
  library(sf)
  library(lubridate)
  library(ggpubr)
  library("readxl")
  library("xlsx")
  library(purrr)

  `%notin%` <- Negate(`%in%`)
}


# Import trends and tracking info ---- 

{
  erlob_trend_short <- read.csv("./data/ERLoB_2021/erlob_track_short.csv")

  trends_pecbms <- read.csv("./data/PECBMS/Trends_PECBMS.csv")
  
  pop_list <- read.csv("./data/pop_list.csv") 

  
  #erlob_trend_short <- left_join(erlob_trend_short, trends_pecbms)
  
  erlob_trend_short <- left_join(erlob_trend_short, pop_list)
  
  
  tracks_info <- read.csv("./processed_data/tracks_devices_nid.csv")

  rm(pop_list)
  
}



# I. Ecological ----

## a. AVONET ----

{
  sps_list <- read.csv2("./data/sps_list.csv") %>%
    dplyr::select(Code, Latin, Habitat)
  
  avonet <- read.csv("./data/AVONET/AVONET1_BirdLife.csv") %>%
    dplyr::select(Latin=Species1, 
                  mass=Mass,
                  trophic_niche = Trophic.Niche) %>%
    dplyr::filter(Latin %in% sps_list$Latin) %>%
    left_join(., sps_list) %>%
    dplyr::select(sps= Latin, Code, mass,trophic_niche,habitat=Habitat)
  
  bio_traits <- erlob_trend_short %>%
    dplyr::mutate(Code = stringr::str_split(population, "_(?=[:upper:])",
                                            simplify = TRUE)[,1]) %>%
    left_join(., avonet) %>%
    dplyr::select(sps, population, mass,trophic_niche,habitat)
  
  rm(sps_list,avonet)
}


## b. Clutch size : Storchova et al. 2018 ----
{
  # Read species list from CSV file and select relevant columns
  sps_list <- read.csv2("./data/sps_list.csv") %>%
    select(Code, Latin)
  
  # Read clutch size data from Excel file and process it
  clutch <- read.delim("./data/habitat_loss/classification/Storchova2018/life_history_characteristics_euro_birds.txt") %>%
    dplyr::select(Latin = Species, 
                  Clutch_MEAN) %>%
    dplyr::filter(Latin %in% sps_list$Latin) %>%
    dplyr::mutate(logclutch = log(as.numeric(Clutch_MEAN))) %>%
    # Join with the species list to get the codes
    dplyr::left_join(sps_list, by = "Latin") %>%
    dplyr::select(-Clutch_MEAN) 
  
  # Add specific clutch size data for Oenanthe cypriaca from Tobias et Pigot 2019
  clutch_oen_cyp <- data.frame(Code = "Oen_cyp", logclutch = 1.609438)
  clutch<- bind_rows(clutch, clutch_oen_cyp)
  

  # Merge clutch data with erlob_trend_short dataset
  clutch_traits <- erlob_trend_short %>%
    # Extract species code from population string
    dplyr::mutate(Code = stringr::str_split(population, "_(?=[:upper:])", 
                                            simplify = TRUE)[, 1]) %>%
    # Join with clutch data based on species code
    dplyr::left_join(clutch, by = "Code") %>%
    # Select the final relevant columns
    dplyr::select(population, logclutch)

  # Clean up the environment by removing temporary dataframes
  rm(sps_list, clutch_oen_cyp, clutch)
  
}


## c. Habitat specialization: Morelli et al. 2020 ----
{
  # Read species list from CSV file and select relevant columns
  sps_list <- read.csv2("./data/sps_list.csv") %>%
    select(Code, Latin)
  
  # Read clutch size data from Excel file and process it
  hab_spe <- read_excel("./data/Morelli2019/ecological_specialization.xlsx") %>%
    dplyr::select(Latin = Species, 
                  dietS = Diet.specialization) %>%
                  #foragingBS = Foraging.behav.specialization,
                  #foragingSS = Foraging.subst.specialization,
                  #habS= Habitat.specialization,
                  #nestingS = Nesting.site.specialization, 
                  #meanSpe = Mean.specialization) %>%
    dplyr::mutate(
    # Replace underscores with spaces in species names
      Latin = stringr::str_replace_all(Latin, "_", " ")) %>%
    dplyr::filter(Latin %in% sps_list$Latin) %>%
    # Join with the species list to get the codes
    dplyr::left_join(sps_list, by = "Latin")

  
  # 4 species missing...
  
  # Tachymarptis melba rocks + human 2
  # Oenanthe cypriaca
  # Clanga clanga cforest swamps 2 = habS = 0.5
  # Clanga pomarina dforest cforest woodland swamps 0.25

  hab_spe_miss <- data.frame(Code = c("Tac_mel","Cla_cla","Cla_pom"), 
                             dietS = c("0.5","0.5","0.25"))
  hab_spe <- bind_rows(hab_spe, hab_spe_miss)

  
  # Merge clutch data with erlob_trend_short dataset
  habspe_traits <- erlob_trend_short %>%
    # Extract species code from population string
    dplyr::mutate(Code = stringr::str_split(population, "_(?=[:upper:])", 
                                            simplify = TRUE)[, 1]) %>%
    # Join with clutch data based on species code
    dplyr::left_join(hab_spe, by = "Code") %>%
    # Select the final relevant columns
    dplyr::select(population, short_trend, hab_spe = dietS)

  
  # Clean up the environment by removing temporary dataframes
  rm(sps_list)
  
  
}

## d. Migration distance ----

{
  pop_dist <- read.csv("./processed_data/00_distance/2_pop_flt_distance.csv")
  
}


# II. Non breeding period ----

{
  ## 1. LCST ----
  
  # Re run
  NB_LCST <- read.csv("./processed_data/10_winter/habitat_loss/ESA_CCI_LC/15_NB_ESACCI_LCST_minmax.csv") %>%
    dplyr::select(population,
                  NB_LCST_minmax = daywmean_LCST)
  
  ## 2. Canopy density trends ----
  
  NB_tree_trends <- read.csv("./processed_data/10_winter/habitat_loss/GTCCC/13_grid4_pop_minmax_GTCCC.csv") %>%
    dplyr::select(population,
                  NB_tree_minmax = coef_glm)
  
  ## 3. Canopy density mean ----
  
  NB_tree_mean <- read.csv("./processed_data/10_winter/habitat_loss/GTCCC/14_grid4_pop_mean_GTCCC.csv") %>%
    dplyr::select(population,
                  NB_tree_mean = mean_pops)
  
  ## 4. NDVI trends ----
  
  NB_NDVI <- read.csv("./processed_data/10_winter/NDVI/12_NB_pop_month_minmax_NDVI.csv") %>%
    dplyr::select(population, 
                  NB_NDVI_minmax = coef_lm)
  
  ## 5. HFP trends ----
  
  NB_hfp_trends <- read.csv("./processed_data/10_winter/HFP/12_NB_2000max_pop_trends_HFP.csv") %>%
    dplyr::select(population,
                  NB_hfp_minmax = coef_lm)
  
  
  ## 6. HFP mean ----
  
  NB_hfp_mean <- read.csv("./processed_data/10_winter/HFP/13_NB_mean_pop_trends_HFP.csv") %>%
    dplyr::select(population,
                  NB_hfp_mean = mean_w_hfp)
  
  
  
  ## 7. Rainfall trends ----
  
  NB_rain <- read.csv("./processed_data/10_winter/climate/rainfall/12_NB_minmax_annualrainfall_trends.csv") %>%
    dplyr::select(population,
                  NB_rain_minmax = coef_lm)
  
  ## 8. scPDSI trends ----
  
  NB_scPDSI <- read.csv("./processed_data/10_winter/climate/drought/12_NB_minmax_trends_scPDSI.csv") %>%
    dplyr::select(population,
                  NB_scPDSI_minmax = coef_lm_scPDSI)
  
  ## 9. Hunting ----
  
  NB_hunt <- read.csv("./processed_data/10_winter/hunting/11_NB_hunting.csv") %>%
    dplyr::select(population,
                  NB_hunt = mean_w_hunt) 
  
  ## 10. Agriculture intensification trends ----
  
  NB_ag_trends <- read.csv("./processed_data/10_winter/ag_intensification/12_NB_minmax_trends_intrants.csv") %>%
    dplyr::select(population,
                  NB_fert_minmax = coef_w_fert,
                  NB_pest_minmax = coef_w_pest)
  
  ## 11. Agriculture intensification mean ----
  
  NB_ag_mean <- read.csv("./processed_data/10_winter/ag_intensification/13_NB_mean_intrants.csv") %>%
    dplyr::select(population,
                  NB_fert_mean = mean_fert,
                  NB_pest_mean = mean_pest)
}

# III. Autumn migration ----

{
  no_aut_mig <- c()
  ## 1. NTL trends ----  
  
  AM_ntl_trends <- read.csv("./processed_data/20_aut_mig/nightlight/23_AM_NTL_minmax_grid4_trends_lm.csv") %>%
    dplyr::select(population,
                  AM_NTL_minmax = coef_lm) %>%
    dplyr::filter(population %notin% no_aut_mig)
  
  
  ## 2. NTL mean ----  
  
  AM_ntl_mean <- read.csv("./processed_data/20_aut_mig/nightlight/24_AM_NTL_min_grid4.csv") %>%
    dplyr::select(population,
                  AM_NTL_mean = mean_NTL) %>%
    dplyr::filter(population %notin% no_aut_mig)
  
  
  ## 3. NDVI trends  ---- 
  
  AM_NDVI <- read.csv("./processed_data/20_aut_mig/NDVI/22_AM_NDVI_minmax_grid4_trends_lm.csv") %>%
    dplyr::select(population,
                  AM_NDVI_minmax = coef_lm) %>%
    dplyr::filter(population %notin% no_aut_mig)
  
  ## 4. Rainfall  trends ----  
  
  # Monthly rain: AM_rain <- read.csv("./processed_data/20_aut_mig/climate/rainfall/23_AM_rainfall_minmax_grid4_trends_lm.csv")
  AM_rain <- read.csv("./processed_data/20_aut_mig/climate/rainfall/23_AM_6monthsrainfall_minmax_grid4_trends_lm.csv") %>%
    dplyr::select(population,
                  AM_rain_minmax = coef_lm) %>%
    dplyr::filter(population %notin% no_aut_mig)
  
  ## 5. scPDSI trends  ----  
  
  AM_scPDSI <- read.csv("./processed_data/20_aut_mig/climate/scPDSI/22_AM_scPDSI_grid4_minmax_trends_lm.csv") %>%
    dplyr::select(population,
                  AM_scPDSI_minmax = coef_lm_scPDSI) %>%
    dplyr::filter(population %notin% no_aut_mig)
  
  ## 6. HFP trends  ----
  
  AM_hfp_trends <- read.csv("./processed_data/20_aut_mig/HFP/22_AM_HFP__2000max_trends_grids4.csv") %>%
    dplyr::select(population,
                  AM_hfp_2000max = coef_lm) %>%
    dplyr::filter(population %notin% no_aut_mig)
  
  ## 7. HFP mean  ----

  AM_hfp_mean <- read.csv("./processed_data/20_aut_mig/HFP/23_AM_HFP_mean_grids4.csv") %>%
    dplyr::select(population,
                  AM_hfp_mean = mean_hfp) %>%
    dplyr::filter(population %notin% no_aut_mig)
  
  ## 8. Hunting  ---- 
  
  AM_hunt <- read.csv("./processed_data/20_aut_mig/hunting/21_AM_hunting_grids4.csv") %>%
    dplyr::select(population,
                  AM_hunt = mean_w_hunt) %>%
    dplyr::filter(population %notin% no_aut_mig)

  ## 10. Powerlines ----
  
  AM_power <- read.csv("./processed_data/20_aut_mig/powerlines/21_AM_powerlines.csv") %>%
    dplyr::select(population,
                  AM_power = mean_w_pl) %>%
    dplyr::filter(population %notin% no_aut_mig)
  
  
  
}

# IV. Spring migration ----

{
  #  Filter for bad population 
  
  no_spr_mig <- c(#"Cla_pom_DEU", # 1 SM ind: No route 
                  #"Phy_tro_DNK", # 7 SM ind: 8 pts
                 #"Fal_ves_HUN", # 1 SM ind: 5 pts 1 hex
                  #"Fal_sub_SWE", # 1 SM ind: 2 hex no route
                  "Cap_eur_FRA")#, # 1 SM ind: 2 hex 8 pts
                  #"Cuc_can_FRA") # 2 SM ind: No route
  
  ## 1. NTL trends ----  
  
  SM_ntl_trends <- read.csv("./processed_data/30_spr_mig/nightlight/23_SM_NTL_minmax_grid4_trends_lm.csv") %>%
    dplyr::select(population,
                  SM_NTL_minmax = coef_lm) %>%
    dplyr::filter(population %notin% no_spr_mig)
  
  ## 2. NTL mean ----  
  
  SM_ntl_mean <- read.csv("./processed_data/30_spr_mig/nightlight/23_SM_NTL_mean_grid4.csv") %>%
    dplyr::select(population,
                  SM_NTL_mean = mean_NTL) %>%
    dplyr::filter(population %notin% no_spr_mig)
  
  ## 3. NDVI trends  ---- 
  
  SM_NDVI <- read.csv("./processed_data/30_spr_mig/NDVI/32_SM_NDVI_minmax_grid4_trends_lm.csv") %>%
    dplyr::select(population,
                  SM_NDVI_minmax = coef_lm) %>%
    dplyr::filter(population %notin% no_spr_mig)
  
  ## 4. Rainfall trends  ----  
  
  # Monthly rainfall read.csv("./processed_data/30_spr_mig/climate/rainfall/23_SM_rainfall_minmax_grid4_trends_lm.csv")
  SM_rain <- read.csv("./processed_data/30_spr_mig/climate/rainfall/23_SM_6monthrainfall_minmax_grid4_trends_lm.csv") %>%
    dplyr::select(population,
                  SM_rain_minmax = coef_lm) %>%
    dplyr::filter(population %notin% no_spr_mig)
  
  
  
  ## 5. scPDSI trends ----  
  
  SM_scPDSI <- read.csv("./processed_data/30_spr_mig/climate/scPDSI/22_SM_scPDSI_minmax_grid4_trends_lm.csv") %>%
    dplyr::select(population,
                  SM_scPDSI_minmax = coef_lm_scPDSI) %>%
    dplyr::filter(population %notin% no_spr_mig)
  
  ## 6. HFP trends ----
  
  SM_hfp_trends <- read.csv("./processed_data/30_spr_mig/HFP/22_SM_HFP__2000max_trends_grids4.csv") %>%
    dplyr::select(population,
                  SM_hfp_2000max = coef_lm) %>%
    dplyr::filter(population %notin% no_spr_mig)
  
  ## 7. HFP mean ----
  
  SM_hfp_mean <- read.csv("./processed_data/30_spr_mig/HFP/22_SM_HFP__mean_grids4.csv") %>%
    dplyr::select(population,
                  SM_hfp_mean = mean_hfp) %>%
    dplyr::filter(population %notin% no_spr_mig)
  
  ## 8. Hunting  ---- 
  
  SM_hunt <- read.csv("./processed_data/30_spr_mig/hunting/21_SM_hunting_grids4.csv") %>%
    dplyr::select(population,
                  SM_hunt = mean_w_hunt) %>%
    dplyr::filter(population %notin% no_spr_mig)
  
  ## 10. Powerlines ----
  
  SM_power <- read.csv("./processed_data/30_spr_mig/powerlines/31_SM_powerlines.csv") %>%
    dplyr::select(population,
                  SM_power = mean_w_pl) %>%
    dplyr::filter(population %notin% no_spr_mig)
  
  
  
  
}
# IV. Breeding ----

{
  ## 1. LCST importance weighted ---- 
  
  BD_LCST <- read.csv("./processed_data/40_breeding/habitat_loss/ESA_CCI_LC/44_BD_ESACCI_LCST_minmax.csv") %>%
    dplyr::select(population,
                  BD_LCST_minmax = coef_glm)
  
  ## 2. Canopy density trends ----
  
  BD_tree_trends <- read.csv("./processed_data/40_breeding/habitat_loss/GTCCC/43_BD_GTCCC_country_minmax.csv") %>%
    dplyr::select(population,
                  BD_tree_minmax = coef_glm)
  
  ## 3. Canopy density mean ----
  
  BD_tree_mean <- read.csv("./processed_data/40_breeding/habitat_loss/GTCCC/44_BD_GTCCC_country_mean.csv") %>%
    dplyr::select(population,
                  BD_tree_mean = mean_t)
  
  ## 4. NDVI trends ----
  
  BD_NDVI <- read.csv("./processed_data/40_breeding/NDVI/42_BD_minmax_pop_NDVI.csv") %>%
    dplyr::select(population,
                  BD_NDVI_minmax = coef_lm)
  
  ## 5. HFP trends ----
  
  BD_hfp_trends <- read.csv("./processed_data/40_breeding/HFP/42_BD_2000max_pop_trends_HFP.csv") %>%
    dplyr::select(population,
                  BD_hfp_2000max = coef_lm)
  
  ## 6. HFP mean ----
  
  BD_hfp_mean <- read.csv("./processed_data/40_breeding/HFP/43_BD_mean_HFP.csv") %>%
    dplyr::select(population,
                  BD_hfp_mean = mean_hfp)
  
  
  ## 7. Rainfall trends ----
  
  BD_rain <- read.csv("./processed_data/40_breeding/climate/rainfall/42_BD_minmax_annualrainfall_trends.csv") %>%
    dplyr::select(population,
                  BD_rain_minmax = coef_lm)
  
  ## 7. Tmp trends ----
  
  BD_tmp <- read.csv("./processed_data/40_breeding/climate/temperature/42_BD_minmax_pop_tmp.csv") %>%
    dplyr::select(population,
                  BD_tmp_minmax = coef_lm)
  
  ## 8. scPDSI trends ----
  
  BD_scPDSI <- read.csv("./processed_data/40_breeding/climate/drought/42_BD_minmax_trends_scPDSI.csv") %>%
    dplyr::select(population,
                  BD_scPDSI_minmax = coef_lm_scPDSI)
  
  ## 9. Hunting trends ----
  
  BD_hunt <- read.csv("./processed_data/40_breeding/hunting/41_BD_hunting.csv") %>%
    dplyr::select(population,
                  BD_hunt = mean_hunt)
  
  ## 10. Agriculture intensification ----
  
  BD_ag_trends <- read.csv("./processed_data/40_breeding/ag_intensification/42_BD_minmax_trends_intrants.csv") %>%
    dplyr::select(population,
                  BD_fert_minmax = coef_fert,
                  BD_pest_minmax = coef_pest)
  
  ## 11. Agriculture intensification ----
  
  BD_ag_mean <- read.csv("./processed_data/40_breeding/ag_intensification/43_BD_mean_intrants.csv") %>%
    dplyr::select(population,
                  BD_fert_mean = mean_fert,
                  BD_pest_mean = mean_pest)
  
  ## i. Powerlines ----
  
  BD_power <- read.csv("./processed_data/40_breeding/powerlines/41_BD_powerlines.csv") %>%
    dplyr::select(population,
                  BD_power = mean_pl)
  
}

# Compilation

list_df <- list(erlob_trend_short,
                #Ecology
                tracks_info,
                bio_traits,
                #clutch_traits,
                pop_dist,
                # Non breeding
                NB_LCST,
                NB_tree_trends,
                NB_tree_mean,
                NB_NDVI,
                NB_rain, 
                NB_scPDSI,
                NB_hfp_trends,
                NB_hfp_mean,
                NB_hunt,
                NB_ag_trends,
                NB_ag_mean,
                # Autumn migration 
                AM_ntl_trends,
                AM_ntl_mean,
                AM_NDVI,
                AM_rain,
                AM_scPDSI,
                AM_hfp_trends,
                AM_hfp_mean,
                AM_hunt,
                AM_power, 
                # Spring migration
                SM_ntl_trends,
                SM_ntl_mean,
                SM_NDVI,
                SM_rain,
                SM_scPDSI,
                SM_hfp_trends,
                SM_hfp_mean,
                SM_hunt,
                SM_power,
                #Breeding
                BD_LCST,
                BD_tree_trends,
                BD_tree_mean,
                BD_NDVI,
                BD_rain,
                BD_tmp,
                BD_scPDSI,
                BD_hfp_trends,
                BD_hfp_mean,
                BD_hunt,
                BD_ag_trends,
                BD_ag_mean,
                BD_power) 


df_all <- purrr::reduce(list_df, 
              dplyr::left_join, 
              by = 'population')

write.csv(x = df_all, file= "./processed_data/df_all_new.csv", row.names = F)



