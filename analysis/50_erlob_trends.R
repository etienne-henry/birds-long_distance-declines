# Extract demographic trends from the European Red List of Birds (2021) for populations for which we have tracking data

## Author: Etienne G. Henry
## Date: 15 November 2023

# Initialization ----

## Import species list ----
sps_list <- read.csv2('data/00_raw_data/species/population_to_species.csv') |>
  dplyr::pull(Latin)

## Import population list ----
populations_list <-  sf::st_read(dsn="./data/00_raw_data/tracking_data/ds_final_25MAY2022a.gpkg") |>
  dplyr::pull(final_ds_id) |>
  unique()

## Import population trends from the ERLOB ----
erlob_all <- readxl::read_excel("data/00_raw_data/ERLoB_2021/ERLoB2021_final_master_tables_national&Europe.xlsx", sheet = "2021_Breeding_national") |>
  dplyr::rename(ISO2 = "Country/territory", 
                species = "Species scientific name",
                sub_sp = "Subspecific population",
                short_period = "Short-term population trend period",
                short_trend = "Short-term population trend direction",
                short_min = "Short-term population trend minimum",
                short_max ="Short-term population trend maximum",
                short_best = "Short-term population trend best single value",
                long_period = "Long-term population trend period",
                long_trend = "Long-term population trend direction",
                long_min = "Long-term population trend minimum",
                long_max ="Long-term population trend maximum",
                long_best = "Long-term population trend best single value") |>
  dplyr::select(ISO2, species,
                short_period, short_trend, short_min, short_max, short_best,
                long_period, long_trend, long_min, long_max, long_best) |>
  dplyr::mutate(short_trend = ifelse(short_trend == "S", "Stable",
                                     ifelse(short_trend == "F", "Fluctuating",
                                            ifelse(short_trend == "I", "Increasing",
                                                   ifelse(short_trend == "D", "Decreasing",
                                                          ifelse(short_trend %in% c("U","UNK"), "Unknown", NA))))),
                long_trend = ifelse(long_trend == "S", "Stable",
                                    ifelse(long_trend == "F", "Fluctuating",
                                           ifelse(long_trend == "I", "Increasing",
                                                  ifelse(long_trend == "D", "Decreasing",
                                                         ifelse(long_trend %in% c("U","UNK"), "Unknown", NA))))),
                ISO2 = ifelse(ISO2 == "UK", "GB",ISO2)) 

# Convert ISO2 to ISO3
erlob_all <- erlob_all |>
  dplyr::mutate(ISO3=countrycode::countrycode(erlob_all$ISO2, origin = 'iso2c', destination = 'iso3c'))  # Unknown codes: PTAC, PTMA, ESIC

# Manual corrections
erlob_all$ISO3[erlob_all$ISO2 == "XK"] <- "XXK" # Kosovo
erlob_all$short_period[erlob_all$ISO3 == "XXK"] <- "2007-2018"

erlob_all$ISO3[erlob_all$ISO2 == "GIB"] <- "GIB" # Gibraltar
erlob_all$ISO2[erlob_all$ISO2 == "GIB"] <- "GI"

# Convert the species name into a population code: e.g., Merops apiaster from Portugal = Mer_api_PRT
erlob_all <- erlob_all |>
  # 2 sps absent of our dataset and same code as "Acrocephalus paludicola" and "Phylloscopus trochilus"
  dplyr::filter(!species %in% c("Acrocephalus palustris", "Phylloscopus trochiloides")) |>
  dplyr::mutate(sps = paste0(substr(species, start = 1, stop = 3),
                      "_",
                      substr(sub("^\\S+\\s+", '', species),
                             start = 1,
                             stop = 3)),
       population = paste0(sps,"_",ISO3))

# Factor
erlob_all$short_trend <- factor(erlob_all$short_trend,
                           levels=c("Increasing","Stable","Fluctuating","Decreasing","Unknown" ))
erlob_all$long_trend <- factor(erlob_all$long_trend,
                                levels=c("Increasing","Stable","Fluctuating","Decreasing","Unknown" ))

## Filter the populations for which we have tracking data ----
erlob_track <- erlob_all |>
  dplyr::select(population,species,ISO3,short_period,short_trend,long_period,long_trend) |>
  dplyr::filter(population %in% as.character(populations_list)) |>
  # Delete Cic_cic_DEU trend stable, keep increasing according to PECBMS data (from index 89 in 2004 to 179 in 2016)
  dplyr::filter(population != "Cic_cic_DEU" | short_trend != "Stable")


missing <- setdiff(populations_list, erlob_track$population)

cat(
  sprintf(
    "Number of populations: %d\nMissing populations: %s\n",
    nrow(erlob_track),
    if (length(missing) == 0) "None" else paste(missing, collapse = ", ")
  )
)

# Save data
write.csv(erlob_track,"data/01_derived_data/50_erlob_trends/erlob_trends.csv",row.names = F)






  


