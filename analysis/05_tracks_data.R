## Import library ----
{
  library(sf)
  library(StereoMorph)
  library(lubridate)
  library(ggpubr)
  library(dplyr)
  library(units)
  `%notin%` <- Negate(`%in%`)
}

## Import raw data ----


data_moll <-  sf::st_read(dsn="./data/ds_final_25MAY2022a.gpkg") %>%
  dplyr::select(fix, sensor,species = sps,country, population = final_ds_id,id, f_bio_yr, period = bhvr1, dt, year, yday)

erlob_trend_short <- read.csv("./data/ERLoB_2021/erlob_track_short.csv") %>%
  # Delete Cic_cic_DEU trend stable, keep increasing according to PECBMS data (from index 89 in 2004 to 179 in 2016)
  
  dplyr::filter(population != "Cic_cic_DEU" | short_trend != "Stable")


# 1. Devices ----

all_device <- data_moll %>%
  st_drop_geometry() %>%
  select(population, sensor)


pop_device <- data.frame(population = unique(data_moll %>% st_drop_geometry %>% select(population)))
pop_device$sensor <- NA
for (p in 1:nrow(pop_device)){
  pop <- pop_device[p,1]
  a <- all_device %>% filter(population == pop)
  pop_device[p,2] <- names(which.max(table(a$sensor)))
  
}

pop_device$sensor[pop_device$population == "Cuc_can_SWE"] <- "PTT"

pop_device$sensor[pop_device$population == "Per_api_SWE"] <- "PTT"
pop_device$sensor[pop_device$population == "Cuc_can_GBR"] <- "PTT"
pop_device$sensor[pop_device$population == "Cuc_can_DNK"] <- "PTT"
pop_device$sensor[pop_device$population == "Cir_pyg_GBR"] <- "GPS"
pop_device$sensor[pop_device$population == "Mil_mig_DEU"] <- "PTT"


# 2. n tracks ----

all_pop <- data_moll %>%
  st_drop_geometry() %>%
  group_by(population) %>%
  summarise(n_id_all = n_distinct(id))

## a. n tracks winter ---- 

# Filter for tracks with very few points (<= 2 points)
weak_tracks_winter <- data_moll %>%
  dplyr::filter(period == "winter") %>%
  sf::st_drop_geometry() %>%
  dplyr::group_by(f_bio_yr) %>%
  dplyr::summarise(n = n()) %>%
  dplyr::filter(n <= 2) %>%
  dplyr::pull(f_bio_yr) 

# Filter winter data to exclude weak tracks
data_wint <- data_moll %>%
  dplyr::filter(period == "winter") %>%
  dplyr::rename(geometry = geom) %>% 
  dplyr::filter(!f_bio_yr %in% weak_tracks_winter) 
rm(weak_tracks_winter)


wint_pop <- data_wint %>%
  st_drop_geometry() %>%
  group_by(population) %>%
  summarise(n_id_wint = n_distinct(id))


## b. n tracks autumn ----

aut_mig <- data_moll %>%
  dplyr::filter(period == "aut_mig") %>%
  # Breeding
  dplyr::filter(f_bio_yr !=  "data_001_Cir_gal_ESP.a80423_bioyr_2011_2012" | yday >= 275 ) %>%
  # No trends for Italian osprey and Kaliningrad white storks 
  dplyr::filter(population != "Pan_hal_ITA" & population != "Cic_cic_KAL")

# Filter for tracks that have 1 point
weak_tracks_aut <- aut_mig %>%
  sf::st_drop_geometry() %>%
  dplyr::group_by(f_bio_yr) %>%
  dplyr::summarise(n= n()) %>%
  dplyr::filter(n <= 2) %>%
  dplyr::pull(f_bio_yr)

# n = 40 tracks
aut_mig <- aut_mig %>%
  dplyr::filter(f_bio_yr %notin% weak_tracks_aut)

aut_pop <- aut_mig %>%
  st_drop_geometry() %>%
  group_by(population) %>%
  summarise(n_id_aut = n_distinct(id))

## b. n tracks spring ----

spr_mig <- data_moll %>%
  dplyr::filter(period == "spr_mig")

# Filter for tracks that have 1 point
weak_tracks_spr <- spr_mig %>%
  sf::st_drop_geometry() %>%
  dplyr::group_by(f_bio_yr) %>%
  dplyr::summarise(n= n()) %>%
  dplyr::filter(n <= 2) %>%
  dplyr::pull(f_bio_yr)

# n = 35 tracks
spr_mig <- spr_mig %>%
  dplyr::filter(f_bio_yr %notin% weak_tracks_spr)

spr_pop <- spr_mig %>%
  st_drop_geometry() %>%
  group_by(population) %>%
  summarise(n_id_spr = n_distinct(id))

# Compile all -----

x <- full_join(pop_device, all_pop)
x <- full_join(x, wint_pop)
x <- full_join(x, aut_pop)

x <- full_join(x, spr_pop)

# Save: 
write.csv(x, "./processed_data/tracks_devices_nid.csv",row.names = F)

#
y <- x %>% 
  filter(short_trend != "Unknown") %>% 
  na.omit() %>% 
  
  filter(n_id_all > 2)  %>% 
  filter(n_id_aut > 2)  %>% 
  filter(n_id_spr > 2) %>% 
  filter(n_id_wint > 2)

table(x$sensor)


sps_flt <- y %>% pull(population)