################ Title: 00_ERLoB extraction  ################ 

## Author: Etienne G. Henry
## Date: 15 November 2023

# Initialization ----

## Import library ----

require(tidyverse)
require(sf)
require(countrycode)
require(readxl)

library(ggplot2)

'%!in%' <- function(x,y)!('%in%'(x,y))

## Import data set ----

population_to_species <- read.csv2('./data/sps_list.csv')

sps_list <- population_to_species$Latin
populations_list <- scan("./data/populations_list.txt", what = "", quiet=TRUE)

# Get ErLob: extract populations and population trends

erlob_raw <- readxl::read_excel("./data/ERLoB_2021/ERLoB2021_final_master_tables_national&Europe.xlsx", sheet = "2021_Breeding_national")

#length(unique(erlob_raw$`Species scientific name`))
erlob_all <- readxl::read_excel("./data/ERLoB_2021/ERLoB2021_final_master_tables_national&Europe.xlsx", sheet = "2021_Breeding_national") |>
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


erlob_all <- erlob_all |>
  dplyr::mutate(ISO3=countrycode::countrycode(erlob_all$ISO2, origin = 'iso2c', destination = 'iso3c')) 

# Manual corrections
erlob_all$ISO3[erlob_all$ISO2 == "XK"] <- "XXK"
erlob_all$short_period[erlob_all$ISO3 == "XXK"] <- "2007-2018"

# erlob_all$short_period[erlob_all$ISO3 == "XXK"] <- "2006-2018"

erlob_all$ISO3[erlob_all$ISO2 == "GIB"] <- "GIB"
erlob_all$ISO2[erlob_all$ISO2 == "GIB"] <- "GI"


erlob_all <- erlob_all |>
  # 2 sps absent of our dataset and same code as "Acrocephalus paludicola" and "Phylloscopus trochilus"
  dplyr::filter(species %!in% c("Acrocephalus palustris", "Phylloscopus trochiloides")) |>
  dplyr::mutate(sps = paste0(substr(species, start = 1, stop = 3),
                      "_",
                      substr(sub("^\\S+\\s+", '', species),
                             start = 1,
                             stop = 3)),
       population = paste0(sps,"_",ISO3))


# Short period trend
erlob_all <- erlob_all |>
  dplyr::filter(!is.na(short_trend))

erlob_all$short_trend <- factor(erlob_all$short_trend,
                           levels=c("Increasing","Stable","Fluctuating","Decreasing","Unknown" ))


erlob_track <- erlob_all |>
  dplyr::filter(population %in% populations_list)

erlob_track_short <- erlob_track |>
  dplyr::select(population,ISO3,short_period,short_trend) |>
  # Delete Cic_cic_DEU trend stable, keep increasing according to PECBMS data (from index 89 in 2004 to 179 in 2016)
  
  dplyr::filter(population != "Cic_cic_DEU" | short_trend != "Stable")

#write.csv(erlob_track_short,"./data/erlob_track_short.csv",row.names = F)

# Long period trend
erlob_all <- erlob_all |>
  dplyr::filter(!is.na(long_trend))


erlob_all$long_trend <- factor(erlob_all$long_trend,
                                levels=c("Increasing","Stable","Fluctuating","Decreasing","Unknown" ))

erlob_track <- erlob_all |>
  dplyr::filter(population %in% populations_list)


erlob_track_long <- erlob_track |>
  dplyr::select(population,long_period,long_trend)

#write.csv(erlob_track_long,"./data/erlob_track_long.csv",row.names = F)

rm(erlob_all, erlob_raw)

setdiff(populations_list,erlob_track$population)


# Absence of population trends from: 
# - Ciconia ciconia KAL (Kaliningrad)
# - Pandion haliaetus ITA (Italie)



# Plot ----

a <- erlob_track %>%
  dplyr::select(population, short_trend, short_period) %>%
  tidyr::separate(col = short_period, into = c("min", "max"), sep = "\\-")


ggplot(a, aes(y=population))+
  geom_linerange(aes(xmin=min,xmax=max,colour=factor(short_trend)),linetype=2)+
  geom_point(aes(x=min,colour=factor(short_trend)),size=2)+
  geom_point(aes(x=max,colour=factor(short_trend)),size=2)+
  xlab("") + ylab("Populations")+
  scale_color_manual(name = "Trends",values=c("#1a9641","#a6d96a","#f4a582","#ca0020","#999999"))+
  theme_bw()+
  theme(axis.text.y = element_text(size = 5,angle = 45),
        axis.text.x = element_text(angle = 45, size = 8,vjust = 1, hjust=1))
  



rm(list = ls())
graphics.off()







  


