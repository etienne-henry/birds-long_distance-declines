# 11. Non-Breeding Land Cover Suitability Trends ----

## a. Extract land cover fraction within each spatial unit ----

# List population
pop_winter <- unique(winter_pop_space_units$population)

spatial_units_hab <- data.frame()

for (p in pop_winter){
  
  cat(p, round(match(p,pop_winter)*100/length(pop_winter), digits=1),"%")
 
  one_pop <- winter_pop_space_units |>
    dplyr::filter(population == p)
  
  seqnum <- one_pop$seqnum 
  
  erlob_pop <- erlob_trend |>
    dplyr::filter(population == p)

  max_p <- as.numeric(max(erlob_pop$erlob_short_max, erlob_pop$pecbms_max, na.rm=T))

  trend_period <- as.character(seq(1992, max_p))
    
  for (year in trend_period){
    
    cat("\n",year,"\n")
    
    if (year == 1992) { next }
    
    year_extract <- as.numeric(year) - 1
    
    # Extraction of land cover ESA CCI
 
    ifelse(year_extract %in% c("2016","2017","2018","2019"),
           raster <- terra::rast(paste0("data/00_raw_data/habitat_loss/ESA_CCI_LC/C3S-LC-L4-LCCS-Map-300m-P1Y-",
                                        as.character(year_extract),
                                        "-v2.1.1.tif")),
           
           raster <- terra::rast(paste0("data/00_raw_data/habitat_loss/ESA_CCI_LC/ESACCI-LC-L4-LCCS-Map-300m-P1Y-",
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
      dplyr::mutate(population = p, year = year ) |>
      dplyr::select(population, year, spatial_u, ESACCI_code, value)
    
    spatial_units_hab <- rbind(spatial_units_hab,pop_year_su_ESA_hab)
  }
  
  spatial_units_hab <- spatial_units_hab |>
    dplyr::arrange(year) |>
    dplyr::mutate(value = round(value, digits = 8)) |>
    dplyr::mutate(year = as.numeric(year))
  
}

# Save intermediate data
write.csv(spatial_units_hab, "data/01_derived_data/10_winter/habitat_loss/ESA_CCI_LC/12_NB_ESACCI_hab_1993max.csv",row.names = F)

## b. Filter for non-breeding suitable habitats ----
spatial_units_hab <- read.csv("data/01_derived_data/10_winter/habitat_loss/ESA_CCI_LC/12_NB_ESACCI_hab_1993max.csv")

# Import table of suitable non-breeding habitats
habitats_NB <- readxl::read_excel("data/00_raw_data/habitat_loss/classification/NB_habitats.xlsx") |>
  dplyr::rename(rational = 'Rational from Bird of the World')

# Crosswalk between ESA CCI Land Cover classes and habitat classification
crosswalk_hab_ESACCI <- readxl::read_excel("data/00_raw_data/habitat_loss/classification/Lumbierres_hab_ESACCI_crosswalk.xlsx") |>
  dplyr::mutate(ESA_CCI_code = as.character(ESA_CCI_code))

# Correspondance between population to species
population_to_species <- read.csv2('data/00_raw_data/species/population_to_species.csv')

pop_winter <- unique(spatial_units_hab$population)

su_suit_hab <- data.frame()

for (p in pop_winter){

  cat("\n",p, round(match(p,pop_winter)*100/length(pop_winter), digits=1),"%","\n")

  one_pop_hab <- spatial_units_hab |>
    dplyr::filter(population == p)
  
  pop <- sub("(.*?_.*?)_.*", "\\1", p)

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
  
  su_ESA_frac_hab_suit <- df_cover_frac_suit[order(df_cover_frac_suit$spatial_u,df_cover_frac_suit$ESACCI_code),]

  su_suit_hab <- rbind(su_suit_hab,su_ESA_frac_hab_suit)
}

pop_suit_hab <- su_suit_hab |>
  dplyr::group_by(population, year, spatial_u) |>
  dplyr::summarise(suit_cov = sum(value)) |>
  dplyr::arrange(population, year)

write.csv(pop_suit_hab, "data/01_derived_data/10_winter/habitat_loss/ESA_CCI_LC/13_NB_ESACCI_suithab_1993max.csv",row.names = F)

# Select period over which we want to calculate trends
pop_suit_hab_minmax <- select_minmax_trend(
  list_pop = pop_winter,
  trend = "short_trend",
  spatial_units_year_var = pop_suit_hab)

# Save intermediate data
write.csv(pop_suit_hab_minmax, "data/01_derived_data/10_winter/habitat_loss/ESA_CCI_LC/13_NB_ESACCI_suithab_minmax.csv",row.names = F)

## c. Averaged across polygons ---- 
pop_suit_hab <- read.csv( "data/01_derived_data/10_winter/habitat_loss/ESA_CCI_LC/13_NB_ESACCI_suithab_1993max.csv")

# Add days of presence and weight according to days spent in each cell
su_w <- winter_pop_space_units |>
  sf::st_drop_geometry() |>
  dplyr::mutate(pop_su = paste(population, seqnum, sep = "-")) |>
  dplyr::select(pop_su, day_presence_w)

pop_suit_hab_paste <- pop_suit_hab |>
  dplyr::mutate(pop_su = paste(population, spatial_u, sep = "-")) |>
  dplyr::select(-population, -spatial_u)

pop_suit_hab_suw <- dplyr::left_join(pop_suit_hab_paste,su_w, keep=F) |>
  tidyr::separate(col = pop_su, into = c("population", "spatial_u"), sep="-") |>
  dplyr::select(population, year, suit_cov, day_presence_w) |>
  dplyr::mutate(day_presence_w =  round(day_presence_w, digits = 4))

pop_suit_hab_w <- pop_suit_hab_suw |>
  dplyr::group_by(population,year) |>
  dplyr::summarize(w_suit_hab = round(weighted.mean(suit_cov, day_presence_w,na.rm=T), digits = 5),
            suit_hab  = round(mean(suit_cov,na.rm=T), digits = 5)  )

write.csv(pop_suit_hab_w, "data/01_derived_data/10_winter/habitat_loss/ESA_CCI_LC/14_NB_ESACCI_LCST_timeseries_1993max.csv",row.names = F)

## d. Extract land cover suitability trends: glm(frac_suit_hab~year, family=binomial(link="logit") ) per land cover class ----

list_pop <- unique(pop_suit_hab_w$population)

df_tot_w <- data.frame()

for (l in list_pop){
  
  cat("\n",l, round(match(l,list_pop)*100/length(list_pop), digits=1),"%","\n")
  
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
  df_tot_w <- dplyr::bind_rows(df_tot_w, df)

}

# Save final data
write.csv(df_tot_w, "data/01_derived_data/10_winter/habitat_loss/ESA_CCI_LC/15_NB_ESACCI_LCST_minmax.csv",row.names = F)

# e. Plot boxplot ----

df <- dplyr::left_join(erlob_trend_short, df_tot) |>
  dplyr::rename(var = coef_glm,
                trend = short_trend)

main_title <- "Non weighted LCST NB"
y_axis <- "Coefficients from GLM 1992-max"

path <- "figures/winter/habitat_loss/ESA_CCI_LC"

fp <- file.path(path, paste0("NB_nw_LCST_1992max", ".png"))

p <- plot_boxplot(df, main_title, y_axis, test_y = 0.02,fp)