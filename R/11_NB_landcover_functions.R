

extract_hab_winter_per_pop <- function(one_pop, raster, pop, year) {
  
  #one_pop <- one_pop
  #raster <- habitats_NB_IUCN
  #pop <- l
  #year <- year
  
  # To match raster crs
  d_sf <- one_pop %>%
    sf::st_transform(crs = crs(raster)) %>%
    dplyr::mutate(population = pop)
  
  
  # Filter per habitat 
  
  ## 1. Method raster::freq --> number of land cover cells per type covered by all polygons
  #n_su <- exact_extract(raster, d_sf, "count")
  #n_su$spatial_u <- d_sf$seqnum
  
  ## 2. Method exactextractr::exact_extract --> fraction of raster cells land cover value
  frac_su <- exactextractr::exact_extract(x = raster, 
                                          y= d_sf,
                                          fun = "frac",
                                          progress = F)

  
  
  frac_su$spatial_u <- d_sf$seqnum

  su_ESA_hab <- frac_su %>%
    tidyr::pivot_longer(!spatial_u)  %>%
    tidyr::separate(name, c("frac", "ESACCI_code"), "_") %>%
    dplyr::select(-frac)


  ## 3. Freq (number of cell per cat) with exact extract  
  # freq_su <- exactextractr::exact_extract(raster, d_sf, c('count', 'frac')) %>%
  #   mutate(across(starts_with('frac'), function(x) x * count))  %>%
  #   rename_with(function(n) n)
  # freq_su$spatial_u <- d_sf$seqnum
  # 
  # su_ESA_hab <- freq_su %>%
  #   dplyr::select(-count) %>%
  #   tidyr::pivot_longer(!spatial_u)  %>%
  #   tidyr::separate(name, c("frac", "ESACCI_code"), "_") %>%
  #   dplyr::select(-frac)
  
  su_ESA_hab$value <-   round(su_ESA_hab$value, digits = 8)
  
  pop_year_su_ESA_hab <- su_ESA_hab %>%
    dplyr::mutate(population = l, year = year ) %>%
    dplyr::select(population, year, spatial_u, ESACCI_code, value)
  
  return(pop_year_su_ESA_hab)
}


