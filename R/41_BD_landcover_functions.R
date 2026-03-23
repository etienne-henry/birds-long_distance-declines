
extract_hab_per_pop <- function(one_pop, raster, pop, year) {
  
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

  su_ESA_hab <- frac_su %>%
    tidyr::pivot_longer(everything()) %>%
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
    dplyr::select(population, year, ESACCI_code, value)
  
  return(pop_year_su_ESA_hab)
}

#' Parameters: 
#'  df_cover_frac: Data frame containing cover fraction data with ESACCI codes.
#'  pop: Population code for which habitat suitability is being assessed.
#'  crosswalk_IUCN_ESACCI: Data frame linking IUCN habitat codes to ESA CCI habitat codes.
#'  habitats_BD_IUCN: Data frame containing IUCN habitat classifications and their importance.
#'  population_to_species: Data frame mapping population codes to species.
#' Return value: 

sps_habitat_suitability <- function(df_cover_frac, pop,crosswalk_IUCN_ESACCI,habitats_BD_IUCN,population_to_species){

  # df_cover_frac <- one_pop_hab
  #pop <- "Cir_aer"
  # crosswalk_hab_ESACCI <- crosswalk_hab_ESACCI
  # habitats_BD_IUCN <- habitats_BD_IUCN
  # population_to_species <- population_to_species
  
  # Check if population code exists 
  if (!pop %in% population_to_species$Code) {
    stop("Population code not found in population_to_species")
  }
  species <- population_to_species$Latin[population_to_species$Code == pop]
  
  # Ensure habitats_BD_IUCN contains required columns
  required_cols <- c("sps", "class_habitats_IUCN", "importance")
  if (!all(required_cols %in% colnames(habitats_BD_IUCN))) {
    stop("Missing required columns in habitats_BD_IUCN")
  }
  
  # Filter habitats by species
  habitats_BD_IUCN_sps <- habitats_BD_IUCN %>%
    dplyr::filter(sps == species) %>%
    dplyr::select(-season,-suitability)
  
  # Validate importance values
  if (!all(habitats_BD_IUCN_sps$importance %in% c("Yes", "No"))) {
    stop("Importance column contains invalid values")
  }
  
  # Extract important and non-important habitats
  habitats_IUCN_imp <- habitats_BD_IUCN_sps$class_habitats_IUCN[habitats_BD_IUCN_sps$importance == "Yes"] 
  habitats_IUCN_no_imp <- habitats_BD_IUCN_sps$class_habitats_IUCN[habitats_BD_IUCN_sps$importance == "No"] 
  
  # Ensure crosswalk_IUCN_ESACCI contains required columns
  required_cols_crosswalk <- c("IUCN_code", "ESA_CCI_code")
  if (!all(required_cols_crosswalk %in% colnames(crosswalk_IUCN_ESACCI))) {
    stop("Missing required columns in crosswalk_IUCN_ESACCI")
  }
  
  # Map IUCN habitats to ESACCI habitats
  
  habitats_ESACCI_imp <- crosswalk_IUCN_ESACCI %>%
    dplyr::filter(IUCN_code %in% habitats_IUCN_imp)
  
  habitats_ESACCI_no_imp <- crosswalk_IUCN_ESACCI %>%
    dplyr::filter(IUCN_code %in% habitats_IUCN_no_imp)
  
  habitats_imp    <- habitats_ESACCI_imp$ESA_CCI_code
  habitats_no_imp <- habitats_ESACCI_no_imp$ESA_CCI_code
  
  if(pop == "Hie_pen") {
    
    habitats_no_imp <- c("50","61","71","80","81","82","90","201","12")
    
  }
  
  # Ensure df_cover_frac contains ESACCI_code
  if (!"ESACCI_code" %in% colnames(df_cover_frac)) {
    stop("df_cover_frac is missing the ESACCI_code column")
  }
  
  # Filter and label cover fraction data
  df_cover_frac_suit_imp <- df_cover_frac %>%
    dplyr::filter(as.character(ESACCI_code) %in% habitats_imp ) %>%
    dplyr::mutate(importance = "Yes")
  
  df_cover_frac_suit_no_imp <- df_cover_frac %>%
    dplyr::filter(as.character(ESACCI_code) %in% habitats_no_imp ) %>%
    dplyr::mutate(importance = "No")
  
  df_cover_frac_suit <- bind_rows(df_cover_frac_suit_imp,df_cover_frac_suit_no_imp) 
  
  # Combine and order results
  df_cover_frac_suit <- df_cover_frac_suit[order(df_cover_frac_suit$ESACCI_code),]
  
  return(df_cover_frac_suit)
}
