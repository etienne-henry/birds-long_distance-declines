
# Download Species national indices from Brlík et al. (2021)
df <- data.table::fread("https://zenodo.org/record/4590199/files/national_indices2017.csv?download=1") |>
  # Pass from wide to long format
  tidyr::pivot_longer(
    cols = -c(species, euring_code, scheme, type),
    names_to = "Year",
    values_to = "value") |>
  tidyr::pivot_wider(
    id_cols = c(species, euring_code, scheme, Year),
    names_from = type,
    values_from = value,
    values_fn = sum) |>
  dplyr::select(
    Code = euring_code,
    Species = species,
    CountryGroup = scheme,
    Year,
    Index = index,
    Index_SE = se) |>
  tidyr::drop_na() |>
  dplyr::mutate(
    Year = as.character(Year),  # preserves "begin-end" monitoring labels
    Species = dplyr::recode(
      Species,
      "Delichon urbica" = "Delichon urbicum"))


#df$Species <- as.factor(df$Species)

df$Year <- as.integer(df$Year)

df_t <- df |>
  dplyr::filter(CountryGroup != "Germany East" | Species != "Ciconia ciconia")

df_t$CountryGroup[df_t$CountryGroup=="Germany West"] <- "Germany"
df_t$CountryGroup[df_t$CountryGroup=="Germany East"] <- "Germany"

df_t <- df_t |>
  dplyr::group_by(Species, 
                  CountryGroup, 
                  Year) |>
  dplyr::summarise(Index = mean(Index, na.rm= T), 
                    Index_SE = mean(Index_SE, na.rm=T)) |>
  dplyr::ungroup()
  
df_p <- df_t |>
  tidyr::separate(col=Species, into=c('genus', 'sps'), sep=' ') |>
  dplyr::mutate(genus = stringr::str_extract(genus, "^.{3}")) |>
  dplyr::mutate(sps = stringr::str_extract(sps, "^.{3}"))

df_p$iso3 <- countrycode::countrycode(df_p$CountryGroup, origin = 'country.name', destination = 'iso3c')

df_f <- df_p |>
  dplyr::mutate( population = paste(genus, sps, iso3, sep= "_")) |>
  dplyr::select(-c(genus, sps,CountryGroup, iso3))

#length(unique(df_f$population))

pop_list <- readRDS('data/00_raw_data/species/population_list.RData')

pec_pop <- df_f |>
  dplyr::filter(population %in% pop_list) |>
  dplyr::rename(year = Year, 
                pecbms_index = Index, 
                pecbms_se = Index_SE)

message(
  "Number of populations with PECBMS data = ", length(unique(pec_pop$population)))

write.csv(x = pec_pop, file= "data/00_raw_data/PECBMS/trends_year_PECBMS.csv", row.names = F)

pec_df <- data.frame()

for (i in unique(pec_pop$population)){
  
  #i <- "Mer_api_PRT"
  
  pec_one_pop <- pec_pop |>
    dplyr::filter(population == i)

  y_min <- min(pec_one_pop$year)
  y_max <- max(pec_one_pop$year)

  model <- lm(pecbms_index~year, data= pec_one_pop)
  
  coef_reg <- as.numeric(model$coefficients[2])
  
  pec_one_df <- data.frame(
    population = i, 
    trend_pecbms = coef_reg, 
    pecbms_period = paste0(as.character(y_min),"-",as.character(y_max)))
  
  pec_df <- dplyr::bind_rows(pec_df, pec_one_df)
  
}

write.csv(x = pec_df, file= "data/01_derived_data/50_trends/trends_PECBMS.csv", row.names = F)

# Compile with erlob trends

erlob_trend <- read.csv("data/01_derived_data/50_trends/erlob_trends.csv")
demo_trend <- dplyr::left_join(erlob_trend, pec_df, by = "population")

write.csv(x = demo_trend, file= "data/01_derived_data/50_trends/demo_trends.csv", row.names = F)
