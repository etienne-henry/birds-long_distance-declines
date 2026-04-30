source("analysis/61_pecbms_compilation.R")


# Correspondence between population to species
population_to_species <- read.csv2('data/00_raw_data/species/population_to_species.csv')

# Import BD habitats from Storchova2018
BD_hab <- read.delim("data/00_raw_data/habitat_loss/classification/Storchova2018/life_history_characteristics_euro_birds.txt") |>
  dplyr::mutate(
    Forest = pmax(Deciduous.forest, Coniferous.forest, Woodland, na.rm = TRUE),
    Shrubland = Shrub,
    Savannah = Savanna,
    Grassland = pmax(Tundra, Grassland, na.rm = TRUE),
    Wetlands = pmax(Mountain.meadows, Reed, Swamps, Marine, Freshwater, na.rm = TRUE),
    Bare_areas = pmax(Desert, Rocks, na.rm = TRUE),
    Urban = Human.settlements) |>
  dplyr::select(
    Latin = Species,
    Forest, Shrubland, Savannah, Grassland,
    Wetlands, Bare_areas, Urban) |>
  dplyr::filter(Latin %in% population_to_species$Latin)





# extract slop

df_slopes <- df_flt |>
  dplyr::group_by(group, fam, sp, population) |>
  dplyr::summarise(
    slope_index = coef(lm(index ~ year))[2],
    slope_nb_lcst = coef(lm(nb_lcst ~ year))[2],
    slope_bd_lcst = coef(lm(bd_lcst ~ year))[2],
    slope_nb_ndvi = coef(lm(nb_ndvi ~ year))[2],
    slope_bd_ndvi = coef(lm(bd_ndvi ~ year))[2],
    slope_nb_drought = coef(lm(nb_drought ~ year))[2],
    slope_bd_drought = coef(lm(bd_drought ~ year))[2],
    .groups = "drop")



df_flt <- df |> 
  tidyr::drop_na() |>
  dplyr::filter(!grepl("Cic_cic",population) & !grepl("Cir_aer",population)) |>
  dplyr::filter(population != "Acr_pal_LTU", population != "Hir_rus_LTU") |>
  dplyr::filter(!(population == "Lan_col_GRC" & year == 2017)) |>
  dplyr::filter(!(population == "Upu_epo_CZE" & year == 1992)) |>
  dplyr::filter(!(population == "Upu_epo_CZE" & year == 1998)) |>
  dplyr::select(group, fam, sp, population, year, index, index_se, 
                nb_lcst, bd_lcst, nb_ndvi, bd_ndvi, nb_drought, bd_drought)

a <- df_flt |>
  dplyr::filter(population == "Sax_rub_GBR")
a

coef(lm(a$index ~ a$year))
# extract slop

df_slopes <- df_flt |>
  dplyr::group_by(group, fam, sp, population) |>
  dplyr::summarise(
    slope_index = coef(lm(index ~ year))[2],
    slope_nb_lcst = coef(lm(nb_lcst ~ year))[2],
    slope_bd_lcst = coef(lm(bd_lcst ~ year))[2],
    slope_nb_ndvi = coef(lm(nb_ndvi ~ year))[2],
    slope_bd_ndvi = coef(lm(bd_ndvi ~ year))[2],
    slope_nb_drought = coef(lm(nb_drought ~ year))[2],
    slope_bd_drought = coef(lm(bd_drought ~ year))[2],
    .groups = "drop")

df_slopes <- df_slopes |>
  dplyr::mutate_if(slope_index > 0, "Increasing", "Decreasing")

df_slopes <- df_slopes |>
  dplyr::mutate(
    slope_direction = dplyr::if_else(slope_index > 0, "Increasing", "Decreasing")
  )


a <- df_slopes |> 
  dplyr::group_by(sp,slope_direction) |>
  dplyr::summarise(n_trends = dplyr::n())

var_scale <- c(
  "slope_index", 
  "slope_nb_lcst", "slope_bd_lcst",
  "slope_nb_ndvi", "slope_bd_ndvi",
  "slope_nb_drought", "slope_bd_drought")

# Scale all predictors (z-score: mean=0, sd=1)
df_sc <- df_slopes |>
  dplyr::mutate(across(all_of(var_scale), ~ as.numeric(scale(.))))

hist(df_sc$slope_index)
model_trend1 <- lmerTest::lmer(slope_index ~ 
                                 slope_nb_drought + slope_bd_drought + 
                                 slope_nb_lcst + slope_bd_lcst + 
                                 slope_nb_ndvi + slope_bd_ndvi +
                                 (1 | sp),
                               data = df_sc,
                               REML = FALSE,         # needed for AIC-based model selection
                               na.action = na.fail)

summary(model_trend1)

#  Or extract regression line

detrend <- function(x, year) {
  #trend <- loess(x ~ year, span = 2)$fitted
  trend <- fitted(lm(x ~ year))
  list(trend = trend, anom = x - trend)
}

var <- c("index","nb_drought", "bd_drought",
         "nb_lcst", "bd_lcst", 
         "nb_ndvi", "bd_ndvi")

df_detrends <- data.frame(sapply(var, function(v) detrend(df_flt[[v]], df_flt$year)$trend))
#anoms  <- sapply(pred_names, function(v) detrend(df_sc[[v]], df_sc$year)$anom)
#pop_t   <- detrend(df_flt$index, df_flt$year)

df_detrends <- df_detrends |>
  dplyr::mutate(group = df_flt$group, fam = df_flt$fam, sp = df_flt$sp, population = df_flt$population, year = df_flt$year )

df_detrends_sc <- data.frame()
list_pop <- unique(df_detrends$population)

for (pop in list_pop){
  
  one_pop <- df_detrends |>
    dplyr::filter(population == pop)
  
  one_pop_sc <- one_pop |>
    dplyr::mutate(across(all_of(var), ~ as.numeric(scale(.))))
  
  df_detrends_sc <- dplyr::bind_rows(df_detrends_sc, one_pop_sc)
  
}
model_trend2 <- lmerTest::lmer(index ~ nb_drought + bd_drought + 
                                 nb_lcst + bd_lcst + 
                                 nb_ndvi + bd_ndvi +
                                 (1 | population),   # random intercept per species
                               data = df_detrends_sc,
                               REML = FALSE,         # needed for AIC-based model selection
                               na.action = na.fail)

