################ Title: Raster processing  ################ 

#   - Process NDVI rasters into monthly and yearly summaries
#   - Split CRU rainfall, temperature, and scPDSI NetCDF layers
#     into monthly GeoTIFFs and derive yearly summaries
#   - Rasterize country-level agricultural intensification
#     indicators (pesticides and fertilizers)

# Author: Etienne G. Henry


# Settings
# =========================================================

months_chr <- sprintf("%02d", 1:12)

# ---- Paths ----
ndvi_dir <- "data/00_raw_data/NDVI/PKU_GIMMS_NDVI_AVHRR_MODIS_consolidated"
ndvi_year_dir <- "data/00_raw_data/NDVI/NDVI_year"
ndvi_month_dir <- "data/00_raw_data/NDVI/NDVI_month"

rain_nc <- "data/00_raw_data/climate/rainfall/cru_ts4.07.2011.2020.pre.dat.nc"
rain_dir <- "data/00_raw_data/climate/rainfall"

temp_nc <- "data/00_raw_data/climate/temperature/cru_ts4.07.2011.2020.tmp.dat.nc"
temp_dir <- "data/00_raw_data/climate/temperature"

drought_dir <- "data/00_raw_data/climate/drought"

country_shp <- "./data/GIS_layers/st_area_50m.shp"

pest_dir <- "data/00_raw_data/ag_intensification/Inputs_Pesticides_Use_E_All_Data_(Normalized)"
fert_dir <- "data/00_raw_data/ag_intensification/Inputs_FertilizersNutrient_E_All_Data_(Normalized)"

dir.create(ndvi_year_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(ndvi_month_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(pest_dir, "plots"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(fert_dir, "plots"), recursive = TRUE, showWarnings = FALSE)

# =========================================================
# Helper functions
# =========================================================

read_ndvi_halfmonth <- function(year, month, half, na_value = 65535) {
  file_path <- file.path(
    ndvi_dir,
    paste0(
      "PKU_GIMMS_NDVI_V1.2_",
      year,
      month,
      half,
      ".tif"
    )
  )

  r <- terra::rast(file_path)

  # Dataset is expected to contain two bands: value and error
  names(r) <- c("value", "error")
  r <- r[["value"]]

  # Replace fill value with NA
  r <- terra::ifel(r == na_value, NA, r)

  return(r)
}

write_monthly_layers_from_netcdf <- function(nc_path, out_dir, suffix) {
  x <- terra::rast(nc_path)

  for (k in seq_len(terra::nlyr(x))) {
    r <- x[[k]]
    r_time <- terra::time(r)

    year_str <- as.character(lubridate::year(r_time))
    month_str <- sprintf("%02d", lubridate::month(r_time))

    out_file <- file.path(
      out_dir,
      paste0("cru_ts4_07_", year_str, "_", month_str, "_", suffix, ".tif")
    )

    terra::writeRaster(r, out_file, overwrite = TRUE)
    message("Written: ", basename(out_file))
  }
}

sum_yearly_rasters <- function(years, in_dir, in_pattern_fun, out_pattern_fun) {
  for (y in years) {
    monthly_files <- vapply(
      months_chr,
      function(m) file.path(in_dir, in_pattern_fun(y, m)),
      character(1)
    )

    r_stack <- terra::rast(monthly_files)
    r_year <- sum(r_stack, na.rm = TRUE)

    out_file <- file.path(in_dir, out_pattern_fun(y))
    terra::writeRaster(r_year, out_file, overwrite = TRUE)

    message("Written: ", basename(out_file))
  }
}

mean_yearly_rasters <- function(years, in_dir, in_pattern_fun, out_dir, out_pattern_fun) {
  for (y in years) {
    monthly_files <- vapply(
      months_chr,
      function(m) file.path(in_dir, in_pattern_fun(y, m)),
      character(1)
    )

    r_stack <- terra::rast(monthly_files)
    r_year <- mean(r_stack, na.rm = TRUE)

    out_file <- file.path(out_dir, out_pattern_fun(y))
    terra::writeRaster(r_year, out_file, overwrite = TRUE)

    message("Written: ", basename(out_file))
  }
}

make_country_template <- function(v, ncol = 10000, nrow = 10000) {
  terra::rast(
    ext = terra::ext(v),
    crs = terra::crs(v),
    ncol = ncol,
    nrow = nrow
  )
}

plot_country_raster <- function(r, borders_sf, title_text, limits, breaks, output_file) {
  p <- ggplot() +
    tidyterra::geom_spatraster(data = r) +
    geom_sf(data = borders_sf, fill = NA, color = "grey20", linewidth = 0.1) +
    tidyterra::scale_fill_hypso_c(
      palette = "wiki-2.0_hypso",
      direction = -1,
      limits = limits,
      breaks = breaks,
      labels = breaks
    ) +
    theme_classic() +
    theme(
      legend.title = element_blank(),
      legend.position = c(0.17, 0.16),
      plot.margin = unit(c(0, 0, 0, 0), "cm"),
      legend.key.size = unit(0.6, "cm"),
      plot.title = element_text(hjust = 0.5)
    ) +
    labs(title = title_text)

  ggsave(filename = output_file, plot = p, device = "png")
}

# =========================================================
# NDVI processing
# =========================================================

# ---- 1. Yearly averaged NDVI ----
for (y in 1992:2019) {
  rasters <- vector("list", length = 24)
  i <- 0

  for (m in months_chr) {
    for (h in c("01", "02")) {
      i <- i + 1
      rasters[[i]] <- read_ndvi_halfmonth(year = y, month = m, half = h)
      message("NDVI yearly: year=", y, ", layer=", i)
    }
  }

  r_stack <- terra::rast(rasters)
  mean_ndvi_year <- mean(r_stack, na.rm = TRUE)

  out_file <- file.path(ndvi_year_dir, paste0(y, "_NDVI.tif"))
  terra::writeRaster(mean_ndvi_year, out_file, overwrite = TRUE)

  message("Written: ", basename(out_file))
}

# ---- 2. Monthly averaged NDVI ----
for (y in 1991:2020) {
  message("Processing NDVI year: ", y)

  for (m in months_chr) {
    rasters <- lapply(
      c("01", "02"),
      function(h) read_ndvi_halfmonth(year = y, month = m, half = h)
    )

    r_stack <- terra::rast(rasters)
    mean_ndvi_month <- mean(r_stack, na.rm = TRUE)

    out_file <- file.path(ndvi_month_dir, paste0(y, "_", m, "_NDVI.tif"))
    terra::writeRaster(mean_ndvi_month, out_file, overwrite = TRUE)

    message("Written: ", basename(out_file))
  }
}

# =========================================================
# Rainfall processing
# =========================================================

# Split monthly NetCDF layers into GeoTIFF
write_monthly_layers_from_netcdf(
  nc_path = rain_nc,
  out_dir = rain_dir,
  suffix = "pre"
)

# Sum monthly rainfall to yearly totals
sum_yearly_rasters(
  years = 1991:2020,
  in_dir = rain_dir,
  in_pattern_fun = function(y, m) paste0("cru_ts4_07_", y, "_", m, "_pre.tif"),
  out_pattern_fun = function(y) paste0("cru_ts4_07_", y, "_pre.tif")
)

# =========================================================
# Temperature processing
# =========================================================

# Split monthly NetCDF layers into GeoTIFF
write_monthly_layers_from_netcdf(
  nc_path = temp_nc,
  out_dir = temp_dir,
  suffix = "tmp"
)

# NOTE:
# This script preserves the original behaviour and SUMS monthly temperature
# layers to yearly values. Scientifically, yearly MEAN temperature is usually
# more appropriate than yearly SUM temperature. If yearly mean is intended,
# replace sum(...) by mean(...).

sum_yearly_rasters(
  years = 1991:2020,
  in_dir = temp_dir,
  in_pattern_fun = function(y, m) paste0("cru_ts4_07_", y, "_", m, "_tmp.tif"),
  out_pattern_fun = function(y) paste0("cru_ts4_07_", y, "_tmp.tif")
)

# =========================================================
# scPDSI processing
# =========================================================

# Read drought NetCDF
scpdsi_nc <- file.path(drought_dir, "scPDSI_cru_ts4.07.1901.2022.dat.nc")
scpdsi_rast <- terra::rast(scpdsi_nc)

# Export monthly scPDSI layers for the target period
# Original script used layers 1081:1464; that corresponds to a subset of the full series.
for (k in 1081:1464) {
  r <- scpdsi_rast[[k]]
  r_time <- terra::time(r)

  out_file <- file.path(
    drought_dir,
    paste0("scPDSI_cru_ts4_", format(r_time, "%Y-%m"), ".tif")
  )

  terra::writeRaster(r, out_file, overwrite = TRUE)
  message("Written: ", basename(out_file))
}

# Sum monthly scPDSI layers by year
# NOTE:
# Summing scPDSI over a year is usually not the most interpretable summary.
# Often mean, median, or seasonal summaries are preferable. This keeps the
# original logic for reproducibility.
sum_yearly_rasters(
  years = 1991:2020,
  in_dir = drought_dir,
  in_pattern_fun = function(y, m) paste0("scPDSI_cru_ts4_", y, "-", m, ".tif"),
  out_pattern_fun = function(y) paste0("scPDSI_cru_ts4_", y, ".tif")
)

# =========================================================
# Agricultural intensification
# =========================================================

# ---- Country geometry ----
ae_flyway <- sf::st_read(dsn = country_shp, quiet = TRUE) |>
  sf::st_transform(crs = "ESRI:54009") |>
  dplyr::rename(country = NAME)

# Harmonise country names
ae_flyway$country <- dplyr::recode(
  ae_flyway$country,
  "\xc5land" = "Finland",
  "Isle of Man" = "United Kingdom of Great Britain and Northern Ireland",
  "Guernsey" = "United Kingdom of Great Britain and Northern Ireland",
  "Jersey" = "United Kingdom of Great Britain and Northern Ireland",
  "Moldova" = "Republic of Moldova",
  "Montenegro" = "Serbia and Montenegro",
  "Serbia" = "Serbia and Montenegro",
  "C\xf4te d'Ivoire" = "Cote d'Ivoire",
  "Bosnia and Herz." = "Bosnia and Herzegovina",
  "Central African Rep." = "Central African Republic",
  "Dem. Rep. Congo" = "Democratic Republic of the Congo",
  "Eq. Guinea" = "Equatorial Guinea",
  "N. Cyprus" = "North Cyprus",
  "S\xe3o Tom\xe9 and Principe" = "Sao Tome and Principe",
  "Somaliland" = "Somalia",
  "Swaziland" = "Eswatini",
  "Syria" = "Syrian Arab Republic",
  "Tanzania" = "United Republic of Tanzania",
  "United Kingdom" = "United Kingdom of Great Britain and Northern Ireland",
  "S. Sudan" = "Sudan"
)

# Dissolve polygons to one MULTIPOLYGON per country
geom_country <- ae_flyway |>
  group_by(country) |>
  summarise(geometry = sf::st_union(geometry), .groups = "drop")

# =========================================================
# Pesticides
# =========================================================

pest_file <- file.path(pest_dir, "Inputs_Pesticides_Use_E_All_Data_(Normalized).csv")

pest <- read.csv(pest_file) |>
  filter(
    Element == "Use per area of cropland",
    Item == "Pesticides (total)"
  ) |>
  select(Area, Year, Value)

# Harmonise country names
pest$Area <- dplyr::recode(
  pest$Area,
  "Montenegro" = "Serbia and Montenegro",
  "Serbia" = "Serbia and Montenegro",
  "Sudan (former)" = "Sudan",
  "Netherlands (Kingdom of the)" = "Netherlands",
  "Russian Federation" = "Russia",
  "T\xfcrkiye" = "Turkey"
)

pest_area <- pest |>
  rename(country = Area, year = Year) |>
  group_by(country, year) |>
  summarise(pest_area = mean(Value, na.rm = TRUE), .groups = "drop")

for (y in 1990:2020) {
  message("Processing pesticides year: ", y)

  pest_y <- pest_area |>
    filter(year == y)

  pest_geom <- left_join(geom_country, pest_y, by = "country")

  v <- terra::vect(pest_geom)
  template <- make_country_template(v)
  pest_r <- terra::rasterize(v, template, field = "pest_area")

  # Use NA instead of zero only if zero means missing in this dataset
  pest_r <- terra::ifel(pest_r == 0, NA, pest_r)

  out_raster <- file.path(pest_dir, paste0("pesticides_perarea_", y, ".tif"))
  terra::writeRaster(pest_r, out_raster, overwrite = TRUE)

  out_plot <- file.path(pest_dir, "plots", paste0("pesticides_", y, ".png"))
  plot_country_raster(
    r = pest_r,
    borders_sf = ae_flyway,
    title_text = paste0("Pesticides kg/ha SAU\n", y),
    limits = c(0, 20),
    breaks = c(0, 10, 20),
    output_file = out_plot
  )
}

# =========================================================
# Fertilizers
# =========================================================

fert_file <- file.path(fert_dir, "Inputs_FertilizersNutrient_E_All_Data_(Normalized).csv")

fert <- read.csv(fert_file)

fert$Area <- dplyr::recode(
  fert$Area,
  "Montenegro" = "Serbia and Montenegro",
  "Serbia" = "Serbia and Montenegro",
  "Sudan (former)" = "Sudan",
  "Netherlands (Kingdom of the)" = "Netherlands",
  "Russian Federation" = "Russia",
  "T\xfcrkiye" = "Turkey"
)

fert_area <- fert |>
  filter(Element == "Use per area of cropland") |>
  group_by(Area, Year) |>
  summarise(total_fert = sum(Value, na.rm = TRUE), .groups = "drop") |>
  rename(country = Area, year = Year)

for (y in 1990:2020) {
  message("Processing fertilizers year: ", y)

  fert_y <- fert_area |>
    filter(year == y)

  fert_geom <- left_join(geom_country, fert_y, by = "country")

  v <- terra::vect(fert_geom)
  template <- make_country_template(v)
  fert_r <- terra::rasterize(v, template, field = "total_fert")

  # Use NA instead of zero only if zero means missing in this dataset
  fert_r <- terra::ifel(fert_r == 0, NA, fert_r)

  out_raster <- file.path(fert_dir, paste0("fertilizer_perarea_", y, ".tif"))
  terra::writeRaster(fert_r, out_raster, overwrite = TRUE)

  out_plot <- file.path(fert_dir, "plots", paste0("fertilizer_", y, ".png"))
  plot_country_raster(
    r = fert_r,
    borders_sf = ae_flyway,
    title_text = paste0("Fertilizers kg/ha SAU\n", y),
    limits = c(0, 500),
    breaks = c(0, 100, 300, 500),
    output_file = out_plot
  )
}

# world <- rnaturalearth::ne_download(scale = 110, type = "countries") 

# x <- world@data |>
#   select(NAME, CONTINENT) |>
#   rename(country = NAME, continent = CONTINENT)

# # Match and correct country names
# x$country <-  dplyr::recode(x$country,
#                                "\xc5land" = "Finland",
#                                "Isle of Man" = "United Kingdom of Great Britain and Northern Ireland",
#                                "Guernsey" = "United Kingdom of Great Britain and Northern Ireland",
#                                "Jersey" = "United Kingdom of Great Britain and Northern Ireland",
#                                "Moldova" = "Republic of Moldova",
#                                "Montenegro" = "Serbia and Montenegro",
#                                "Serbia" = "Serbia and Montenegro",
#                                "C\xf4te d'Ivoire" = "Cote d'Ivoire",
#                                "Bosnia and Herz." = "Bosnia and Herzegovina",
#                                "Central African Rep." = "Central African Republic",
#                                "Dem. Rep. Congo" = "Democratic Republic of the Congo",
#                                "Eq. Guinea" = "Equatorial Guinea",
#                                "N. Cyprus" = "North Cyprus",
#                                "S\xe3o Tom\xe9 and Principe" = "Sao Tome and Principe",
#                                "Somaliland" = "Somalia",
#                                "Swaziland" = "Eswatini",
#                                "Syria" = "Syrian Arab Republic",
#                                "Tanzania" = "United Republic of Tanzania",
#                                "United Kingdom" = "United Kingdom of Great Britain and Northern Ireland",
#                                "S. Sudan" = "Sudan")

# x <- x |> distinct(country, continent)


# c <- left_join(b,x)

# {
#   c$continent[c$country == "Andorra"] <- "Europe"
#   c$continent[c$country == "Bahrain"] <- "Asia"
#   c$continent[c$country == "Eswatini"] <- "Africa"
#   c$continent[c$country == "Liechtenstein"] <- "Europe"
#   c$continent[c$country == "Malta"] <- "Europe"
#   c$continent[c$country == "Monaco"] <- "Europe"
#   c$continent[c$country == "Sao Tome and Principe"] <- "Africa"
#   c$continent[c$country == "San Marino"] <- "Europe"
#   c$continent[c$country == "Vatican"] <- "Europe"
  
  
# }

# hist(log(c$total_fert))
# model <- lm(total_fert~pest_area*continent,c)
# summary(model)
# n_miss <- 0

# for (l in 1:nrow(c)){
  

#   if( !is.na(c$pest_area[l]) & is.na(c$total_fert[l])) {
    
#     new <- data.frame(pest_area=c$pest_area[l],
#                       continent=c$continent[l])

#     c$total_fert[l] <- predict(model, newdata = new)[[1]]

    
#     n_miss <- n_miss + 1
    
#   }
  
  
# }

