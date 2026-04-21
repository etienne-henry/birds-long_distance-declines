#' Extract winter habitat fractions per population unit
#'
#' Transforms population polygons to the raster coordinate reference system,
#' extracts the fractional cover of each raster class within each spatial unit,
#' and returns a long-format data frame with habitat fractions by population
#' and year.
#'
#' @param one_pop An `sf` object containing the polygons for one population.
#'   Must include a `seqnum` column identifying each spatial unit.
#' @param raster A categorical raster object used for habitat extraction.
#'   Compatible with `exactextractr::exact_extract()`.
#' @param pop A character or numeric population identifier to attach to the
#'   output.
#' @param year A numeric or integer year value to attach to the output.
#'
#' @return A tibble with the following columns:
#' \describe{
#'   \item{population}{Population identifier supplied in `pop`.}
#'   \item{year}{Year supplied in `year`.}
#'   \item{spatial_u}{Spatial unit identifier from `one_pop$seqnum`.}
#'   \item{ESACCI_code}{Raster class code extracted from the raster layer.}
#'   \item{value}{Fraction of each raster class within the spatial unit,
#'   rounded to 8 decimals.}
#' }
#'
#' @details
#' The function uses `exactextractr::exact_extract(..., fun = "frac")` to
#' compute the fraction of raster cells belonging to each category within
#' each polygon.
#'
#' The names returned by `exact_extract()` are assumed to follow the pattern
#' `"frac_<class>"`, which are split into a prefix and an `ESACCI_code`.
#'
#' @examples
#' \dontrun{
#' out <- extract_hab_winter_per_pop(
#'   one_pop = my_sf,
#'   raster = habitats_raster,
#'   pop = "NB",
#'   year = 2020
#' )
#' }
#'
#' @export

extract_hab_winter_per_pop <- function(one_pop, raster, pop, year) {

  # Transform polygons to the raster CRS and attach the population identifier
  d_sf <- one_pop |>
    sf::st_transform(crs = terra::crs(raster)) |>
    dplyr::mutate(population = pop)

  # Extract fraction of each raster class covered by each polygon
  frac_su <- exactextractr::exact_extract(
    x = raster,
    y = d_sf,
    fun = "frac",
    progress = FALSE)

  # Attach spatial unit identifier
  frac_su$spatial_u <- d_sf$seqnum

  # Reshape to long format and isolate habitat code
  su_ESA_hab <- frac_su |>
    tidyr::pivot_longer(cols = -spatial_u) |>
    tidyr::separate(
      col = name,
      into = c("frac", "ESACCI_code"),
      sep = "_",
      extra = "merge") |>
    dplyr::select(-frac)

  # Round extracted fractions
  su_ESA_hab$value <- round(su_ESA_hab$value, digits = 8)

  # Add population and year metadata
  pop_year_su_ESA_hab <- su_ESA_hab |>
    dplyr::mutate(population = pop, year = year) |>
    dplyr::select(population, year, spatial_u, ESACCI_code, value)

  return(pop_year_su_ESA_hab)
}

