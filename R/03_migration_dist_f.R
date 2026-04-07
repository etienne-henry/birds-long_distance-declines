#' Correct id_burst values in nest dataset
#'
#' This function standardizes and corrects specific malformed or inconsistent `id_burst` values in a nest location dataset. 
#' These corrections remove erroneous suffixes or fix inconsistencies in identifier formatting.
#'
#' @param nests_location A data frame or sf object containing nest data.
#'   Must include a column named `id_burst`.
#'
#' @details
#' The function applies a set of manual replacements to known problematic `id_burst` values. These corrections are based on prior data cleaning decisions.
#'
#' @return A data frame (or sf object) with corrected `id_burst` values.
#'
#' @examples
#' \dontrun{
#' corrected_data <- correct_nests(nests_location)
#' }
#'
#' @export

correct_nests <- function(nests_location) {
  nests_location$id_burst[nests_location$id_burst=="data_001_Cir_gal_ESP.a44787g_2009"] <- "data_001_Cir_gal_ESP.a44787_2009"
  nests_location$id_burst[nests_location$id_burst=="data_001_Cir_gal_ESP.a80421g_2009"] <- "data_001_Cir_gal_ESP.a80421_2009"
  nests_location$id_burst[nests_location$id_burst=="data_001_Cir_gal_ESP.a80422g_2008"] <- "data_001_Cir_gal_ESP.a80422_2008"
  nests_location$id_burst[nests_location$id_burst=="data_001_Cir_gal_ESP.a80423g_2008"] <- "data_001_Cir_gal_ESP.a80423_2008"
  nests_location$id_burst[nests_location$id_burst=="data_001_Cir_gal_ESP.a80423g_2011"] <- "data_001_Cir_gal_ESP.a80423_2011"
  nests_location$id_burst[nests_location$id_burst=="data_001_Cir_gal_ESP.a80424g_2009"] <- "data_001_Cir_gal_ESP.a80424_2009"
  nests_location$id_burst[nests_location$id_burst=="data_002_Cir_gal_ITA.a56810g_2010"] <- "data_002_Cir_gal_ITA.a56810_2010"
  nests_location$id_burst[nests_location$id_burst=="data_002_Cir_gal_ITA.a56810Ag_2011"] <- "data_002_Cir_gal_ITA.a56810A_2011"
  nests_location$id_burst[nests_location$id_burst=="data_002_Cir_gal_ITA.a56813g_2010"] <- "data_002_Cir_gal_ITA.a56813_2010"
  nests_location$id_burst[nests_location$id_burst=="data_002_Cir_gal_ITA.a57007Ag_2013"] <- "data_002_Cir_gal_ITA.a57007A_2013"
  nests_location$id_burst[nests_location$id_burst=="data_002_Cir_gal_ITA.a57007Ag_2014"] <- "data_002_Cir_gal_ITA.a57007A_2014"
  nests_location$id_burst[nests_location$id_burst=="data_002_Cir_gal_ITA.a57007Ag_2015"] <- "data_002_Cir_gal_ITA.a57007A_2015"
  nests_location$id_burst[nests_location$id_burst=="data_002_Cir_gal_ITA.a57007Ag_2016"] <- "data_002_Cir_gal_ITA.a57007A_2016"
  nests_location$id_burst[nests_location$id_burst=="data_002_Cir_gal_ITA.a57007Ag_2017"] <- "data_002_Cir_gal_ITA.a57007A_2017"
  nests_location$id_burst[nests_location$id_burst=="data_002_Cir_gal_ITA.a57007Ag_2018"] <- "data_002_Cir_gal_ITA.a57007A_2018"
  nests_location$id_burst[nests_location$id_burst=="data_002_Cir_gal_ITA.a79938Ag_2013"] <- "data_002_Cir_gal_ITA.a79938A_2013"
  return(nests_location)
}

# Define a function to create a migration line from the centroids
make_line <- function(one_track, proj) {
  df <- one_track |>
    sf::st_transform(crs = proj) %>%
    dplyr::mutate(x = sf::st_coordinates(.)[, 1],
                  y = sf::st_coordinates(.)[, 2]) |>
    sf::st_drop_geometry() |>
    dplyr::arrange(id)  # Arrange by id for correct line order
  
  # Convert to sf object and create LINESTRING geometry
  df_lines <- df |>
    sf::st_as_sf(coords = c("x", "y"), agr = "constant") |>
    summarise(do_union = FALSE) |>
    sf::st_cast("LINESTRING")
  
  st_crs(df_lines) <- proj  # Set the projection for the line
  return(df_lines)
}


