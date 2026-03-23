sahara_arabian <- sf::st_read(dsn="./data/GIS_layers/sahara_arabian_desert_simple.shp") |>
  sf::st_transform(crs = "ESRI:54009")
  
AE_flyway <- sf::st_read(dsn="./data/GIS_layers/st_area_50m.shp") |>
  dplyr::rename(country = NAME)
  
crs_proj <- "+proj=ortho +lat_0=18 +lon_0=10"

AE_flyway_p <- AE_flyway |>
  sf::st_transform(crs = crs_proj)

