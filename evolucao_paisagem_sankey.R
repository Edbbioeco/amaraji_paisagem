# Pacotes ----

library(geobr)

library(tidyverse)

library(rgee)

library(sf)

library(terra)

library(tidyterra)

library(ggalluvial)

# Shapefile de Amaraji----

## Importar ----

amaraji <- geobr::read_municipality(
  year = 2022,
  code_muni = geobr::lookup_muni(name_muni = "Amaraji",
                                 year = 2022) %>%
    .$code_muni)

## Visualizar ----

amaraji

ggplot() +
  geom_sf(data = amaraji, color = "black")

# Raster de uso e cobertura do solo ----

## Iniciar Google Earth Enginne ----

rgee::ee_Initialize(project = Sys.getenv("gee_id"),
                    drive = TRUE)

## Extrair geometrias ----

geometria <- amaraji |>
  sf::st_as_sf() |>
  rgee::sf_as_ee()  |>
  (\(x) x$geometry()$bounds())()

geometria
