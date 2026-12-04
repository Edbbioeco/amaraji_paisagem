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
