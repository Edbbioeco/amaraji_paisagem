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

## Baixar ----

options(timeout = 1200)

uso_solo <- purrr::map(
  1985:2025,
  \(periodo){

    url <- ee$ImageCollection("projects/mapbiomas-public/assets/brazil/lulc/v1")$
      filter(ee$Filter$eq("collection_id", 11))$
      filter(ee$Filter$eq("year", periodo))$
      first()$
      select("classification")$
      getDownloadURL(
        list(
          region = geometria,
          scale = 30,
          crs = "EPSG:4326",
          format = "GEO_TIFF"
        )
      )

    arquivo <- tempfile(fileext = ".tif")

    download.file(url, arquivo, mode = "wb", quiet = TRUE)

    terra::rast(arquivo) |>
      terra::mask(amaraji) |>
      terra::toMemory()

  },
  .progress = TRUE) |>
  setNames(1985:2025 |> as.character())

uso_solo

## Tratar os dados para formato categórico ----

uso_solo_trat <- purrr::map(
  uso_solo,
  \(raster){

    raster |>
      tidyterra::rename("uso_cobertura" = 1) |>
      tidyterra::mutate(uso_cobertura = uso_cobertura |> as.character())

    },
  .progress = TRUE)

uso_solo_trat

## Importar funções ----

### Cores das classes ----

source("https://raw.githubusercontent.com/Edbbioeco/mapbiomas_classes/main/cor_classes_funcao.R")

### Nomes das classes ----

source("https://raw.githubusercontent.com/Edbbioeco/mapbiomas_classes/main/nome_classe_funcao.R")

## Extrair informações das classes ----

### Cores ----

cores <- purrr::map(
  uso_solo_trat,
  \(raster){

    vetorizar_cores(classes = raster |>
                      terra::freq() |>
                      tidyterra::pull(value))

    },
  .progress = TRUE)

cores

### Nomes ----

nomes <- purrr::map(
  uso_solo_trat,
  \(raster){

    vetorizar_classes(classes = raster |>
                        terra::freq() |>
                        tidyterra::pull(value))

  },
  .progress = TRUE)

nomes

## Visualizar ----

purrr::pmap(
  list(uso_solo_trat,
       uso_solo_trat |> names(),
       cores,
       nomes),
  \(raster, ano, cor, nome){

    ggplot() +
      tidyterra::geom_spatraster(data = raster) +
      scale_fill_manual(values = cor,
                        labels = nome,
                        na.translate = FALSE) +
      labs(title = ano)

    },
  .progress = TRUE)

# Rede de Sankey ----

## Criar dataframe das classes ----

df_classes <- purrr::map_dfr(
  nomes,
  \(nome){

    nome |> tibble::enframe(name = "codigo", value = "classe")

    },
  .progress = TRUE) |>
  dplyr::distinct(codigo, classe)

df_classes

## Criar sequencias de comparações ----

comp <- purrr::map2(
  1985:2025 |> head(-1),
  1985:2025 |> tail(-1),
  \(numero1, numero2){

    c(numero1, numero2) |> as.character()

    },
  .progress = TRUE)

comp

## Criar dataframe dos fluxos ----

df_fluxos <- purrr::map(
  comp,
  \(comparacoes){

    uso_solo_trat[comparacoes] |>
      terra::rast() |>
      (\(raster){

        terra::concats(raster[[1]],
                       raster[[2]])

      })() |>
      terra::expanse(byValue = TRUE) |>
      dplyr::select(-layer) |>
      dplyr::rename("transicao" = 1) |>
      tidyr::separate_wider_delim(cols = transicao,
                                  delim = "_",
                                  names = c("origem", "destino")) |>
      dplyr::left_join(df_classes |>
                         dplyr::rename("origem" = codigo,
                                       "classe_origem" = classe),
                       by = "origem") |>
      dplyr::left_join(df_classes |>
                         dplyr::rename("destino" = codigo,
                                       "classe_destino" = classe),
                       by = "destino")

  },
  .progress = TRUE) |>
  purrr::set_names(purrr::map(
    comp,
    \(num){

      paste0(num[[1]], " - ", num[[2]])

    }))

df_fluxos

## Vetores ----

### Cores ----

cores_vetor <- vetorizar_cores(classes = uso_solo_trat |>
                                 terra::rast() |>
                                 terra::freq()|>
                                 tidyterra::pull(value) |>
                                 unique())

cores_vetor

### Nomes ----

nomes_vetor <- vetorizar_classes(classes = uso_solo_trat |>
                                   terra::rast() |>
                                   terra::freq()|>
                                   tidyterra::pull(value) |>
                                   unique())

nomes_vetor

## Gráficos de Sankey ----

purrr::map(
  df_fluxos,
  \(fluxo){

    fluxo |>
      ggplot(aes(x = layer,
                 stratum = classe,
                 alluvium = id,
                 y = area,
                 fill = classe)) +
      ggalluvial::geom_flow(alpha = 0.6) +
      ggalluvial::geom_stratum() +
      geom_text(stat = "stratum",
                aes(label = classe),
                size = 2.5) +
      scale_fill_manual(values = cores_vetor,
                        labels = nomes_vetor,
                        breaks = nomes_vetor) +
      labs(x = NULL,
           y = expression("Área (km"^2*")"),
           fill = "Classe") +
      theme_minimal()

    },
  .progress = TRUE)
