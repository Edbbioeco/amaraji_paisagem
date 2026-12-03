# PAcotew ----

library(geobr)

library(tidyverse)

library(rgee)

library(terra)

library(crayon)

library(tidyterra)

library(ggview)

library(magick)

# Município de Amaraji ----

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
  sf::st_make_valid() |>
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

## Remover os NULL ----

uso_solo_trat <- uso_solo |>
  purrr::compact() |>
  purrr::map(purrr::in_parallel(

    ~.x |> terra::as.factor()

  ),
  .progress = TRUE)


uso_solo_trat

## Filtrar a área de mata ----

### Códigos para área de mata ----

codigos <- c(1:6, 10:12, 29, 32, 49:50) |> as.character()

codigos

## Filtrar para as áreas de mata ----

uso_trat_mata <- purrr::map(
  uso_solo_trat,
  \(raster){

    raster |>
      tidyterra::rename("uso_cobertura" = 1) |>
      tidyterra::mutate(uso_cobertura = dplyr::case_when(

        uso_cobertura %in% codigos ~ "Vegetação natural",
        .default = uso_cobertura

        )) |>
      tidyterra::filter(uso_cobertura == "Vegetação natural")

    },
  .progress = TRUE)

uso_trat_mata

## Visualizar mapas ----

purrr::imap(uso_trat_mata,
            purrr::in_parallel(

              ~ggplot()+
                tidyterra::geom_spatraster(data = .x) +
                scale_fill_manual(values = "forestgreen",
                                  na.translate = FALSE) +
                geom_sf(data = amaraji, color = "black", fill = "transparent") +
                labs(title = .y)

              ),
            .progress = TRUE)

## Criar e exportar os mapas ----

purrr::imap(uso_trat_mata,
            purrr::in_parallel(

              ~ggplot()+
                tidyterra::geom_spatraster(data = .x) +
                scale_fill_manual(values = "forestgreen",
                                  na.translate = FALSE) +
                geom_sf(data = amaraji, color = "black",
                        fill = "transparent") +
                guides(fill = guide_legend(title.position = "top",
                                           title.hjust = 0.5)) +
                labs(title = paste0("Área de mata para ", .y),
                     subtitle = "Fonte: MapBiomas",
                     fill = "Mata") +
                theme_bw() +
                theme(axis.text = element_text(size = 20, color = "black"),
                      legend.text = element_text(size = 20, color = "black"),
                      legend.title = element_text(size = 20, color = "black"),
                      legend.position = "bottom",
                      strip.text = element_text(size = 30, color = "black"),
                      strip.background = element_rect(color = "black",
                                                      linewidth = 1),
                      panel.background = element_rect(linewidth = 1,
                                                      color = "black"),
                      plot.title = element_text(size = 20, color = "black"),
                      plot.subtitle = element_text(size = 17.5, color = "black"))

            ),
            .progress = TRUE) |>
  purrr::imap(purrr::in_parallel(

    ~ggsave(.x,
            filename = paste0("./mapas_area_mata/mapa_",
                              .y,
                              ".png"),
            height = 10,
            width = 12)

  ),
  .progres = TRUE)

# Gif dos mapas ----

## Importar imagens ----

imagens_mata <- list.files(path = "./mapas_area_mata/",
                           pattern = "^mapa_.*.png$",
                           full.names = TRUE) |>
  magick::image_read()

imagens_mata

## Criar gif ----

gif_mata <- imagens_mata |> magick::image_animate(fps = 1)

gif_mata

## Exportar gif ----

gif_mata |>
  magick::image_scale("1280x1066!") |>
  magick::image_write("./gif_amaraji_area_mata.gif")

## Exportar como vídeo ----

gif_mata |>
  magick::image_scale("1280x1066!") |>
  magick::image_write_video(
    path = "./gif_amaraji_area_mata.mp4",
    framerate = 1)

# Área de mata ----

## Calcular área da mata ----

area_mata <- purrr::imap_dfr(
  uso_trat_mata,
  purrr::in_parallel(

    ~tibble::tibble(`Área de mata (km²)` = .x |>
                      terra::expanse(unit = "km") |>
                      as.numeric() %>%
                      .[2],
                    Ano = .y |> as.numeric())

    ),
  .progress = TRUE)

area_mata

## Visualizar ----

area_mata |>
  ggplot(aes(Ano, `Área de mata (km²)`)) +
  geom_line(linewidth = 1) +
  theme_bw() +
  theme(axis.text = element_text(size = 20, color = "black"),
        axis.title = element_text(size = 20, color = "black"),
        legend.text = element_text(size = 20, color = "black"),
        legend.title = element_text(size = 20, color = "black"),
        legend.position = "bottom",
        panel.background = element_rect(linewidth = 1,
                                        color = "black")) +
  ggview::canvas(height = 10, width = 12)

ggsave(filename = "./area_mata.png",
       height = 10, width = 12)

# Quantificar as manchas ----

## Identificar as manchas ----

manchas <- purrr::map(uso_trat_mata,
                      purrr::in_parallel(

                        ~.x |> terra::patches(directions = 8,
                                              zeroAsNA = TRUE)

                      ),
                      .progress = TRUE)

manchas

## Visualizar ----

purrr::imap(manchas,
            purrr::in_parallel(

              ~ggplot()+
                tidyterra::geom_spatraster(data = .x) +
                scale_fill_viridis_c(na.value = "transparent") +
                geom_sf(data = amaraji, color = "black", fill = "transparent") +
                labs(title = .y)

            ),
            .progress = TRUE)

## Quantidade de manchas ----

qtd_manchas <- purrr::imap_dfr(
  manchas,
  purrr::in_parallel(

    ~tibble::tibble(`Número de fragmentos` = .x |>
                      terra::minmax() |>
                      as.numeric() %>%
                      .[2],
                    Ano = .y |> as.numeric())

    ),
  .progress = TRUE)

qtd_manchas

## Visualizar a série temporal ----

qtd_manchas |>
  ggplot(aes(Ano, `Número de fragmentos`)) +
  geom_line(linewidth = 1) +
  theme_bw() +
  theme(axis.text = element_text(size = 20, color = "black"),
        axis.title = element_text(size = 20, color = "black"),
        legend.text = element_text(size = 20, color = "black"),
        legend.title = element_text(size = 20, color = "black"),
        legend.position = "bottom",
        panel.background = element_rect(linewidth = 1,
                                        color = "black")) +
  ggview::canvas(height = 10, width = 12)

ggsave(filename = "./quantidade_fragmentos_mata.png",
       height = 10, width = 12)

# Área das manchas ----

## Calcular área ----

area_manchas <- purrr::imap_dfr(
  manchas,
  purrr::in_parallel(

    ~tibble::tibble(media = .x |>
                      terra::expanse(unit="km",
                                     byValue=TRUE) |>
                      dplyr::pull(area) |>
                      mean(),
                    mediana = .x |>
                      terra::expanse(unit="km",
                                     byValue=TRUE) |>
                      dplyr::pull(area) |>
                      median(),
                    max = .x |>
                      terra::expanse(unit="km",
                                     byValue=TRUE) |>
                      dplyr::pull(area) |>
                      max(),
                    min = .x |>
                      terra::expanse(unit="km",
                                     byValue=TRUE) |>
                      dplyr::pull(area) |>
                      min(),
                    Ano = .y |> as.numeric())

    ),
  .progress = TRUE)

area_manchas

## Visualizar a série temporal ----

area_manchas |>
  ggplot(aes(Ano, media)) +
  geom_line(linewidth = 1) +
  labs(y = "Área do fragmento (km²)") +
  theme_classic() +
  theme(axis.text = element_text(size = 20, color = "black"),
        axis.title = element_text(size = 20, color = "black"),
        axis.line = element_line(color = "black", linewidth = 1),
        legend.text = element_text(size = 20, color = "black"),
        legend.title = element_text(size = 20, color = "black"))

ggsave(filename = "./area_media_fragmentos_mata.png",
       height = 10, width = 12)

area_manchas |>
  ggplot() +
  geom_line(aes(Ano, max, color = "Área máxima"),
            linewidth = 1) +
  geom_line(aes(Ano, mediana, color = "Área mediana"),
            linewidth = 1) +
  geom_line(aes(Ano, media, color = "Área média"),
            linewidth = 1) +
  geom_line(aes(Ano, min, color = "Área mínima"),
            linewidth = 1) +
  labs(y = "Área do fragmento (km²)",
       color = NULL) +
  scale_color_manual(values = c("forestgreen",
                                "black",
                                "blue",
                                "red")) +
  theme_classic() +
  theme(axis.text = element_text(size = 20, color = "black"),
        axis.title = element_text(size = 20, color = "black"),
        axis.line = element_line(color = "black", linewidth = 1),
        legend.text = element_text(size = 20, color = "black"),
        legend.title = element_text(size = 20, color = "black"),
        legend.position = "bottom")

ggsave(filename = "./area_media_sd_fragmentos_mata.png",
       height = 10, width = 12)

## Área das manchas ----

### Calcular as áreas de cada mancha por ano ----

area_por_macha <- purrr::imap_dfr(
  manchas,
  \(raster, ano){

    raster |>
      terra::expanse(unit = "km",
                     byValue = TRUE) |>
      dplyr::mutate(Ano = ano |> as.character())

    },
  .progress = TRUE)

area_por_macha

### Gráfico ----

area_por_macha |>
  ggplot(aes(Ano, area)) +
  ggbeeswarm::geom_quasirandom() +
  labs(y = "Área do fragmento (km²)") +
  theme_classic() +
  theme(axis.text = element_text(size = 20, color = "black"),
        axis.text.x = element_text(angle = 90, hjust = 0),
        axis.title = element_text(size = 20, color = "black"),
        axis.line = element_line(color = "black", linewidth = 1),
        legend.text = element_text(size = 20, color = "black"),
        legend.title = element_text(size = 20, color = "black"),
        legend.position = "bottom")

ggsave(filename = "./area_por_fragmentos_mata.png",
       height = 10, width = 12)
