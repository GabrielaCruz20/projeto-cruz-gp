library(sf)
library(rnaturalearth)
library(geobr)
library(tidyverse)
source("R/graficos.R")
library(ggspatial)
sf_use_s2(FALSE)

# Camadas de contexto (feitas uma vez só)
paises <- ne_countries(scale = "medium", returnclass = "sf")
country_br <- geobr::read_country(showProgress = FALSE, year = 2020)
amazon <- geobr::read_amazon(showProgress = FALSE, year = 2020)
states <- read_state(showProgress = FALSE, year = 2020)
base_agregada <- read_rds("data-raw/base-agregada.rds")

estados_al <- read_state(year = 2020, showProgress = FALSE) |>
  st_transform(st_crs(amazon)) |>
  st_intersection(st_union(amazon))

meses <- c("Janeiro", "Fevereiro", "Março", "Abril", "Maio", "Junho",
           "Julho", "Agosto", "Setembro", "Outubro", "Novembro", "Dezembro")

bb <- st_bbox(amazon)

# # Função genérica
mapa_var <- function(ano, mes, var, rotulo, paleta = "YlGn", direcao = 1,
                     limites, divergente = FALSE, titulo_var = NULL) {
  dados <- base_agregada |> filter(year == ano, month == mes)
  if (nrow(dados) == 0 || all(is.na(dados[[var]]))) return(invisible(NULL))

  # Escala: sequencial (xco2, sif) ou divergente centrada em zero (anomalia)
  escala <- if (divergente) {
    L <- max(abs(limites))
    scale_fill_distiller(
      palette = paleta, direction = direcao,
      limits = c(-L, L), oob = scales::squish,
      breaks = scales::breaks_pretty(n = 5),
      labels = scales::label_number(accuracy = 0.1, style_positive = "plus"),
      na.value = "grey80", name = rotulo
    )
  } else {
    scale_fill_distiller(
      palette = paleta, direction = direcao,
      limits = limites, oob = scales::squish,
      na.value = "grey60", name = rotulo
    )
  }

  titulo <- if (is.null(titulo_var)) paste(meses[mes], "de", ano) else
    paste0(titulo_var, " — ", meses[mes], " de ", ano)

  ggplot() +
    geom_sf(data = paises, fill = "grey97", color = "grey75", linewidth = 0.2) +
    geom_tile(data = dados, aes(lon, lat, fill = .data[[var]])) +
    geom_sf(data = estados_al, fill = NA, color = "grey35", linewidth = 0.25) +
    geom_sf(data = amazon, fill = NA, color = "black", linewidth = 0.6) +
    escala +
    coord_sf(xlim = c(bb["xmin"] - 1, bb["xmax"] + 1),
             ylim = c(bb["ymin"] - 1, bb["ymax"] + 1),
             expand = FALSE) +
    annotation_north_arrow(location = "tr",
                           style = north_arrow_fancy_orienteering,
                           height = unit(1.2, "cm"), width = unit(1.2, "cm")) +
    annotation_scale(location = "bl", width_hint = 0.25) +
    labs(x = "Longitude", y = "Latitude", title = titulo) +
    theme_bw(base_size = 13) +
    theme(
      # fundo neutro na anomalia, para não confundir o azul do oceano com valor
      panel.background  = element_rect(fill = if (divergente) "grey92" else "aliceblue"),
      panel.grid        = element_line(color = "grey90", linewidth = 0.2),
      legend.key.height = unit(1.2, "cm"),
      plot.title        = element_text(face = "bold")
    )
}

gerar_mapas <- function(var, rotulo, paleta, direcao = 1,
                        tipo_lim = c("global", "ano"), pasta,
                        divergente = FALSE, titulo_var = NULL) {
  tipo_lim <- match.arg(tipo_lim)
  dir.create(pasta, recursive = TRUE, showWarnings = FALSE)

  lim_global <- quantile(base_agregada[[var]], c(0.01, 0.99), na.rm = TRUE)

  expand_grid(ano = 2020:2024, mes = 1:12) |>
    pwalk(\(ano, mes) {
      lim <- if (tipo_lim == "global") lim_global else
        quantile(base_agregada[[var]][base_agregada$year == ano],
                 c(0.01, 0.99), na.rm = TRUE)

      plt <- mapa_var(ano, mes, var, rotulo, paleta, direcao, lim,
                      divergente, titulo_var)
      if (!is.null(plt)) {
        ggsave(sprintf("%s/%s_%d_%02d.png", pasta, var, ano, mes),
               plt, width = 8, height = 6, dpi = 300,
               device = ragg::agg_png)
      }
      rm(plt); invisible(gc())
    })
}


# Anomalia de XCO2: roxo = negativa, branco = 0, laranja = positiva
gerar_mapas(var = "anom_xco2", rotulo = expression(Delta*XCO[2]~(ppm)),
            paleta = "PuOr", direcao = -1,divergente = TRUE,
            tipo_lim = "global", pasta = "img/xco2_anom")


# # XCO2 (ppm): azul = baixo, vermelho = alto; limites por ano
# gerar_mapas(var = "xco2", rotulo = expression(XCO[2]~(ppm)),
#             paleta = "RdYlBu", direcao = -1,
#             tipo_lim = "ano", pasta = "img/xco2")
#
# # SIF continua funcionando igual
# gerar_mapas(var = "sif",
#             rotulo = expression(SIF~(W~m^{-2}~sr^{-1}~mu*m^{-1})),
#             paleta = "YlGn", direcao = 1,
#             tipo_lim = "global", pasta = "img/sif")








library(gifski)

gerar_gif <- function(pasta, var, saida = NULL, fps = 2, largura = 1000) {
  arquivos <- list.files(pasta, pattern = paste0("^", var, "_\\d{4}_\\d{2}\\.png$"),
                         full.names = TRUE) |> sort()
  if (length(arquivos) == 0) stop("Nenhum PNG encontrado em ", pasta)

  if (is.null(saida)) saida <- file.path(pasta, paste0(var, "_animacao.gif"))

  gifski(arquivos, gif_file = saida,
         width  = largura,
         height = round(largura * 6 / 8),   # mantém a proporção 8x6
         delay  = 1 / fps)
  invisible(saida)
}

gerar_gif("img/xco2_anom", "anom_xco2", fps = 2)
gerar_gif("img/xco2", "xco2", fps = 2)
gerar_gif("img/sif",  "sif",  fps = 2)

