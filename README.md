
<!-- README.md is generated from README.Rmd. Please edit that file -->

# X<sub>CO2</sub> E SIF NA AMAZÔNIA LEGAL: UMA ANÁLISE ESPAÇO-TEMPORAL COM APRENDIZADO DE MÁQUINA

## 👩‍🔬 Autores

- **Gabriela Pereira da Cruz**\
  Graduanda em Engenharia Agronômica - FCAV/Unesp\
  Email: <gabriela.p.cruz@unesp.br>

- **Prof. Dr. Alan Rodrigo Panosso**\
  Coorientador — Departamento de Ciências Exatas - FCAV/Unesp\
  Email: <alan.panosso@unesp.br>

## 📁 Etapas do Projeto

### ⬇️ Aquisição dos dados brutos

- **Aquisição e download dos dados brutos** [OCO-2 e
  OCO-3](https://disc.gsfc.nasa.gov):

### 🔗 Links para Download dos dados compilados:

| Dados Processados Para Download |
|:--:|
| [data-set-xco2-amazon.rds](https://drive.google.com/file/d/1DYmiwn7E2QOcy8yiued1pF6Aw9XKoA-z/view?usp=sharing) ⬇️ |
| [data-set-sif.rds](https://drive.google.com/file/d/1Tvy4T2O3YwY9sQwvHnDD3sZWkoqvwZbw/view?usp=sharing) ⬇️ |
| [data-set-sif-amazon.rds](https://drive.google.com/file/d/1Jfkd8566EY9ZCCb8SczEwEfBDB7Pjq3W/view?usp=sharing) ⬇️ |
| [data-set-xco2-anomal.rds](https://drive.google.com/file/d/1an-4L0E7reDeRmEJ69_l1pF6TSD0SVG3/view?usp=sharing) ⬇️ |

Formato dos arquivos:

> .rds (formato nativo do R para carregamento rápido)

> salve os arquivos na pasta `data` do projeto

### 1 🧹 [Preparação de dados](https://arpanosso.github.io/projeto-cruz-gp/data-raw/faxina.html)

``` r
library(tidyverse)
library(geobr)
library(sp)
library(sf)
library(vegan)
library(rnaturalearth)
library(ggspatial)
source("R/graficos.R")
library(scales) # Necessário para formatar as datas no eixo X
```

#### Carregando os polígonos do Brasil

Carregando os polígonos para o Brasil e para a Amazônia Legal

``` r
country_br <- geobr::read_country(showProgress = FALSE, year = 2020)
amazon <- geobr::read_amazon(showProgress = FALSE, year = 2020)
states <- read_state(showProgress = FALSE, year = 2020)
```

Vizualizando o polígono da amazônia legal

``` r
amazon |> 
  ggplot() +
  geom_sf(fill="green4") +
  theme_bw()
```

![](README_files/figure-gfm/unnamed-chunk-4-1.png)<!-- -->

``` r
# Carregando a base agregada 
base_agregada <- read_rds("data-raw/base-agregada.rds") 
table(base_agregada$year,base_agregada$month)
#>       
#>           1    2    3    4    5    6    7    8    9   10   11   12
#>   2020 1648 1648 1648 1648 1648 1648 1648 1648 1648 1648 1648 1648
#>   2021 1648 1648 1648 1648 1648 1648 1648 1648 1648 1648 1648 1648
#>   2022 1648 1648 1648 1648 1648 1648 1648 1648 1648 1648 1648 1648
#>   2023 1648 1648 1648 1648 1648 1648 1648 1648 1648 1648 1648 1648
#>   2024 1648 1648 1648 1648 1648 1648 1648 1648 1648 1648 1648 1648
```

### 2 Mapeando XCO2

``` r
amazon |>
   ggplot() +
     geom_sf(aes_string(), color="black",
              size=.05, show.legend = TRUE) +
  theme_minimal() +
  geom_tile(
    data = base_agregada |>
      filter(year == 2020,
             month ==1),
  aes(lon,lat,fill = xco2),
  # color = "red"
  )
```

![](README_files/figure-gfm/unnamed-chunk-6-1.png)<!-- -->

``` r
# 1. Agrupamento dos dados
dados_processados <- base_agregada |> 
  group_by(year, month) |> 
  summarise(
    xco2 = mean(xco2, na.rm = TRUE),
    sif  = mean(sif, na.rm = TRUE),
    xco2_anom = mean(anom_xco2,na.rm=TRUE),
    .groups = "drop"
  ) |> 
  mutate(date = make_date(year, month, 1))

# 2. Descobrir os limites reais para criar a escala perfeita
min_xco2 <- min(dados_processados$xco2, na.rm = TRUE)
max_xco2 <- max(dados_processados$xco2, na.rm = TRUE)
min_sif  <- min(dados_processados$sif, na.rm = TRUE)
max_sif  <- max(dados_processados$sif, na.rm = TRUE)
min_xco2_anom <- min(dados_processados$xco2_anom, na.rm = TRUE)
max_xco2_anom <- max(dados_processados$xco2_anom, na.rm = TRUE)


# Funções matemáticas para transformar e destransformar os dados do SIF
transformar_sif <- function(sif) {
  ((sif - min_sif) / (max_sif - min_sif)) * (max_xco2 - min_xco2) + min_xco2
}

destransformar_sif <- function(xco2_escala) {
  ((xco2_escala - min_xco2) / (max_xco2 - min_xco2)) * (max_sif - min_sif) + min_sif
}

# 3. Gerar o gráfico corrigido
dados_processados |> 
  ggplot(aes(x = date)) +
  # Linha do XCO2 (Eixo Esquerdo)
  geom_line(aes(y = xco2, color = "XCO2"), size = 1.2) +
  # Linha do SIF (Transformada matematicamente para ocupar a mesma amplitude do XCO2)
  geom_line(aes(y = transformar_sif(sif), color = "SIF"), size = 1.2) +
  # Configuração dos Eixos Verticais
  scale_y_continuous(
    name = expression(paste(XCO, " (ppm)")),
    # O eixo secundário faz o caminho inverso para exibir os valores reais do SIF
    sec.axis = sec_axis(trans = destransformar_sif, name = "SIF (Fluorescência)")
  ) +
  # Eixo X das datas ajustado
  scale_x_date(
    date_labels = "%b %Y", 
    date_breaks = "3 months"
  ) +
  # Definição explícita das cores para diferenciar as duas curvas
  scale_color_manual(
    values = c("XCO2" = "#2c3e50", "SIF" = "#27ae60"),
    name = "Variáveis"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.minor = element_blank(),
    legend.position = "top"
  ) +
  labs(
    x = "Período",
    title = expression(paste("Relação Temporal entre ", XCO[2], " e SIF")),
    subtitle = "Variáveis reescalonadas dinamicamente para comparação de tendências",
    caption = "Fonte: Dados da base_agregada"
  )
```

![](README_files/figure-gfm/unnamed-chunk-7-1.png)<!-- -->

<figure>
<img src="img/sif/sif_animacao.gif" alt="Animação mensal do SIF" />
<figcaption aria-hidden="true">Animação mensal do SIF</figcaption>
</figure>

<figure>
<img src="img/xco2/xco2_animacao.gif" alt="Animação mensal do XCO2" />
<figcaption aria-hidden="true">Animação mensal do XCO2</figcaption>
</figure>

<figure>
<img src="img/xco2_anom/anom_xco2_animacao.gif"
alt="Animação mensal do SIF" />
<figcaption aria-hidden="true">Animação mensal do SIF</figcaption>
</figure>

### 3 Análises Estatísticas

#### AGRUPAMENTO XCO2_anom_original

``` r
base_agregada <- base_agregada |> 
  group_by(lon, lat, year, month) |> 
  summarise(
    xco2 = mean(xco2, na.rm = TRUE),
    sif  = mean(sif, na.rm = TRUE),
    xco2_anom = mean(anom_xco2,na.rm=TRUE),
    .groups = "drop"
  ) |> 
  mutate(date = make_date(year, month, 1)) |> 
  group_by(date) |>   # ou ano-mês, se agregou por mês
  mutate(xco2_anom = xco2 - median(xco2, na.rm = TRUE)) |>
  ungroup()

base_agregada_wider <- base_agregada |> 
  select(lon, lat, date, xco2_anom) |> 
  # group_by(lon, lat, date) |> 
  # summarise(xco2 = mean(xco2, na.rm = TRUE),.groups = "drop") |> 
  pivot_wider(names_from = date,
              values_from = xco2_anom,
              names_prefix = "data")


# mc <- cor(base_agregada_wider |>
#             select(-lat, -lon))
# corrplot::corrplot(mc)
```

``` r
da_pad<-decostand(base_agregada_wider|>
            select(-lat, -lon), 
                  method = "standardize",
                  na.rm=TRUE)
da_pad_euc<-vegdist(da_pad,"euclidean") 
da_pad_euc_ward<-hclust(da_pad_euc, method="ward.D2")
# da_pad_euc_ward$labels <- name_muni
plot(da_pad_euc_ward, 
     ylab="Distância Euclidiana",
     xlab="Acessos", hang=-1,
     col="blue", las=1,
     cex=.6,lwd=1.5);box()
```

![](README_files/figure-gfm/unnamed-chunk-9-1.png)<!-- -->

``` r
grupo_2<-cutree(da_pad_euc_ward,2)
grupo_3<-cutree(da_pad_euc_ward,3)
# grupo_4<-cutree(da_pad_euc_ward,4)
```

``` r
amazon |>
  ggplot() +
  geom_sf( color="black",size=.05, show.legend = TRUE) +
  geom_tile(data = base_agregada_wider |>
              add_column(grupo_2, grupo_3),
            aes(lon, lat, fill = as_factor(grupo_3))) +
  labs(fill = 'Agrupamento',
       x = 'Longitude',
       y = 'Latitude') +
  scale_fill_viridis_d() +
  geom_sf(data = states |> filter(name_region == "Norte"), 
          fill = NA, 
          color = "black", 
          linewidth = 0.05) +
  tema_mapa()
```

![](README_files/figure-gfm/unnamed-chunk-10-1.png)<!-- -->

``` r
amazon |>
  ggplot() +
  geom_sf( color="black",size=.05, show.legend = TRUE) +
  geom_tile(data = base_agregada_wider |>
              add_column(grupo_2, grupo_3),
            aes(lon, lat, fill = as_factor(grupo_2))) +
  labs(fill = 'Agrupamento',
       x = 'Longitude',
       y = 'Latitude') +
  scale_fill_viridis_d() +
  geom_sf(data = states |> filter(name_region == "Norte"), 
          fill = NA, 
          color = "black", 
          linewidth = 0.05) +
  tema_mapa()
```

![](README_files/figure-gfm/unnamed-chunk-11-1.png)<!-- -->

#### AGRUPAMENTO XCO2

``` r
base_agregada <- base_agregada |> 
  group_by(lon, lat, year, month) |> 
  summarise(
    xco2 = mean(xco2, na.rm = TRUE),
    sif  = mean(sif, na.rm = TRUE),
    .groups = "drop"
  ) |> 
  mutate(date = make_date(year, month, 1)) |> 
  group_by(date) |>   # ou ano-mês, se agregou por mês
  mutate(xco2_anom = xco2 - median(xco2, na.rm = TRUE)) |>
  ungroup()

base_agregada_wider <- base_agregada |> 
  select(lon, lat, date, xco2) |> 
  # group_by(lon, lat, date) |> 
  # summarise(xco2 = mean(xco2, na.rm = TRUE),.groups = "drop") |> 
  pivot_wider(names_from = date,
              values_from = xco2,
              names_prefix = "data")


# mc <- cor(base_agregada_wider |> 
#             select(-lat, -lon))
# corrplot::corrplot(mc)
```

``` r
da_pad<-decostand(base_agregada_wider|>
            select(-lat, -lon), 
                  method = "standardize",
                  na.rm=TRUE)
da_pad_euc<-vegdist(da_pad,"euclidean") 
da_pad_euc_ward<-hclust(da_pad_euc, method="ward.D2")
# da_pad_euc_ward$labels <- name_muni
plot(da_pad_euc_ward, 
     ylab="Distância Euclidiana",
     xlab="Acessos", hang=-1,
     col="blue", las=1,
     cex=.6,lwd=1.5);box()
```

![](README_files/figure-gfm/unnamed-chunk-13-1.png)<!-- -->

``` r
grupo_2<-cutree(da_pad_euc_ward,2)
grupo_3<-cutree(da_pad_euc_ward,3)
```

``` r
amazon |>
  ggplot() +
  geom_sf( color="black",size=.05, show.legend = TRUE) +
  geom_tile(data = base_agregada_wider |>
              add_column(grupo_2, grupo_3),
            aes(lon, lat, fill = as_factor(grupo_3))) +
  labs(fill = 'Agrupamento',
       x = 'Longitude',
       y = 'Latitude') +
  scale_fill_viridis_d() +
  geom_sf(data = states |> filter(name_region == "Norte"), 
          fill = NA, 
          color = "black", 
          linewidth = 0.05) +
  tema_mapa()
```

![](README_files/figure-gfm/unnamed-chunk-14-1.png)<!-- -->

``` r
amazon |>
  ggplot() +
  geom_sf( color="black",size=.05, show.legend = TRUE) +
  geom_tile(data = base_agregada_wider |>
              add_column(grupo_2, grupo_3),
            aes(lon, lat, fill = as_factor(grupo_2))) +
  labs(fill = 'Agrupamento',
       x = 'Longitude',
       y = 'Latitude') +
  scale_fill_viridis_d() +
  geom_sf(data = states |> filter(name_region == "Norte"), 
          fill = NA, 
          color = "black", 
          linewidth = 0.05) +
  tema_mapa()
```

![](README_files/figure-gfm/unnamed-chunk-15-1.png)<!-- -->

### AGRUPAMENTO SIF

``` r
base_agregada_wider <- base_agregada |> 
  select(lon, lat, date, sif) |> 
  # group_by(lon, lat, date) |> 
  # summarise(xco2 = mean(xco2, na.rm = TRUE),.groups = "drop") |> 
  pivot_wider(names_from = date,
              values_from = sif,
              names_prefix = "data")


# mc <- cor(base_agregada_wider |> 
#             select(-lat, -lon))
# corrplot::corrplot(mc)
```

``` r
da_pad<-decostand(base_agregada_wider|>
            select(-lat, -lon), 
                  method = "standardize",
                  na.rm=TRUE)
da_pad_euc<-vegdist(da_pad,"euclidean") 
da_pad_euc_ward<-hclust(da_pad_euc, method="ward.D2")
# da_pad_euc_ward$labels <- name_muni
plot(da_pad_euc_ward, 
     ylab="Distância Euclidiana",
     xlab="Acessos", hang=-1,
     col="blue", las=1,
     cex=.6,lwd=1.5);box()
```

![](README_files/figure-gfm/unnamed-chunk-17-1.png)<!-- -->

``` r
grupo_2_sif<-cutree(da_pad_euc_ward,2)
grupo_3_sif<-cutree(da_pad_euc_ward,3)
```

``` r
amazon |>
  ggplot() +
  geom_sf( color="black",size=.05, show.legend = TRUE) +
  geom_tile(data = base_agregada_wider |>
              add_column(grupo_2_sif, grupo_3_sif),
            aes(lon, lat, fill = as_factor(grupo_3_sif))) +
  labs(fill = 'Agrupamento',
       x = 'Longitude',
       y = 'Latitude') +
  scale_fill_viridis_d() +
  geom_sf(data = states |> filter(name_region == "Norte"), 
          fill = NA, 
          color = "black", 
          linewidth = 0.05) +
  tema_mapa()
```

![](README_files/figure-gfm/unnamed-chunk-18-1.png)<!-- -->

``` r
amazon |>
  ggplot() +
  geom_sf( color="black",size=.05, show.legend = TRUE) +
  geom_tile(data = base_agregada_wider |>
              add_column(grupo_2_sif, grupo_3_sif),
            aes(lon, lat, fill = as_factor(grupo_2_sif))) +
  labs(fill = 'Agrupamento',
       x = 'Longitude',
       y = 'Latitude') +
  scale_fill_viridis_d() +
  geom_sf(data = states |> filter(name_region == "Norte"), 
          fill = NA, 
          color = "black", 
          linewidth = 0.05) +
  tema_mapa()
```

![](README_files/figure-gfm/unnamed-chunk-19-1.png)<!-- -->

## MODIS

Os dados do sensor MODIS serão extraídos do Application for Extracting
and Exploring Analysis Ready Samples (AppEEARS), desenvolvida pela NASA.
Os dados meteorológicos serão obtidos a partir da plataforma NASA POWER
(Prediction Of Worldwide Energy Resource), disponível em:
<https://power.larc.nasa.gov>. Essa base fornece variáveis climáticas
derivadas de satélite, como precipitação (PPT - mm), irradiância solar
de onda curta na superfície (IS - MJ m−2 dia−1), temperatura média do ar
(Ta - ºC) e umidade relativa a 2 m (UR - %).

## FIRMS

Para identificar e quantificar essas anomalias, que refletem a dinâmica
das interações entre o solo, as plantas e a atmosfera, serão utilizados
dados diários de focos de incêndio referentes ao período de 2015 a 2024.
Esses dados serão obtidos diretamente do Atmosphere Near real-time
Capability for EOS (LANCE) Fire Information for Resource Management
System (FIRMS) (<https://> firm.modaps.eosdis.nasa.gov/), com base no
produto derivado do sensor MODIS a bordo dos satélites TERRA/AQUA.

## DETER

De modo a complementar a aquisição das informações a respeito de foco de
incêndio, serão utilizados dados do Sistema de Detecção de Desmatamento
em Tempo Real (DETER) do Instituto Nacional de Pesquisas Espaciais
(INPE). O DETER é um sistema de apoio à fiscalização que mapeia
rapidamente as alterações da cobertura florestal na Amazônia Legal
Brasileira (ALB) e áreas de formações savânicas e florestais do Bioma
Cerrado, sendo capaz de monitorar com grande resolução e precisão os
incêndios e focos de calor.
