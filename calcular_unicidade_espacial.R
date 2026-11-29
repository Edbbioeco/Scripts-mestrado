# Pacotes ----

library(readxl)

library(tidyverse)

library(sf)

library(betapart)

library(vegan)

library(janitor)

library(performance)

library(broom)

library(flextable)

library(ggview)

library(reshape2)

library(glmmTMB)

library(DHARMa)

# Dados ----

## Abundância de espécies ----

### Importar ----

especies <- readxl::read_xlsx("C:/Users/LENOVO/OneDrive/Documentos/projeto mestrado/dados/matriz_composicao.xlsx")

### Visualizar ----

especies

especies |> dplyr::glimpse()

## Variáveis ambientais ----

### Importar ----

ambientais <-readxl::read_xlsx("C:/Users/LENOVO/OneDrive/Documentos/projeto mestrado/dados/matriz_ambientais.xlsx")

### Visualizar ----

ambientais

ambientais |> dplyr::glimpse()

## Parcelas de amostragem ----

### Importar ----

parcelas <- sf::st_read("C:/Users/LENOVO/OneDrive/Documentos/projeto mestrado/dados/saltinho_ppbio_parcelas.shp")

### Visualizar ----

parcelas

ggplot() +
  geom_sf(data = parcelas, color = "black", linewidth = 1)

### Extrair centróides ----

parcelas_cent <- parcelas |>
  sf::st_centroid()

parcelas_cent

ggplot() +
  geom_sf(data = parcelas_cent, color = "black", size = 5)

# Unicidade ----

## Importar função ----

source("https://raw.githubusercontent.com/Edbbioeco/Scripts-mestrado/main/ruggiero_indices.R")

## Bray-curtis ----

unicidade_bray <- especies |>
  tibble::column_to_rownames(var = "Unidade Amostral") |>
  betapart::beta.pair.abund() |>
  purrr::pluck("beta.bray") |>
  uniqueness()

unicidade_bray

## Hellinger ----

unicidade_hell <- especies |>
  tibble::column_to_rownames(var = "Unidade Amostral") |>
  vegan::decostand(method = "hellinger") |>
  betapart::beta.pair.abund() |>
  purrr::pluck("beta.bray") |>
  uniqueness()

unicidade_hell

## Ruggiero ----

unicidade_rug <- especies |>
  tibble::column_to_rownames(var = "Unidade Amostral") |>
  beta_rlb_ab() |>
  uniqueness()

unicidade_rug

# Matrizes de distância ----

## Matrizes de distância das unicidades ----

matrizes_unicidade <- ls(pattern = "^unicidade_") |>
  mget(envir = globalenv()) |>
  purrr::map(
    \(vetor){

      vetor |>
       tibble::enframe() |>
        tibble::column_to_rownames(var = "name") |>
        vegan::vegdist(method = "euclidean")

      },
    .progress = TRUE)

matrizes_unicidade

## Matrizes ambientais ----

matrizes_ambientais <- purrr::map(
  ambientais[c(2, 4, 5:8)] |> names(),
  \(var){

    ambientais[c("Unidade Amostral", var)] |>
      tibble::column_to_rownames(var = "Unidade Amostral") |>
      vegan::vegdist(method = "euclidean")

    },
  .progress = TRUE) |>
  purrr::set_names(ambientais[c(2, 4, 5:8)] |>
                     janitor::clean_names() |>
                     names())

matrizes_ambientais

## Matriz de distância geodésica ----

matriz_espacial <- parcelas |>
  dplyr::filter(Trlh.Pr != "1-1") |>
  sf::st_distance() |>
  as.dist()

matriz_espacial

# Teste de Mantel parcial ----

## Calcular ----

mantel_parcial <- purrr::map(
  matrizes_unicidade,
  \(unicidade){

    purrr::map(
      matrizes_ambientais,
      \(matriz){

        vegan::mantel.partial(unicidade,
                              matriz,
                              matriz_espacial)

        }
      )

    },
  .progress = TRUE) |>
  purrr::flatten() |>
  purrr::set_names(

    tidyr::expand_grid(unicidade = matrizes_unicidade |> names(),
                       var = matrizes_ambientais |> names()) |>
      dplyr::mutate(nome = purrr::map2(
        unicidade,
        var,
        \(unicidade, var){

          paste0(unicidade, "_", var)

          }
        )) |>
      dplyr::pull(nome)

    )

mantel_parcial

## Extrair estatísticas dos testes de mantel parcial ----

df_mantel_parcial <- purrr::imap_dfr(
  mantel_parcial,
  \(modelo, id){

    tibble::tibble(r = modelo$statistic,
                   p = modelo$signif,
                   modelo = id,
                   signficancia = dplyr::case_when(

                     p < 0.05 ~ "sim",
                     .default = "não"

                   ))

    },
  .progress = TRUE)

df_mantel_parcial
