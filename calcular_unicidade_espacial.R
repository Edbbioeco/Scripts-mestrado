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

# Modelo linear beta espacial ----

## Extrair latitude e longitude ----

coord <- parcelas_cent |>
  dplyr::filter(Trlh.Pr != "1-1") |>
  sf::st_transform(crs = 31985) |>
  sf::st_coordinates() |>
  as.data.frame()

coord

## Unir os dados ----

dados_uni_amb <- ls(pattern = "^unicidade_",
   envir = globalenv()) |>
  mget(envir = globalenv()) |>
  dplyr::bind_cols() |>
  dplyr::bind_cols(ambientais[c(2, 4, 6:8)]) |>
  dplyr::bind_cols(coord)

dados_uni_amb

## Criar fator d posição das coordenadas ----

dados_uni_amb <- dados_uni_amb |>
  dplyr::mutate(posicao = glmmTMB::numFactor(X, Y),
                grupo = 1 |> factor())

dados_uni_amb

## Criar os modelos ----

modelos_glm <- purrr::pmap(
  tidyr::expand_grid(unicidade = dados_uni_amb[1:3] |>
                       janitor::clean_names() |>
                       names(),
                     var = dados_uni_amb[4:8] |>
                       janitor::clean_names() |>
                       names()),
  \(unicidade, var){

    formula <- paste0(unicidade, " ~ ", var, " + gau(posicao + 0 | grupo)") |>
      as.formula()

    glmmTMB::glmmTMB(formula,
                     family = glmmTMB::beta_family(link = "logit"),
                     data = dados_uni_amb |> janitor::clean_names())

  },
  .progress = TRUE) |>
  purrr::set_names(tidyr::expand_grid(unicidade = dados_uni_amb[1:3] |>
                                        janitor::clean_names() |>
                                        names(),
                                      var = dados_uni_amb[4:8] |>
                                        janitor::clean_names() |>
                                        names()) |>
                     dplyr::mutate(nome = purrr::map2(
                       unicidade,
                       var,
                       \(unicidade, var){

                         paste0(unicidade, " - ", var)

                         }
                       )
                     ) |>
                     dplyr::pull(nome))

modelos_glm

## Diagnóstico do modelo ----

### Gráfico ----

purrr::imap(
  modelos_glm,
  \(modelo, nome){

    paste0("Diagnósico do modelo ", nome) |>
      crayon::green() |>
      message()

    modelo |>
      DHARMa::simulateResiduals(plot = TRUE) |>
      DHARMa::testSpatialAutocorrelation(x = dados_uni_amb$X,
                                         y = dados_uni_amb$Y)

    },
  .progress = TRUE)

### Valores ----

purrr::imap_dfr(
  modelos_glm,
  \(modelo, nome){

    i_moran <- modelo |>
      DHARMa::simulateResiduals(plot = FALSE) |>
      DHARMa::testSpatialAutocorrelation(x = dados_uni_amb$X,
                                         y = dados_uni_amb$Y,
                                         plot = FALSE)

    tibble(`I observado` = i_moran |>
             purrr::pluck("statistic") |>
             purrr::pluck("observed"),
           `I esperado` = i_moran |>
             purrr::pluck("statistic") |>
             purrr::pluck("expected"),
           p = i_moran |> purrr::pluck("p.value"),
           modelo = nome)

  },
  .progress = TRUE)
