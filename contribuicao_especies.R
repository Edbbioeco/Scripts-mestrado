# Pacotes ----

library(readxl)

library(tidyverse)

library(adespatial)

# Dados ----

## Importar ----

especies <- readxl::read_xlsx("C:/Users/LENOVO/OneDrive/Documentos/projeto mestrado/dados/matriz_composicao.xlsx")

## Visualizar ----

especies

especies |> dplyr::glimpse()

# Contribuição das espécies ----

## Tratar os dados ----

especies_trat <- especies |>
  dplyr::select(!dplyr::contains("natalensis")) |>
  tibble::column_to_rownames(var = especies[1] |> names())

especies_trat

## Calcular contribuição ----

contribuicao <- adespatial::beta.div(especies_trat,
                                     method = "hellinger",
                                     save.D = TRUE)$SCBD

contribuicao

## Gráfico ----

### Criar o dataframe dos valores ----

contribuicao_df <- contribuicao |>
  tibble::enframe(name = "Species",
                  value = "Species contribution to beta diversity") |>
  dplyr::arrange(Species) |>
  dplyr::mutate(rotulo = list.files(path = "C:/Users/LENOVO/OneDrive/Documentos/projeto mestrado/dados/imagens_especies/",
                                    pattern = ".jpeg|.JPG",
                                    full.names = TRUE),
                dplyr::across(
                  .cols = dplyr::where(is.character),
                  .fns = ~.x |>
                    forcats::fct_reorder(`Species contribution to beta diversity`)))

contribuicao_df
