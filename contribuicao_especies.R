# Pacotes ----

library(readxl)

library(tidyverse)

library(adespatial)

library(ggtext)

library(ineq)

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
  dplyr::mutate(imagem = list.files(path = "C:/Users/LENOVO/OneDrive/Documentos/projeto mestrado/dados/imagens_especies/",
                                    pattern = ".png",
                                    full.names = TRUE),
                rotulo = stringr::str_glue("<i>{Species}</i><img src='{imagem}' width='60'/>"),
                dplyr::across(
                  .cols = dplyr::where(is.character),
                  .fns = ~.x |>
                    forcats::fct_reorder(`Species contribution to beta diversity`)))

contribuicao_df

### Criar gráfico ----

contribuicao_df |>
  ggplot(aes(`Species contribution to beta diversity`, Species)) +
  geom_col(color = "black", fill = "black") +
  scale_y_discrete(labels = contribuicao_df |> dplyr::pull(rotulo)) +
  theme_classic() +
  theme(axis.text = element_text(size = 20, color = "black"),
        axis.text.y = ggtext::element_markdown(size = 20, color = "black"),
        axis.title = element_text(size = 20, color = "black"),
        axis.line = element_line(color = "black", linewidth = 1))

## Relação abundância x contribuição ----

### Coeficiente de Gini ----

coefi_gini <- especies_trat |>
  tidyr::pivot_longer(cols = dplyr::everything(),
                      names_to = "Species",
                      values_to = "Abundance") |>
  dplyr::summarise(gini = Abundance |> ineq::Gini(),
                   .by = Species)

coefi_gini

### Unir os dados ----

contribuicao_df <- contribuicao_df |>
  dplyr::left_join(coefi_gini,
                   by = "Species")

contribuicao_df

### Gráfico ----

contribuicao_df |>
  ggplot(aes(gini, `Species contribution to beta diversity`)) +
  geom_point(size = 5) +
  labs(x = "Gini's Coefficient") +
  theme_classic() +
  theme(axis.text = element_text(size = 20, color = "black"),
        axis.text.y = ggtext::element_markdown(size = 20, color = "black"),
        axis.title = element_text(size = 20, color = "black"),
        axis.line = element_line(color = "black", linewidth = 1))
