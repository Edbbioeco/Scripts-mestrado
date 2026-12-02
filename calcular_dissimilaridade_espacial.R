# Pacotes ----

library(readxl)

library(tidyverse)

library(sf)

library(betapart)

library(vegan)

library(janitor)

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

# Matrizes de didsimilaridade ----

## Composição ----

## Bray-Curtis ----

matriz_comp_bray <- especies |>
  tibble::column_to_rownames(var = "Unidade Amostral") |>
  vegan::decostand(method = "hellinger") |>
  betapart::beta.pair.abund() |>
  purrr::set_names(c("variacao_balanceada",
                     "gradiente_de_variacao",
                     "bray_curtis"))

matriz_comp_bray

### Sorensen ----

matriz_comp_sorensen <- especies |>
  tibble::column_to_rownames(var = "Unidade Amostral") |>
  vegan::decostand(method = "pa") |>
  betapart::beta.pair() |>
  purrr::set_names(c("substituicao",
                     "aninhamento",
                     "sorensen"))

matriz_comp_sorensen

## Matrizes ambientais ----

matrizes_amb <- purrr::map(
  ambientais[c(2, 4, 6:8)] |> names(),
  \(var){

    ambientais[c("Unidade Amostral", var)] |>
      tibble::column_to_rownames(var = "Unidade Amostral") |>
      vegan::vegdist(method = "euclidean")

  },
  .progress = TRUE) |>
  purrr::set_names(ambientais[c(2, 4, 6:8)] |>
                     janitor::clean_names() |>
                     names())

matrizes_amb

## Matriz de distância geográfica ----

matriz_geo <- parcelas_cent |>
  dplyr::filter(Trlh.Pr != "1-1") |>
  sf::st_distance() |>
  as.dist()

matriz_geo

# Teste de mantel parcial ----

## Criar modelos ----

modelos_mantel_parcial <- purrr::map(
  ls(pattern = "^matriz_comp_") |>
    mget(envir = globalenv()),
  \(matriz_composicao){

    purrr::map(
      matriz_composicao,
      \(componentes){

        purrr::map(
          matrizes_amb,
          \(matrizes_ambientais){

            vegan::mantel.partial(componentes,
                                  matrizes_ambientais,
                                  matriz_geo)

            }
          )

        }
      ) |>
      purrr::flatten()

    },
  .progress = TRUE) |>
  purrr::flatten() |>
  purrr::set_names(

    tidyr::expand_grid(matriz = purrr::map(
      ls(pattern = "^matriz_comp_",
         envir = globalenv()) |>
        mget(envir = globalenv()),
      \(matriz){

        matriz |> names()

        }) |>
        purrr::list_c() |>
        as.character(),
                       var = matrizes_amb |> names()) |>
      dplyr::mutate(nome = purrr::map2_chr(
        matriz,
        var,
        \(matriz, var){

          paste0(matriz, " - ", var, " - espacial")

        }
      )) |>
      dplyr::pull(nome)

  )

modelos_mantel_parcial

## Criar dataframe dos modelos ----

df_mantel_parcial <- purrr::imap_dfr(
  modelos_mantel_parcial,
  \(modelo, id){

    tibble::tibble(r = modelo$statistic,
                   p = modelo$signif,
                   variavel = id,
                   signficancia = dplyr::case_when(

                     p < 0.05 ~ "sim",
                     .default = "não"

                   ))

  },
  .progress = TRUE)

df_mantel_parcial |>
  print(n = Inf)

# Teste de mantel para apenas distância ----

## Calcular teste de mantel ----

modelos_mantel_espacial <- purrr::map(
  ls(pattern = "^matriz_comp_") |>
    mget(envir = globalenv()),
  \(matriz_composicao){

    purrr::map(
      matriz_composicao,
      \(componente){

        vegan::mantel(componente,
                      matriz_geo)

        }
      )

    },
  .progress = TRUE) |>
  purrr::flatten() |>
  purrr::set_names(purrr::map(
    ls(pattern = "^matriz_comp_",
       envir = globalenv()) |>
      mget(envir = globalenv()),
    \(matriz){

      matriz |> names()

    }) |>
      purrr::list_c() |>
      as.character())

modelos_mantel_espacial

## Criar dataframe dos modelos ----

df_mantel_espacial <- purrr::imap_dfr(
  modelos_mantel_espacial,
  \(modelo, id){

    tibble::tibble(r = modelo$statistic,
                   p = modelo$signif,
                   variavel = id,
                   signficancia = dplyr::case_when(

                     p < 0.05 ~ "sim",
                     .default = "não"

                   ))

  },
  .progress = TRUE)

df_mantel_espacial

# Gráficos ----

## Extrair os vetores das matrizes de distância ----

### Matrizes de composição ----

df_vetor_comp <- purrr::map(
  ls(pattern = "^matriz_comp_") |>
    mget(envir = globalenv()) |>
    purrr::flatten(),
  \(componente){

    componente |>
      as.numeric()

    },
  .progress = TRUE) |>
  dplyr::bind_cols()

df_vetor_comp

### Matrizes ambientais ----

df_vetor_amb <- purrr::map(
  matrizes_amb,
  \(matriz){

    matriz |>
      as.numeric()

  },
  .progress = TRUE) |>
  dplyr::bind_cols()

df_vetor_amb


### Matriz geográfica ----

df_vetor_geo <- matriz_geo |>
  as.numeric() |>
  dplyr::bind_cols() |>
  dplyr::rename(geografica = 1)

df_vetor_geo

## Unir os dados ----

vetores_df <- purrr::map_chr(
    c(2, 1, 3),
    \(id){

      ls(pattern = "^df_vetor_",
         envir = globalenv())[id]

      },
    .progress = TRUE) |>
  mget(envir = globalenv()) |>
  dplyr::bind_cols()

vetores_df

vetores_df |> dplyr::glimpse()

## Criar dataframe unificado de significâncias ----

df_significancias <- ls(pattern = "^df_mantel_") |>
  mget(envir = globalenv()) |>
  purrr::map2_dfr(
    c("espacial", "ambiental"),
    \(base, tipo){

      base |>
        dplyr::mutate(tipo = tipo)

      },
    .progress = TRUE) |>
  dplyr::mutate(var = dplyr::case_when(

    tipo == "espacial" ~ "geografica",
    tipo == "ambiental" ~ variavel |> stringr::word(3)

    ),
                variavel = variavel |> stringr::word(1))

df_significancias

## Unir os dados ----

df_unido <- vetores_df |>
  tidyr::pivot_longer(cols = 1:6,
                      names_to = "variavel",
                      values_to = "Dissimilaridade da composição") |>
  tidyr::pivot_longer(cols = 1:6,
                      names_to = "var",
                      values_to = "Distância") |>
  dplyr::left_join(df_significancias,
                   by = c("variavel", "var")) |>
  dplyr::mutate(p = dplyr::case_when(p < 0.01 ~ "< 0.01",
                                     .default = paste0("= ", p |> round(2))),
                sts = purrr::map2(
                  r,
                  p,
                  \(r, p){

                    paste0("r = ", r |> round(2), ", p ", p)

                    }
                  ))

df_unido |> as.data.frame()

## Gráficos ----

### Ambientais ----

graficos_mantel_parcial <- purrr::map(
  df_unido |>
    dplyr::pull(variavel) |>
    unique(),
  \(componente){

    df_unido |>
      dplyr::filter(tipo == "ambiental" &
                      variavel == componente) |>
      dplyr::mutate(var = var |> stringr::str_replace_all("_", " ")) |>
      ggplot(aes(Distância, `Dissimilaridade da composição`, label = sts)) +
      geom_point(size = 5) +
      geom_smooth(data = . %>%
                    dplyr::filter(signficancia == "sim"),
                  method = "lm",
                  linewidth = 1,
                  se = FALSE) +
      geom_label(data = \(df){

        df |>
          dplyr::group_by(var) |>
          dplyr::summarise(
            Distância = Distância |> range() |> mean(),
            `Dissimilaridade da composição` = `Dissimilaridade da composição` |> max(),
            sts = sts |> dplyr::first(),
            .groups = "drop")

      },
      size = 7,
      fill = "gray") +
      facet_wrap(~var, scale = "free_x") +
      labs(y = paste0("Dissimilaridade da composição de ",
                      componente |> stringr::str_replace_all("_", " "))) +
      geom_vline(xintercept = -Inf,
                 color = "black", linewidth = 1) +
      theme_classic() +
      theme(axis.text = element_text(color = "black", size = 20),
            axis.title = element_text(color = "black", size = 20),
            axis.line = element_line(color = "black", linewidth = 1),
            strip.text = element_text(color = "black", size = 20),
            strip.background = element_rect(color = "black", fill = "gray",
                                            linewidth = 2))

    },
  .progress = TRUE) |>
  purrr::set_names(paste0("mantel_parcial_",
                          df_unido |>
                            dplyr::pull(variavel) |>
                            unique()))

graficos_mantel_parcial

purrr::imap(
  graficos_mantel_parcial,
  \(grafico, nome){

    ggsave(plot = grafico,
           filename = paste0(
             "C:/Users/LENOVO/OneDrive/Documentos/projeto mestrado/dados/testes_mantel/",
             nome,
             ".png"),
           height = 12,
           width = 16)

    },
  .progress = TRUE)

### Espaciais ----

df_unido |>
  dplyr::filter(tipo == "espacial") |>
  dplyr::mutate(variavel = variavel |>
                  stringr::str_replace_all("_", " ") |>
                  stringr::str_replace("bray curtis", "bray-curtis") |>
                  forcats::fct_relevel(c("variacao balanceada",
                                         "gradiente de variacao",
                                         "bray-curtis",
                                         "substituicao",
                                         "aninhamento",
                                         "sorensen"))) |>
  ggplot(aes(Distância, `Dissimilaridade da composição`, label = sts)) +
  geom_point(size = 5) +
  geom_smooth(data = . %>%
                dplyr::filter(signficancia == "sim"),
              method = "lm",
              linewidth = 1,
              se = FALSE) +
  geom_label(data = \(df){

    df |>
      dplyr::group_by(variavel) |>
      dplyr::summarise(
        Distância = Distância |> range() |> mean(),
        `Dissimilaridade da composição` = `Dissimilaridade da composição` |> max(),
        sts = sts |> dplyr::first(),
        .groups = "drop")

  },
  size = 7,
  fill = "gray") +
  facet_wrap(~variavel, scale = "free_y") +
  labs(x = "Distância geográfica (m)
       ") +
  geom_vline(xintercept = -Inf,
             color = "black", linewidth = 1) +
  theme_classic() +
  theme(axis.text = element_text(color = "black", size = 20),
        axis.title = element_text(color = "black", size = 20),
        axis.line = element_line(color = "black", linewidth = 1),
        strip.text = element_text(color = "black", size = 20),
        strip.background = element_rect(color = "black", fill = "gray",
                                        linewidth = 2))

ggsave(filename = "C:/Users/LENOVO/OneDrive/Documentos/projeto mestrado/dados/testes_mantel/mantel_espacial.png",
       height = 12,
       width = 16)
