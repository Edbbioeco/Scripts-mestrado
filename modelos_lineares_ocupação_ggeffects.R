# Pacotes -----

library(readxl)

library(tidyverse)

library(magrittr)

library(janitor)

library(crayon)

library(DHARMa)

library(performance)

library(broom)

library(ftExtra)

library(flextable)

library(marginaleffects)

library(ggeffects)

library(ggtext)

# Dados ----

## Abundância de espécies -----

### Importando ----

especies <- readxl::read_xlsx("C:/Users/LENOVO/OneDrive/Documentos/projeto mestrado/dados/levantamento_anuros.xlsx")

### Visualizando ----

especies

especies |> dplyr::glimpse()

### Tratando ----

especies %<>%
  dplyr::mutate(`Segmento da parcelas` = `Segmento da parcelas` |>
                  as.character())

especies |> dplyr::glimpse()

## Variáveis ambientais ----

### Importando ----

ambientais <-readxl::read_xlsx("C:/Users/LENOVO/OneDrive/Documentos/projeto mestrado/dados/matriz_ambientais.xlsx")

### Visualizando ----

ambientais

ambientais |> dplyr::glimpse()

# Dataframe do modelo -----

## Abundância -----

### Criando a matriz ----

especies_ocup <- especies |>
  dplyr::filter(Epípeto %in% c("ramagii", "hylaedactyla", "hoogmoedi")) |>
  dplyr::summarise(Abundância = Abundância |> sum(),
                   .by = c(`Unidade Amostral`, Espécie, Campanha)) |>
  dplyr::summarise(Abundância = Abundância |> max(),
                   .by = c(`Unidade Amostral`, Espécie)) |>
  tidyr::pivot_wider(names_from = Espécie,
                     values_from = Abundância,
                     values_fill = 0) |>
  dplyr::rename("Adenomera aff. hylaedactyla" = 3,
                "Rhinella gr. margaritifera" = 4)

especies_ocup

### Criando o dataframe ----

df_ocupacao <- especies_ocup |>
  dplyr::left_join(ambientais,
                   by = "Unidade Amostral") |>
  dplyr::rename("Canopy openness" = 5,
                "Leaf-litter depth" = 7,
                "Temperature" = 8,
                "Hydric stream distance" = 9,
                "Edge distance" = 10,
                "Elevation" = 11)

df_ocupacao

df_ocupacao |> glimpse()

df_ocupacao |>
  dplyr::select(c(5, 7, 9:11)) |>
  glimpse()

# Modelos lineares ----

## Pristimantis ramagii ----

### Criar modelos ----

modelos_pristimantis <- purrr::map(
  df_ocupacao[c(5, 7, 9:11)] |>
    janitor::clean_names() |>
    names(),
  \(var){

    formula <- paste0("pristimantis_ramagii ~ ", var, " + temperature") |>
      as.formula()

    modelo <- glm(formula,
                  data = df_ocupacao |> janitor::clean_names(),
                  family = poisson(link = "log"))

    },
  .progress = TRUE) |>
  purrr::set_names(df_ocupacao[c(5, 7, 9:11)] |> names())

modelos_pristimantis

### Pressupostos dos modelos ----

purrr::imap(
  modelos_pristimantis,
  \(modelo, nome){

    paste0("pressupostos do modelo de Pristimantis para: ",
           nome) |>
      crayon::green() |>
      message()

    modelo |>
      DHARMa::simulateResiduals(plot = TRUE) |>
      print()

  modelo |>
    performance::r2_mcfadden() |>
    as.numeric() |>
    round(2) |>
    print()

  },
  .progress = TRUE)

### Data frame das estat´siticas ----

resultados_pristimantis <- purrr::imap_dfr(
  modelos_pristimantis,
  \(modelo, nome){

  r2 <- modelo |>
    performance::r2_mcfadden() |>
    as.numeric() |>
    round(2)

  modelo |>
    broom::tidy() |>
    dplyr::filter(term != "(Intercept)") |>
    dplyr::rename("Predictor" = term,
                  "z" = statistic,
                  "p" = p.value) |>
    dplyr::mutate(Species = "Pristimantis ramagii") |>
    dplyr::mutate(`pseudo-R²` = r2[2],
                  Model = nome,
                  p = dplyr::if_else(p < 0.01,
                                     "< 0.01",
                                     p |>
                                       round(2) |>
                                       as.character())) |>
    dplyr::relocate(c(Species, Model), .before = Predictor)

  },
  .progress = TRUE)

resultados_pristimantis

## Adenomera Hylaedactyla ----

### Crir modelos ----

modelos_adenomera <- purrr::map(
  df_ocupacao[c(5, 7, 9:11)] |>
    janitor::clean_names() |>
    names(),
  \(var){

    formula <- paste0("adenomera_aff_hylaedactyla ~ ", var, " + temperature") |>
      as.formula()

    glm(formula,
        data = df_ocupacao |>
          janitor::clean_names(),
        family = poisson(link = "log"))

    },
  .progress = TRUE) |>
  purrr::set_names(df_ocupacao[c(5, 7, 9:11)] |>
                     names())

modelos_adenomera

### Pressupostos dos modelos ----

purrr::imap(
  modelos_adenomera,
  \(modelo, nome){

    paste0("pressupostos do modelo de Adenomera para: ",
           nome) |>
      crayon::green() |>
      message()

    modelo |>
      DHARMa::simulateResiduals(plot = TRUE) |>
      print()

    r2 <- modelo |>
      performance::r2_mcfadden() |>
      as.numeric() |>
      round(2)

    paste0("pseudo-R²: ",
           r2) |>
      crayon::green() |>
      message()

    },
  .progress = TRUE)

### Criar dataframe dos resultados ----

resultados_adenomera <- purrr::imap_dfr(
  modelos_adenomera,
  \(modelo, nome){

    r2 <- modelo |>
      performance::r2_mcfadden() |>
      as.numeric() |>
      round(2)

    modelo |>
      broom::tidy() |>
      dplyr::filter(term != "(Intercept)") |>
      dplyr::rename("Predictor" = term,
                    "z" = statistic,
                    "p" = p.value) |>
      dplyr::mutate(Species = "Adenomera aff. hylaedactyla",
                    `pseudo-R²` = r2[2],
                    Model = nome,
                    p = dplyr::if_else(p < 0.01,
                                       "< 0.01",
                                       p |> round(2) |> as.character())) |>
      dplyr::relocate(c(Species, Model), .before = Predictor)

    },
  .progress = TRUE)

resultados_adenomera

## Rhinella hoogmoedi ----

### Criar modelos ----

modelos_rhinella <- purrr::map(
  df_ocupacao[c(5, 7, 9:11)] |>
    janitor::clean_names() |>
    names(),
  \(var){

    formula <- paste0("rhinella_gr_margaritifera ~ ", var, " + temperature") |>
      as.formula()

    modelo <- glm(formula,
                  data = df_ocupacao |>
                    janitor::clean_names(),
                  family = poisson(link = "log"))

    },
  .progress = TRUE) |>
  purrr::set_names(df_ocupacao[c(5, 7, 9:11)] |>
                     names())

modelos_rhinella

### Pressupostos dos modelos ----

purrr::imap(
  modelos_rhinella,
  \(modelo, nome){

    paste0("pressupostos do modelo de Rhinella para: ",
           nome) |>
      crayon::green() |>
      message()

    modelo |>
      DHARMa::simulateResiduals(plot = TRUE) |>
      print()

    r2 <- modelo |>
      performance::r2_mcfadden() |>
      as.numeric() |>
      round(2)

    paste0("pseudo-R²: ",
           r2) |>
      crayon::green() |>
      message()

    },
  .progress = TRUE)

### Criar dataframe dos resultados ----

resultados_rhinella <- purrr::imap_dfr(
  modelos_rhinella,
  \(modelo, nome){

    r2 <- modelo |>
      performance::r2_mcfadden() |>
      as.numeric() |>
      round(2)

    modelo |>
      broom::tidy() |>
      dplyr::filter(term != "(Intercept)") |>
      dplyr::rename("Predictor" = term,
                    "z" = statistic,
                    "p" = p.value) |>
      dplyr::mutate(Species = "Rhinella gr. margaritifera",
                    `pseudo-R²` = r2[2],
                    Model = nome,
                    p = dplyr::if_else(p < 0.01,
                                       "< 0.01",
                                       p |> round(2) |> as.character())) |>
      dplyr::relocate(c(Species, Model), .before = Predictor)

  },
  .progress = TRUE)

resultados_rhinella

# Tabela das estatísticas ----

## Criando o data frame ----

sts_df <- ls(pattern = "^resultados_") |>
  mget(envir = globalenv()) |>
  dplyr::bind_rows() |>
  dplyr::mutate(Species = paste0("*", Species, "*") |>
                  stringr::str_replace_all(c(" aff. " = "* aff. *",
                                             " gr. " = "* gr. *"))) |>
  dplyr::arrange(Species = Species |>
                   forcats::fct_relevel(c("*Pristimantis ramagii*",
                                          "*Adenomera* aff. *hylaedactyla*",
                                          "*Rhinella* gr. *margaritifera*")),
                 Model = Model |>
                   forcats::fct_relevel(c("Leaf-litter depth",
                                          "Canopy openness",
                                          "Edge distance",
                                          "Elevation",
                                          "Hydric stream distance"))) |>
  dplyr::rename("β1" = estimate,
                "SE" = std.error) |>
  dplyr::mutate("β1 ± SE" = paste0(β1 |> round(4),
                                   " ± ",
                                   SE |> round(4)),
                Predictor = Predictor |>
                  stringr::str_to_title() |>
                  stringr::str_replace("Hydric", "Water") |>
                  stringr::str_replace_all("_", " ") |>
                  stringr::str_remove_all("`"),
                z = z |> round(2)) |>
  dplyr::select(-c(Model, β1, SE)) |>
  dplyr::relocate(`β1 ± SE`, .after = Predictor) |>
  dplyr::mutate(Species = dplyr::case_when(Predictor == "Temperature" ~ NA,
                                           .default = Species),
                `pseudo-R²` = dplyr::case_when(Predictor == "Temperature" ~ NA,
                                               .default = `pseudo-R²`))

sts_df

## Tabela flextable ----

sts_df_flex <- sts_df |>
  flextable::flextable() |>
  flextable::align(align = "center", part = "all") |>
  flextable::width(j = c(1, 3), width = 1.5) |>
  flextable::width(j = 6, width = 1) |>
  flextable::fontsize(size = 12, part = "all") |>
  flextable::bg(part = "all", bg = "white") |>
  ftExtra::colformat_md(j = 1,
                        part = "body")

sts_df_flex

sts_df_flex_destacado <- sts_df |>
  flextable::flextable() |>
  flextable::align(align = "center", part = "all") |>
  flextable::width(j = c(1, 3), width = 1.5) |>
  flextable::width(j = 6, width = 1) |>
  flextable::fontsize(size = 12, part = "all") |>
  flextable::bg(part = "all", bg = "white") |>
  flextable::bg(i = ~abs(z) > 1.96, bg = "gray") |>
  ftExtra::colformat_md(j = 1,
                        part = "body")

sts_df_flex_destacado

## Exportando a tabela ----

sts_df_flex |>
  flextable::save_as_docx(path = "C:/Users/LENOVO/OneDrive/Documentos/projeto mestrado/dados/tabela_estatisticas_modelos_ocupacao.docx")

## Efeitos marginais ----

ls(pattern = "^modelos_") |>
  mget(envir = globalenv()) |>
  purrr::imap_dfr(
    \(modelos, nome){

      purrr::map_dfr(
        modelos,
        \(modelo, nome){

          modelo |> marginaleffects::avg_comparisons() |>
            as.data.frame() |>
            dplyr::mutate(estimate = estimate |> round(4),
                          std.error = std.error |> round(4),
                          p.value = dplyr::case_when(

                            p.value < 0.01 ~ "< 0.01",
                            .default = p.value |>
                              round(4) |>
                              as.character()

                            ))

          }
        ) |>
        dplyr::mutate(Modelo = nome,
                      .before = 1)

      },
    .progress = TRUE)

# Gráficos ----

## Preditores significativos para cada espécie ----

preditores_sig <- purrr::map(
  sts_df |>
    tidyr::drop_na() |>
    dplyr::pull(Species) |>
    unique(),
  \(sps){

    sts_df |>
      dplyr::filter(Species == sps &
                      abs(z) > 1.96 &
                      Predictor != "Temperature") |>
      dplyr::mutate(Predictor = Predictor |>
                      stringr::str_replace("Leaf litter", "Leaf-litter")) |>
      dplyr::pull(Predictor)

    },
  .progress = TRUE) |>
  purrr::set_names(sts_df |>
                     tidyr::drop_na() |>
                     dplyr::pull(Species) |>
                     unique() |>
                     stringr::str_remove_all("\\*"))

preditores_sig

## Linhas de tendência ----

### Criando as linhas de tendência ----

modelos <- c(modelos_pristimantis,
             modelos_adenomera,
             modelos_rhinella)

modelos

sps <- c("Pristimantis ramagii",
         "Adenomera aff. hylaedactyla",
         "Rhinella gr. margaritifera") |>
  rep(each = 5)

sps

variavel <- df_ocupacao |>
  janitor::clean_names() |>
  dplyr::select(c(5, 7, 9:11)) |>
  names() |>
  rep(3)

variavel

df_tendencia <- purrr::pmap_dfr(
  list(modelos,
       variavel, sps),
  \(modelos, variavel, sps){

  ggeffects::ggpredict(model = modelos,
                       terms = variavel) |>
    as.data.frame() |>
    dplyr::select(1:2) |>
    dplyr::mutate(Preditor = variavel,
                  Species = sps) |>
    dplyr::rename("Valor preditor" = 1,
                  "Predicted" = 2)

    },
  .progress = TRUE) |>
  dplyr::mutate(Preditor = dplyr::case_when(
                  Preditor == "Hydric stream distance" ~ "Water stream distance",
                  .default = Preditor),
                Preditor = Preditor |>
                  stringr::str_to_title() |>
                  stringr::str_replace_all("_", " ") |>
                  stringr::str_replace("Leaf litter", "Leaf-litter") |>
                  forcats::fct_relevel(c("Leaf-litter depth",
                                         "Canopy openness",
                                         "Edge distance",
                                         "Elevation",
                                         "Water stream distance"))) |>
  dplyr::group_by(Preditor, Species) |>
  dplyr::slice(c(1, n())) |>
  dplyr::ungroup()

df_tendencia

## Pristimantis ramagii ----

graficos_modelos_lineares <- purrr::pmap(
  list(sps = df_ocupacao[2:4] |>
         names(),
       sps_tag = paste0("<i>",
                        df_ocupacao[2:4] |>
                          names(),
                        "</i> abundance") |>
         stringr::str_replace_all(c(" aff. " = "</i> aff. <i>",
                                    " gr. " = "</i> gr. <i>")),
       seq = list(seq(5, 30, 5),
                  seq(5, 17, 2),
                  seq(0, 12, 2))),
  \(sps, sps_tag, seq){

    df_ocupacao |>
      tidyr::pivot_longer(cols = c(5, 7, 9:11),
                          names_to = "Preditor",
                          values_to = "Valor preditor") |>
      dplyr::mutate(Preditor = dplyr::case_when(
        Preditor == "Hydric stream distance" ~ "Water stream distance",
        .default = Preditor),
        Preditor = Preditor |>
          forcats::fct_relevel(c("Leaf-litter depth",
                                 "Canopy openness",
                                 "Edge distance",
                                 "Elevation",
                                 "Water stream distance"))) |>
      ggplot(aes(`Valor preditor`, .data[[sps]])) +
      geom_point(color = "black",
                 size = 3.5) +
      facet_wrap(~Preditor, scales = "free_x") +
      geom_line(data = df_tendencia |>
                  dplyr::filter(Species == sps &
                                  Preditor %in% preditores_sig[[sps]]),
                aes(`Valor preditor`, Predicted), color = "blue", linewidth = 1) +
      labs(x = "Predictor value",
           y = sps_tag) +
      scale_y_continuous(breaks = seq) +
      theme_bw() +
      theme(axis.text = element_text(color = "black", size = 15),
            axis.title = element_text(color = "black", size = 15),
            axis.title.y = ggtext::element_markdown(color = "black", size = 15),
            panel.border = element_rect(color = "black", linewidth = 1),
            strip.text = element_text(color = "black", size = 20),
            strip.background = element_rect(color = "black", linewidth = 1),
            legend.position = "none",
            title = element_text(color = "black", size = 15),
            panel.grid = element_line(color = "gray60"),
            panel.grid.minor = element_blank(),
            panel.background = element_rect(color = "black", linewidth = 1))

    },
  .progress = TRUE) |>
  purrr::set_names(df_ocupacao[2:4] |>
                     names())

graficos_modelos_lineares

df_ocupacao |>
  tidyr::pivot_longer(cols = c(5, 7, 9:11),
                      names_to = "Preditor",
                      values_to = "Valor preditor") |>
  dplyr::mutate(Preditor = dplyr::case_when(
    Preditor == "Hydric stream distance" ~ "Water stream distance",
    .default = Preditor),
                Preditor = Preditor |>
                  forcats::fct_relevel(c("Leaf-litter depth",
                                         "Canopy openness",
                                         "Edge distance",
                                         "Elevation",
                                         "Water stream distance"))) |>
  ggplot(aes(`Valor preditor`, `Pristimantis ramagii`)) +
  geom_point(color = "black",
             size = 3.5) +
  facet_wrap(~Preditor, scales = "free_x") +
  geom_line(data = df_tendencia |>
              dplyr::filter(Species == "Pristimantis ramagii" &
                              Preditor %in% preditores_sig[["Pristimantis ramagii"]]),
            aes(`Valor preditor`, Predicted), color = "blue", linewidth = 1) +
  labs(x = "Predictor value",
       y = "<i>Pristimantis ramagii</i> abundance") +
  scale_y_continuous(breaks = seq(5, 30, 5)) +
  theme_bw() +
  theme(axis.text = element_text(color = "black", size = 15),
        axis.title = element_text(color = "black", size = 15),
        axis.title.y = ggtext::element_markdown(color = "black", size = 15),
        panel.border = element_rect(color = "black", linewidth = 1),
        strip.text = element_text(color = "black", size = 20),
        strip.background = element_rect(color = "black", linewidth = 1),
        legend.position = "none",
        title = element_text(color = "black", size = 15),
        panel.grid = element_line(color = "gray60"),
        panel.grid.minor = element_blank(),
        panel.background = element_rect(color = "black", linewidth = 1))

ggsave(filename = "C:/Users/LENOVO/OneDrive/Documentos/projeto mestrado/dados/modelo_abundancia_pristimantis_multiplo_ggeffects.png",
       height = 10, width = 12)

## Adenomera hylaedactyla ----

df_ocupacao |>
  tidyr::pivot_longer(cols = c(5, 7, 9:11),
                      names_to = "Preditor",
                      values_to = "Valor preditor") |>
  dplyr::mutate(Preditor = dplyr::case_when(
    Preditor == "Hydric stream distance" ~ "Water stream distance",
    .default = Preditor),
                Preditor = Preditor |>
                  forcats::fct_relevel(c("Leaf-litter depth",
                                         "Canopy openness",
                                         "Edge distance",
                                         "Elevation",
                                         "Water stream distance"))) |>
  ggplot(aes(`Valor preditor`, `Adenomera aff. hylaedactyla`)) +
  geom_point(color = "black",
             size = 3.5) +
  facet_wrap(~Preditor, scales = "free_x") +
  geom_line(data = df_tendencia |>
              dplyr::filter(Species == "Adenomera aff. hylaedactyla" &
                              Preditor %in% prediotores_adenomera),
            aes(`Valor preditor`, Predicted),
            color = "blue", linewidth = 1) +
  labs(x = "Predictor value",
       y = "<i>Adenomera</i> aff. <i>hylaedactyla</i> abundance") +
  scale_y_continuous(breaks = seq(5, 17, 2)) +
  theme_bw() +
  theme(axis.text = element_text(color = "black", size = 15),
        axis.title = element_text(color = "black", size = 15),
        axis.title.y = ggtext::element_markdown(color = "black", size = 15),
        panel.border = element_rect(color = "black", linewidth = 1),
        strip.text = element_text(color = "black", size = 20),
        strip.background = element_rect(color = "black", linewidth = 1),
        legend.position = "none",
        title = element_text(color = "black", size = 15),
        panel.grid = element_line(color = "gray60"),
        panel.grid.minor = element_blank(),
        panel.background = element_rect(color = "black", linewidth = 1)) +
  ggview::canvas(height = 10,
                 width = 12)

ggsave(filename = "C:/Users/LENOVO/OneDrive/Documentos/projeto mestrado/dados/modelo_abundancia_adenomera_multiplo_ggeffect.png",
       height = 10, width = 12)

## Rhinella hoogmoedi ----

df_ocupacao |>
  tidyr::pivot_longer(cols = c(5, 7, 9:11),
                      names_to = "Preditor",
                      values_to = "Valor preditor") |>
  dplyr::mutate(Preditor = paste0(Preditor, ""),
                Preditor = dplyr::case_when(
                  Preditor == "Hydric stream distance" ~ "Water stream distance",
                  .default = Preditor),
                Preditor = Preditor |>
                  forcats::fct_relevel(c("Leaf-litter depth",
                                         "Canopy openness",
                                         "Edge distance",
                                         "Elevation",
                                         "Water stream distance"))) |>
  ggplot(aes(`Valor preditor`, `Rhinella gr. margaritifera`)) +
  geom_point(color = "black",
             size = 3.5) +
  facet_wrap(~Preditor, scales = "free_x") +
  geom_line(data = df_tendencia |>
              dplyr::filter(Species == "Rhinella gr. margaritifera" &
                              Preditor %in% prediotores_rhinella),
            aes(`Valor preditor`, Predicted), color = "blue", linewidth = 1) +
  labs(x = "Predictor value",
       y = "<i>Rhinella</i> gr. <i>margaritifera</i> abundance") +
  scale_y_continuous(breaks = seq(0, 12, 2)) +
  theme_bw() +
  theme(axis.text = element_text(color = "black", size = 15),
        axis.title = element_text(color = "black", size = 15),
        axis.title.y = ggtext::element_markdown(color = "black", size = 15),
        panel.border = element_rect(color = "black", linewidth = 1),
        strip.text = element_text(color = "black", size = 15),
        strip.background = element_rect(color = "black", linewidth = 1),
        legend.position = "none",
        title = element_text(color = "black", size = 15),
        panel.grid = element_line(color = "gray60"),
        panel.grid.minor = element_blank(),
        panel.background = element_rect(color = "black", linewidth = 1)) +
  ggview::canvas(height = 10,
                 width = 12)

ggsave(filename = "C:/Users/LENOVO/OneDrive/Documentos/projeto mestrado/dados/modelo_abundancia_rhinella_multiplo_ggeffect.png",
       height = 10, width = 12)

# Gráficos com as estatísticas ----

## Estatísticas ----

sts_df_2 <- sts_df |>
  tidyr::drop_na() |>
  dplyr::mutate(Abundancia = dplyr::case_when(
    Species == "Pristimantis ramagii" ~ 30,
    Species == "Adenomera aff. hylaedactyla" ~ 17,
    Species == "Rhinella hoogmoedi" ~ 11.5
  ),
  p = dplyr::case_when(
    !p |> stringr::str_detect("<") ~ paste0("= ", p),
    .default = p
  ),
  sts = paste0("β1 ± SE = ",
               `β1 ± SE`,
               "<br>z = ",
               z |> round(2),
               ", p ",
               p,
               ", pseudo-R² = ",
               `pseudo-R²`)) |>
  rename("Preditor" = Predictor) |>
  dplyr::left_join(df_ocupacao |>
                     tidyr::pivot_longer(cols = c(5, 7, 9:11),
                                         names_to = "Preditor",
                                         values_to = "Valor preditor") |>
                     dplyr::summarise(`Valor preditor` = `Valor preditor` |>
                                        range() |>
                                        mean(),
                                      .by = Preditor) |>
                     dplyr::mutate(
                       Preditor = dplyr::case_when(
                         Preditor == "Hydric stream distance" ~ "Water stream distance",
                         .default = Preditor
                       )),
                   by = "Preditor") |>
  dplyr::mutate(Preditor = paste0(Preditor, ""),
                Preditor = dplyr::case_when(
                  Preditor == "Leaf-litter depth" ~ "Altura da serrapilheira",
                  Preditor == "Canopy openness" ~ "Abertura do dossel",
                  Preditor == "Edge distance" ~ "Distância da borda",
                  Preditor == "Elevation" ~ "Elevação",
                  Preditor == "Water stream distance" ~ "Distância dos corpos hídricos"),
                Preditor = Preditor |>
                  forcats::fct_relevel(c("Altura da serrapilheira",
                                         "Abertura do dossel",
                                         "Distância da borda",
                                         "Elevação",
                                         "Distância dos corpos hídricos"))) |>
  as.data.frame()

sts_df_2

## Data frame traduzido ----

### Dados de abundância ----

df_ocupacao_traduzido <- df_ocupacao |>
  tidyr::pivot_longer(cols = c(5, 7, 9:11),
                      names_to = "Preditor",
                      values_to = "Valor preditor") |>
  dplyr::mutate(Preditor = paste0(Preditor, ""),
                Preditor = dplyr::case_when(
                  Preditor == "Leaf-litter depth" ~ "Altura da serrapilheira",
                  Preditor == "Canopy openness" ~ "Abertura do dossel",
                  Preditor == "Edge distance" ~ "Distância da borda",
                  Preditor == "Elevation" ~ "Elevação",
                  Preditor == "Hydric stream distance" ~ "Distância dos corpos hídricos"),
                Preditor = Preditor |>
                  forcats::fct_relevel(c("Altura da serrapilheira",
                                         "Abertura do dossel",
                                         "Distância da borda",
                                         "Elevação",
                                         "Distância dos corpos hídricos"))) |>
  as.data.frame()

df_ocupacao_traduzido

### Tendencias ----

df_tendencia_traduzido <- df_tendencia |>
  dplyr::mutate(Preditor = paste0(Preditor, ""),
                Preditor = dplyr::case_when(
                  Preditor == "Leaf-litter depth" ~ "Altura da serrapilheira",
                  Preditor == "Canopy openness" ~ "Abertura do dossel",
                  Preditor == "Edge distance" ~ "Distância da borda",
                  Preditor == "Elevation" ~ "Elevação",
                  Preditor == "Water stream distance" ~ "Distância dos corpos hídricos"),
                Preditor = Preditor |>
                  forcats::fct_relevel(c("Altura da serrapilheira",
                                         "Abertura do dossel",
                                         "Distância da borda",
                                         "Elevação",
                                         "Distância dos corpos hídricos"))) |>
  as.data.frame()

df_tendencia_traduzido

## Pristimantis ramagii ----

df_ocupacao_traduzido |>
  ggplot(aes(`Valor preditor`, `Pristimantis ramagii`)) +
  geom_point(color = "black",
             size = 3.5) +
  ggtext::geom_richtext(data = sts_df_2 |>
                          dplyr::filter(Species == "Pristimantis ramagii"),
                        aes(`Valor preditor`, Abundancia, label = sts),
                        color = "black",
                        fill = "transparent",
                        label.colour = "transparent",
                        fontface = "bold",
                        size = 5) +
  facet_wrap(~Preditor, scales = "free_x") +
  geom_line(data = df_tendencia_traduzido |>
              dplyr::filter(Species == "Pristimantis ramagii" &
                              Preditor %in% c("Altura da serrapilheira",
                                              "Abertura do dossel",
                                              "Distância dos corpos hídricos")),
            aes(`Valor preditor`, Predicted), color = "blue", linewidth = 1) +
  labs(x = "Valor preditor",
       y = "Abundância de <i>Pristimantis ramagii</i>") +
  theme_bw() +
  theme(axis.text = element_text(color = "black", size = 20),
        axis.title = element_text(color = "black", size = 20),
        axis.title.y = ggtext::element_markdown(color = "black", size = 20),
        panel.border = element_rect(color = "black", linewidth = 1),
        strip.text = element_text(color = "black", size = 20),
        strip.background = element_rect(color = "black", linewidth = 1),
        legend.position = "none",
        title = element_text(color = "black", size = 20),
        panel.background = element_rect(color = "black", linewidth = 1)) +
  ggview::canvas(height = 10,
                 width = 12)

ggsave(filename = "C:/Users/LENOVO/OneDrive/Documentos/projeto mestrado/dados/apresentação/modelo_abundancia_pristimantis_ramagii.png",
       height = 10,
       width = 12)

## Adenomera aff. hylaedactyla ----

df_ocupacao_traduzido |>
  ggplot(aes(`Valor preditor`, `Adenomera hylaedactyla`)) +
  geom_point(color = "black",
             size = 3.5) +
  ggtext::geom_richtext(data = sts_df_2 |>
                          dplyr::filter(Species == "Adenomera aff. hylaedactyla"),
                        aes(`Valor preditor`, Abundancia, label = sts),
                        color = "black",
                        fill = "transparent",
                        label.colour = "transparent",
                        fontface = "bold",
                        size = 5) +
  facet_wrap(~Preditor, scales = "free_x") +
  labs(x = "Valor preditor",
       y = "Abundância de <i>Adenomera</i> aff. <i>hylaedactyla</i>") +
  scale_y_continuous(limits = c(5, 17.65)) +
  theme_bw() +
  theme(axis.text = element_text(color = "black", size = 20),
        axis.title = element_text(color = "black", size = 20),
        axis.title.y = ggtext::element_markdown(color = "black", size = 20),
        panel.border = element_rect(color = "black", linewidth = 1),
        strip.text = element_text(color = "black", size = 20),
        strip.background = element_rect(color = "black", linewidth = 1),
        legend.position = "none",
        title = element_text(color = "black", size = 20),
        panel.background = element_rect(color = "black", linewidth = 1)) +
  ggview::canvas(height = 10,
                 width = 12)

ggsave(filename = "C:/Users/LENOVO/OneDrive/Documentos/projeto mestrado/dados/apresentação/modelo_abundancia_adenomera_hylaedactyla.png",
       height = 10,
       width = 12)

### Rhinella hoogmoedi ----

df_ocupacao_traduzido |>
  ggplot(aes(`Valor preditor`, `Rhinella hoogmoedi`)) +
  geom_point(color = "black",
             size = 3.5) +
  ggtext::geom_richtext(data = sts_df_2 |>
                          dplyr::filter(Species == "Rhinella hoogmoedi"),
                        aes(`Valor preditor`, Abundancia, label = sts),
                        color = "black",
                        fill = "transparent",
                        label.colour = "transparent",
                        fontface = "bold",
                        size = 5) +
  facet_wrap(~Preditor, scales = "free_x") +
  geom_line(data = df_tendencia_traduzido |>
              dplyr::filter(Species == "Rhinella hoogmoedi" &
                              Preditor %in% c("Abertura do dossel",
                                              "Distância da borda",
                                              "Elevação")),
            aes(`Valor preditor`, Predicted), color = "blue", linewidth = 1) +
  labs(x = "Valor preditor",
       y = "Abundância de <i>Rhinella hoogmoedi</i>") +
  theme_bw() +
  theme(axis.text = element_text(color = "black", size = 20),
        axis.title = element_text(color = "black", size = 20),
        axis.title.y = ggtext::element_markdown(color = "black", size = 20),
        panel.border = element_rect(color = "black", linewidth = 1),
        strip.text = element_text(color = "black", size = 20),
        strip.background = element_rect(color = "black", linewidth = 1),
        legend.position = "none",
        title = element_text(color = "black", size = 15),
        panel.background = element_rect(color = "black", linewidth = 1)) +
  ggview::canvas(height = 10,
                 width = 12)

ggsave(filename = "C:/Users/LENOVO/OneDrive/Documentos/projeto mestrado/dados/apresentação/modelo_abundancia_rhinella_hoogmoedi.png",
       height = 10,
       width = 12)
