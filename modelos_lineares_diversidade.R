# Pacotes ----

library(readxl)

library(tidyverse)

library(vegan)

library(janitor)

library(performance)

library(broom)

library(marginaleffects)

library(flextable)

library(reshape2)

library(betapart)

library(viridis)

library(glmmTMB)

library(DHARMa)

# Dados ----

## Abundância de espécies ----

### Importando ----

especies <- readxl::read_xlsx("C:/Users/LENOVO/OneDrive/Documentos/projeto mestrado/dados/matriz_composicao.xlsx")

### Visualizando ----

especies

especies |> dplyr::glimpse()

## Variáveis ambientais ----

### Importando ----

ambientais <-readxl::read_xlsx("C:/Users/LENOVO/OneDrive/Documentos/projeto mestrado/dados/matriz_ambientais.xlsx")

### Visualizando ----

ambientais

ambientais |> dplyr::glimpse()

# Dataframe do modelo -----

## Riqueza e diversidade alfa -----

### ìndices de diversidade ----

div_alfa <- especies |>
  dplyr::select(!dplyr::contains("natalensis")) |>
  tibble::column_to_rownames(var = "Unidade Amostral") |>
  vegan::renyi(scales = 1, hill = TRUE) |>
  dplyr::as_data_frame() |>
  dplyr::mutate(`Unidade Amostral` = especies$`Unidade Amostral`) |>
  dplyr::relocate(value, .after = `Unidade Amostral`) |>
  dplyr::rename("Q = 1" = value)

div_alfa

### Criando o dataframe ----

df_alfa <- div_alfa |>
  dplyr::left_join(ambientais,
                   by = "Unidade Amostral") |>
  dplyr::rename("Canopy openness" = `Abertura do dossel`,
                "Edge distance" = `Distância da Borda`,
                "Elevation" = Altitude,
                "Water stream distance" = `Distância dos corpos hídricos`,
                "Leaf-litter depth" = `Altura da serrapilheira`)

df_alfa

df_alfa |> dplyr::glimpse()

## Diversidade beta -----

### Valores de diversidade beta por Bray-Curtis ----

especies |>
  tibble::column_to_rownames(var = "Unidade Amostral") |>
  vegan::decostand(method = "hellinger") |>
  betapart::beta.multi.abund()

### Matriz de composição ----

matriz_comp <- especies |>
  tibble::column_to_rownames(var = "Unidade Amostral") |>
  vegan::decostand(method = "hellinger") |>
  vegan::vegdist() |>
  as.numeric() |>
  tibble::tibble() |>
  dplyr::rename("Composition" = 1)

matriz_comp

### Matrizes ambientais ----

matrizes_amb <- purrr::map(
  ambientais[c(2, 4, 6:8)] |> names(),
  \(var){

    ambientais |>
      dplyr::select(var) |>
      vegan::vegdist(method = "euclidean") |>
      as.numeric()

    },
  .progress = TRUE) |>
  purrr::set_names(c("Canopy openness",
                     "Leaf-litter depth",
                     "Water stream distance",
                     "Edge distance",
                     "Elevation")) |>
  dplyr::bind_rows()

matrizes_amb

### Criando o dataframe ----

df_beta <- dplyr::bind_cols(matriz_comp,
                            matrizes_amb)

df_beta

df_beta |> dplyr::glimpse()

# Modelos lineares da diversidade alfa ----

## Multicolinearidade ----

df_alfa[, c(3, 5, 7:9)] |>
  cor(method = "spearman")

## Criar múltiplos modelos ----

modelos <- purrr::map(
  df_alfa[c(3, 5, 7:9)] |>
    janitor::clean_names() |>
    names(),
  \(var){

    formula <- paste0("q_1 ~ ", var) |>
      as.formula()

    lm(formula,
       data = df_alfa |>
         janitor::clean_names())

    },
  .progress = TRUE) |>
  purrr::set_names(df_alfa[c(3, 5, 7:9)] |> names())

modelos

## Avaliar os pressupostos dos modelos ----

purrr::imap(
  modelos,
  \(modelo, var){

    paste0("pressupostos do modelo de: ",
           var) |>
      crayon::yellow() |>
      message()

    modelo |>
      performance::check_heteroscedasticity() |>
      print()

    modelo |>
      performance::check_normality() |>
      print()

    modelo |>
      performance::check_model(check = c("vif",
                                         "qq",
                                         "normality",
                                         "homogeneity"))

    },
  .progress = TRUE)

## Extrair estatísticas dos modelos ----

purrr::map(
  modelos,
  \(modelo) modelo |> summary())

## Extrair efeitos marginais ----

purrr::map(
  modelos,
  \(modelo) modelo |> marginaleffects::avg_comparisons())

## Tabela das estatísticas ----

### Extrair estatísticas ----

resultados_modelos <- purrr::map_dfr(
  modelos,
  \(modelo){

    resultados <- modelo |>
      broom::tidy() |>
      dplyr::filter(term != "(Intercept)") |>
      dplyr::rename("Predictor" = term,
                    "t" = statistic,
                    "pt" = p.value,
                    "β1" = estimate,
                    "SE" = std.error) |>
      dplyr::mutate(Predictor = Predictor |>
                      stringr::str_remove_all("`"),
                    β1 = β1 |> round(4),
                    SE = SE |> round(4),
                    t = t |> round(2),
                    pt = pt |> round(3)) |>
      tidyr::unite(β1:SE,
                   sep = " ± ",
                   col = "β1 ± SE")

    summary <- modelo |>
      summary()

    resultados_summary <- tibble::tibble(
      `F` = summary$fstatistic[1] |> round(2),
      df1 = summary$fstatistic[2],
      df2 = summary$fstatistic[3],
      `pglobal` = pf(q = summary$fstatistic[1],
                     df1 = summary$fstatistic[2],
                     df2 = summary$fstatistic[3],
                     lower.tail = FALSE) |> round(2),
      `Adj. R²` = summary$adj.r.squared |>
        round(2))

    resultados <- resultados |>
      dplyr::bind_cols(resultados_summary)

    },
  .progress = TRUE) |>
  dplyr::arrange(Predictor |> forcats::fct_relevel(
    c("Leaf-litter depth",
      "Canopy openness",
      "Edge distance",
      "Elevation",
      "Water stream distance")))

resultados_modelos

### Estatísticas críticas ----

q_t <- qt(p = 0.05, df = 10, lower.tail = FALSE) |> round(2)

q_t

q_f <- qf(p = 0.05, df1 = 1, df2 = 9, lower.tail = FALSE) |> round(2)

q_f

### Tabela flextable ----

df_q1_flex <- resultados_modelos |>
  dplyr::rename("F1, 9" = `F`) |>
  dplyr::select(!dplyr::contains("df")) |>
  flextable::flextable() |>
  flextable::align(align = "center", part = "all") |>
  flextable::width(j = 2, width = 1.5) |>
  flextable::fontsize(size = 12, part = "all") |>
  flextable::bg(part = "all", bg = "white") |>
  flextable::compose(j = "pt",
                     part = "header",
                     value = flextable::as_paragraph("p",
                                                     flextable::as_sub("t"))) |>
  flextable::compose(j = "F1, 9",
                     part = "header",
                     value = flextable::as_paragraph("F",
                                                     flextable::as_sub("1, 9"))) |>
  flextable::compose(j = "pglobal",
                     part = "header",
                     value = flextable::as_paragraph("p",
                                                     flextable::as_sub("global")))

df_q1_flex

### Exportando a tabela ----

df_q1_flex |>
  flextable::save_as_docx(path = "C:/Users/LENOVO/OneDrive/Documentos/projeto mestrado/dados/tabela_estatisticas_modelos_lineares_diversidade_alfa.docx")

## Preditores significativos ----

q1_predictor <- resultados_modelos |>
  dplyr::filter(abs(t) > q_t & `F` > q_f) |>
  dplyr::pull(Predictor)

q1_predictor

## Gráfico -----

df_alfa |>
  tidyr::pivot_longer(cols = c(3, 5, 7:9),
                      names_to = "Preditor",
                      values_to = "Valor Preditor") |>
  dplyr::mutate(Preditor = Preditor |>
                  forcats::fct_relevel(c("Leaf-litter depth",
                                         "Canopy openness",
                                         "Edge distance",
                                         "Elevation",
                                         "Water stream distance"))) |>
  ggplot(aes(`Valor Preditor`,`Q = 1`)) +
  geom_point(color = "black",
             size = 3.5,
             stroke = 1) +
  facet_wrap(~Preditor, scales = "free_x") +
  geom_smooth(data = . %>%
                dplyr::filter(Preditor %in% q1_predictor),
              method = "lm",
              se = FALSE) +
  labs(x = "Predictor value",
       y = "Diversity (Q = 1)") +
  scale_y_continuous(limits = c(2.5, 4.45)) +
  theme_bw() +
  theme(axis.text = element_text(color = "black", size = 15),
        axis.title = element_text(color = "black", size = 15),
        axis.title.y = ggtext::element_markdown(color = "black", size = 15),
        panel.border = element_rect(color = "black", linewidth = 1),
        panel.grid = element_line(color = "gray60"),
        panel.grid.minor = element_blank(),
        strip.text = element_text(color = "black", size = 20),
        strip.background = element_rect(color = "black", linewidth = 1),
        legend.position = "none",
        title = element_text(color = "black", size = 15),
        panel.background = element_rect(color = "black", linewidth = 1))

ggsave(filename = "C:/Users/LENOVO/OneDrive/Documentos/projeto mestrado/dados/grafico_pontos_q1.png",
       height = 10, width = 12)

# Modelos lineares da diversidade beta -----

## Multicolinearidade ----

### Calcular ----

beta_cor <- df_beta |>
  dplyr::select(2:6) |>
  cor(method = "spearman") |>
  as.matrix()

beta_cor

### Transformar a matriz em data frame ----

beta_cor[upper.tri(beta_cor)] <- NA

beta_cor

cor_df <- beta_cor |>
  reshape2::melt() |>
  tidyr::drop_na() |>
  dplyr::filter(Var1 != Var2) |>
  dplyr::rename("Spearman Correlation Index" = value)

cor_df

### Gráfico ----

cor_df |>
  ggplot(aes(Var1, Var2,
             fill = `Spearman Correlation Index`,
             label = `Spearman Correlation Index` |> round(2))) +
  geom_tile(color = "black", linewidth = 1) +
  geom_text(size = 10) +
  scale_fill_gradientn(colours = c(viridis::viridis(n = 10) |> rev(),
                                   viridis::viridis(n = 10)),
                       limits = c(-1, 1),
                       guide = guide_colourbar(title.position = "top",
                                               title.hjust = 0.5,
                                               barwidth = 25,
                                               frame.colour = "black",
                                               ticks.colour = "black")) +
  coord_equal() +
  labs(x = NULL,
       y = NULL) +
  theme_bw() +
  theme(axis.text = element_text(color = "black", size = 20),
        axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1),
        axis.title = element_text(color = "black", size = 20),
        panel.border = element_rect(color = "black", linewidth = 1),
        strip.text = element_text(color = "black", size = 20),
        strip.background = element_rect(color = "black", linewidth = 1),
        legend.text = element_text(color = "black", size = 20),
        legend.position = "top",
        title = element_text(color = "black", size = 20),
        panel.background = element_rect(color = "black", linewidth = 1))

ggsave(filename = "C:/Users/LENOVO/OneDrive/Documentos/projeto mestrado/dados/correlacao_spearman_beta.png",
       height = 10, width = 12)

## Criar o modelo ----

modelo_beta <- glmmTMB::glmmTMB(Composition ~ `Leaf-litter depth` +
                                  `Canopy openness` +
                                  `Edge distance` +
                                  `Elevation` +
                                  `Water stream distance`,
                                data = df_beta,
                                family = glmmTMB::beta_family())

## Pressupostos do modelo ----

modelo_beta |>
  DHARMa::simulateResiduals(plot = TRUE)

## Avaliar o modelo ----

modelo_beta |>
  summary()

## Pseudo-R² ----

r2_beta <- modelo_beta |> performance::r2_ferrari() |>
  as.numeric() |>
  round(2)

r2_beta

## Efeito marginais ----

modelo_beta |> marginaleffects::avg_comparisons()

## Tabela das estatísticas ----

### Dataframe ----

df_sts <- modelo_beta |>
  summary() |>
  purrr::pluck("coefficients") |>
  purrr::pluck("cond")

df_sts

nomes_var <- df_sts |> rownames()

nomes_var

df_sts_beta <- df_sts |>
  tibble::as_tibble() |>
  dplyr::mutate(Predictor = nomes_var |>
                  stringr::str_remove_all("`") |>
                  stringr::str_replace("hidrico", "hídrico"),
                Estimate = Estimate |> round(4),
                `Std. Error` = `Std. Error` |> round(4),
                `z value` = `z value` |> round(2),
                `Pr(>|z|)` = `Pr(>|z|)` |> round(2),
                `Pr(>|z|)` = dplyr::case_when(
                  `Pr(>|z|)` < 0.01 ~"< 0.01",
                  .default = `Pr(>|z|)` |> as.character()),
                DF = 51) |>
  dplyr::relocate(Predictor, .before = Estimate) |>
  dplyr::filter(!Predictor |> stringr::str_detect("\\(")) |>
  dplyr::rename("β1" = Estimate,
                "EP" = `Std. Error`,
                "z" = `z value`,
                "p" = `Pr(>|z|)`) |>
  tidyr::unite(β1:EP,
               sep = " ± ",
               col = "β1 ± EP") |>
  dplyr::relocate(DF, .before = p)

df_sts_beta

### Tabela flextable ----

df_beta_flex <- df_sts_beta |>
  dplyr::rename("z51" = z) |>
  dplyr::select(-DF) |>
  flextable::flextable() |>
  flextable::align(align = "center", part = "all") |>
  flextable::width(j = 1, width = 1.5) |>
  flextable::width(j = 2, width = 1.5) |>
  flextable::fontsize(size = 12, part = "all") |>
  flextable::bg(part = "all", bg = "white") |>
  flextable::compose(j = "z51",
                     part = "header",
                     value = flextable::as_paragraph("z",
                                                     flextable::as_sub("51"))) |>
  flextable::set_caption(paste0("pseudo-R² = ", r2_beta))

df_beta_flex

df_beta_flex_destacado <- df_sts_beta |>
  dplyr::rename("z51" = z) |>
  dplyr::select(-DF) |>
  flextable::flextable() |>
  flextable::align(align = "center", part = "all") |>
  flextable::width(j = 1, width = 1.5) |>
  flextable::width(j = 2, width = 1.5) |>
  flextable::fontsize(size = 12, part = "all") |>
  flextable::bg(part = "all", bg = "white") |>
  flextable::bg(i = ~abs(z51) > 1.96, bg = "gray") |>
  flextable::compose(j = "z51",
                     part = "header",
                     value = flextable::as_paragraph("z",
                                                     flextable::as_sub("51"))) |>
  flextable::set_caption(paste0("pseudo-R² = ", r2_beta))

df_beta_flex_destacado

### Exportando a tabela ----

df_beta_flex |>
  flextable::save_as_docx(path = "C:/Users/LENOVO/OneDrive/Documentos/projeto mestrado/dados/tabela_estatisticas_modelos_lineares_diversidade_beta.docx")

## Preditores significativos ----

beta_predictor <- df_sts_beta |>
  dplyr::filter(abs(z) > 1.96) |>
  dplyr::pull(Predictor)

beta_predictor

## Gráfico ----

df_beta |>
  tidyr::pivot_longer(cols = 2:6,
                      names_to = "Predictor",
                      values_to = "Valor Predictor") |>
  dplyr::mutate(Predictor = Predictor |>
                  forcats::fct_relevel(c("Leaf-litter depth",
                                         "Canopy openness",
                                         "Edge distance",
                                         "Elevation",
                                         "Water stream distance"))) |>
  ggplot(aes(`Valor Predictor`, Composition)) +
  geom_point(color = "black",
             size = 3.5,
             stroke = 1) +
  geom_smooth(data = . %>%
                dplyr::filter(Predictor %in% beta_predictor),
              method = "lm",
              se = FALSE) +
  facet_wrap(~Predictor, scales = "free_x") +
  labs(x = "Predictor distance",
       y = "Composition distance") +
  theme_bw() +
  theme(axis.text = element_text(color = "black", size = 15),
        axis.title = element_text(color = "black", size = 15),
        axis.title.y = ggtext::element_markdown(color = "black", size = 15),
        panel.border = element_rect(color = "black", linewidth = 1),
        panel.grid = element_line(color = "gray60"),
        panel.grid.minor = element_blank(),
        strip.text = element_text(color = "black", size = 20),
        strip.background = element_rect(color = "black", linewidth = 1),
        legend.position = "none",
        title = element_text(color = "black", size = 15),
        panel.background = element_rect(color = "black", linewidth = 1))

ggsave(filename = "C:/Users/LENOVO/OneDrive/Documentos/projeto mestrado/dados/grafico_pontos_beta.png", height = 10, width = 12)

# Modelos lineares diversidade beta - Unicidade ----

## Impportar funções ----

source("https://raw.githubusercontent.com/Edbbioeco/Scripts-mestrado/main/ruggiero_indices.R")

## Calcular unicidade ----

unicidade <- especies |>
  dplyr::select(!dplyr::contains("natalensis")) |>
  tibble::column_to_rownames(var = "Unidade Amostral") |>
  betapart::beta.pair.abund() |>
  purrr::pluck("beta.bray") |>
  uniqueness() |>
  tibble::enframe(name = "Unidade Amostral",
                  value = "Uniqueness")

unicidade

## Unir aos dados das variáveiss ambientais ----

df_alfa <- df_alfa |>
  dplyr::left_join(unicidade,
                   by = "Unidade Amostral")

df_alfa

df_alfa |> dplyr::glimpse()

## Criar modelos ----

modelos_glm_unicidade <- modelos <- purrr::map(
  df_alfa[c(3, 5, 7:9)] |>
    janitor::clean_names() |>
    names(),
  \(var){

    formula <- paste0("uniqueness ~ ", var) |>
      as.formula()

    glmmTMB::glmmTMB(formula,
                     data = df_alfa |> janitor::clean_names(),
                     family = beta_family)

  },
  .progress = TRUE) |>
  purrr::set_names(df_alfa[c(3, 5, 7:9)] |> names())

modelos_glm_unicidade

## Pressupostos dos modelos ----

purrr::imap(
  modelos_glm_unicidade,
  \(modelo, var){

    modelo |> DHARMa::simulateResiduals(plot = TRUE)

    },
  .progress = TRUE)

## Estatísticas dos modelos ----

purrr::imap_dfr(
  modelos_glm_unicidade,
  \(modelo, var){

    modelo |>
      summary() |>
      purrr::pluck("coefficients") |>
      purrr::pluck("cond") |>
      tibble::as.tibble() |>
      dplyr::mutate(Preditor = var, .before = 1) |>
      dplyr::mutate(pseudo_R2 = modelo |>
                      performance::r2_ferrari() |>
                      purrr::pluck(1)) |>
      dplyr::group_by(Preditor) |>
      dplyr::slice_tail()

    },
  .progress = TRUE)

## Efeitos marginais ----

purrr::imap_dfr(
  modelos_glm_unicidade,
  \(modelo, var){

    modelo |>
      marginaleffects::avg_comparisons() |>
      dplyr::mutate(term = var)

    },
  .progress = TRUE)

## Tabela das estatísticas ----

### Criar dataframe ----

tabelas_sts_unicidade <- purrr::imap_dfr(
  modelos_glm_unicidade,
  \(modelo, var){

    modelo |>
      summary() |>
      purrr::pluck("coefficients") |>
      purrr::pluck("cond") |>
      tibble::as.tibble() |>
      dplyr::mutate(Predictor = var, .before = 1) |>
      dplyr::mutate(Estimate = Estimate |> round(4),
                    `Std. Error` = `Std. Error` |> round(4),
                    `z value` = `z value` |> round(2),
                    `Pr(>|z|)` = dplyr::case_when(

                      `Pr(>|z|)` < 0.01 ~ "< 0.01",
                      .default = `Pr(>|z|)` |>
                        round(3) |>
                        as.character()

                    ),
                    `pseudo-R²` = modelo |>
                      performance::r2_ferrari() |>
                      purrr::pluck(1) |>
                      round(2)) |>
      dplyr::group_by(Predictor) |>
      dplyr::slice_tail() |>
      dplyr::rename("β1" = Estimate,
                    "EP" = `Std. Error`,
                    "z" = `z value`,
                    "p" = `Pr(>|z|)`) |>
      tidyr::unite(β1:EP,
                   sep = " ± ",
                   col = "β1 ± EP")

    },
  .progress = TRUE)

tabelas_sts_unicidade

### Tabela flextable ----

tabela_unicidade_flex <- tabelas_sts_unicidade |>
  flextable::flextable() |>
  flextable::align(align = "center", part = "all") |>
  flextable::width(j = 1, width = 1.5) |>
  flextable::width(j = 2, width = 1.5) |>
  flextable::width(j = 5, width = 1.5) |>
  flextable::fontsize(size = 12, part = "all") |>
  flextable::bg(part = "all", bg = "white")

tabela_unicidade_flex

tabela_unicidade_flex |>
  flextable::save_as_docx(path = "C:/Users/LENOVO/OneDrive/Documentos/projeto mestrado/dados/tabela_sts_unicidade.docx")

## Gráfico ----

### Identificar os preditores significativos ----

preditores_unicidade <- tabelas_sts_unicidade |>
  dplyr::filter(abs(z) > 1.96) |>
  dplyr::pull(Predictor)

preditores_unicidade

### Criar gráfico ----

df_alfa |>
  tidyr::pivot_longer(cols = c(3, 5, 7:9),
                      names_to = "Preditor",
                      values_to = "Valor Preditor") |>
  dplyr::mutate(Preditor = Preditor |>
                  forcats::fct_relevel(c("Leaf-litter depth",
                                         "Canopy openness",
                                         "Edge distance",
                                         "Elevation",
                                         "Water stream distance"))) |>
  ggplot(aes(`Valor Preditor`, Uniqueness)) +
  geom_point(color = "black",
             size = 3.5,
             stroke = 1) +
  facet_wrap(~Preditor, scales = "free_x") +
  geom_smooth(data = . %>%
                dplyr::filter(Preditor %in% preditores_unicidade),
              method = "lm",
              se = FALSE) +
  labs(x = "Predictor value") +
  theme_bw() +
  theme(axis.text = element_text(color = "black", size = 15),
        axis.title = element_text(color = "black", size = 15),
        axis.title.y = ggtext::element_markdown(color = "black", size = 15),
        panel.border = element_rect(color = "black", linewidth = 1),
        panel.grid = element_line(color = "gray60"),
        panel.grid.minor = element_blank(),
        strip.text = element_text(color = "black", size = 20),
        strip.background = element_rect(color = "black", linewidth = 1),
        legend.position = "none",
        title = element_text(color = "black", size = 15),
        panel.background = element_rect(color = "black", linewidth = 1))

ggsave(filename = "C:/Users/LENOVO/OneDrive/Documentos/projeto mestrado/dados/grafico_pontos_unicidade.png",
       height = 10, width = 12)

# Gráficos com as estatísticas ----

## Estatísticas com os valores de referências e traduzidas ----

### Diversidade alfa ----

resultados_modelos_traduzido <- resultados_modelos |>
  dplyr::mutate(diversidade = 4.3,
                Predictor = paste0(Predictor, ""),
                Predictor = dplyr::case_when(
                  Predictor == "Leaf-litter depth" ~ "Altura da serrapilheira",
                  Predictor == "Canopy openness" ~ "Abertura do dossel",
                  Predictor == "Edge distance" ~ "Distância da borda",
                  Predictor == "Elevation" ~ "Elevação",
                  Predictor == "Water stream distance" ~ "Distância dos corpos hídricos"),
                Predictor = Predictor |>
                  forcats::fct_relevel(c("Altura da serrapilheira",
                                         "Abertura do dossel",
                                         "Distância da borda",
                                         "Elevação",
                                         "Distância dos corpos hídricos")),
                sts = paste0("β1 ± SE = ",
                             `β1 ± SE`,
                             ", p<sub>t</sub> = ",
                             pt,
                             "<br>F<sub>",
                             df1,
                             ", ",
                             df2,
                             "</sub> = ",
                             `F`,
                             ", p<sub>global</sub> = ",
                             pglobal,
                             "<br>adj. R² = ",
                             `Adj. R²`)) |>
  dplyr::rename("Preditor" = Predictor) |>
  dplyr::left_join(df_alfa |>
                     tidyr::pivot_longer(cols = c(4, 6, 8:10),
                                         names_to = "Preditor",
                                         values_to = "Valor Preditor") |>
                     dplyr::mutate(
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
                     dplyr::summarise(
                       `Valor Preditor` = `Valor Preditor` |>
                         range() |>
                         mean(),
                       .by = Preditor),
                   by = "Preditor") |>
  as.data.frame()

resultados_modelos_traduzido

### Diversidade beta ----

df_sts_beta_traduzido <- df_sts_beta |>
  dplyr::mutate(composicao = 0.525,
                Predictor = paste0(Predictor, ""),
                Predictor = dplyr::case_when(
                  Predictor == "Leaf-litter depth" ~ "Altura da serrapilheira",
                  Predictor == "Canopy openness" ~ "Abertura do dossel",
                  Predictor == "Edge distance" ~ "Distância da borda",
                  Predictor == "Elevation" ~ "Elevação",
                  Predictor == "Water stream distance" ~ "Distância dos corpos hídricos"),
                Predictor = Predictor |>
                  forcats::fct_relevel(c("Altura da serrapilheira",
                                         "Abertura do dossel",
                                         "Distância da borda",
                                         "Elevação",
                                         "Distância dos corpos hídricos")),
                sts = paste0("β1 ± SE = ",
                             `β1 ± EP`,
                             "<br>z<sub>",
                             DF,
                             "</sub> = ",
                             z,
                             ", p = ",
                             p)) |>
  dplyr::rename("Preditor" = Predictor) |>
  as.data.frame() |>
  dplyr::left_join(df_beta |>
                     tidyr::pivot_longer(cols = 2:6,
                                         names_to = "Preditor",
                                         values_to = "Valor Preditor") |>
                     dplyr::mutate(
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
                     dplyr::summarise(
                       `Valor Preditor` = `Valor Preditor` |>
                         range() |>
                         mean(),
                       .by = Preditor),
                   by = "Preditor") |>
  as.data.frame()

df_sts_beta_traduzido

## Data frame de abundância traduzido ----

### Diversidade alfa ----

df_alfa_traduzido <- df_alfa |>
  tidyr::pivot_longer(cols = c(4, 6, 8:10),
                      names_to = "Preditor",
                      values_to = "Valor Preditor") |>
  dplyr::mutate(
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

df_alfa_traduzido

### Diversidade beta ----

df_beta_traduzido <- df_beta |>
  tidyr::pivot_longer(cols = 2:6,
                      names_to = "Preditor",
                      values_to = "Valor Preditor") |>
  dplyr::mutate(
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

df_beta_traduzido

## Gráficos ----

### Diversidade alfa ----

df_alfa_traduzido |>
  ggplot(aes(`Valor Preditor`,`Q = 1`)) +
  geom_point(color = "black",
             size = 3.5,
             stroke = 1) +
  ggtext::geom_richtext(data = resultados_modelos_traduzido,
                        aes(`Valor Preditor`, diversidade, label = sts),
                        color = "black",
                        fill = "transparent",
                        label.colour = "transparent",
                        fontface = "bold",
                        size = 5) +
  facet_wrap(~Preditor, scales = "free_x") +
  geom_smooth(data = . %>%
                dplyr::filter(Preditor == "Distância da borda"),
              method = "lm",
              se = FALSE) +
  labs(x = "Valor preditor",
       y = "Diversidade (Q = 1)") +
  scale_y_continuous(limits = c(2.5, 4.45)) +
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
  ggview::canvas(height = 10, width = 12)

ggsave(filename = "C:/Users/LENOVO/OneDrive/Documentos/projeto mestrado/dados/apresentação/modelo_diversidade_q1.png",
       height = 10, width = 12)

### Diversidade beta ----

df_beta_traduzido |>
  ggplot(aes(`Valor Preditor`, Composition)) +
  geom_point(color = "black",
             size = 3.5,
             stroke = 1) +
  geom_smooth(data = . %>%
                dplyr::filter(Preditor == "Elevação"),
              method = "lm",
              se = FALSE) +
  ggtext::geom_richtext(data = df_sts_beta_traduzido,
                        aes(`Valor Preditor`, composicao, label = sts),
                        color = "black",
                        fill = "transparent",
                        label.colour = "transparent",
                        fontface = "bold",
                        size = 5) +
  facet_wrap(~Preditor, scales = "free_x") +
  facet_wrap(~Preditor, scales = "free_x") +
  labs(x = "Distância preditora",
       y = "Distância da composição") +
  scale_y_continuous(limits = c(0.1, 0.545)) +
  theme_bw() +
  theme(axis.text = element_text(color = "black", size = 15),
        axis.title = element_text(color = "black", size = 15),
        axis.title.y = ggtext::element_markdown(color = "black", size = 15),
        panel.border = element_rect(color = "black", linewidth = 1),
        strip.text = element_text(color = "black", size = 20),
        strip.background = element_rect(color = "black", linewidth = 1),
        legend.position = "none",
        title = element_text(color = "black", size = 15),
        panel.background = element_rect(color = "black", linewidth = 1)) +
  ggview::canvas(height = 10, width = 12)

ggsave(filename = "C:/Users/LENOVO/OneDrive/Documentos/projeto mestrado/dados/apresentação/modelo_diversidade_beta.png",
       height = 10, width = 12)
