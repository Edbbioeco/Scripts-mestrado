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

## Calcular contribuição ----

adespatial::beta.div(especies_trat,
                     method = "hellinger",
                     save.D = TRUE)
