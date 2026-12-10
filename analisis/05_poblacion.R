# 05 · Población del Censo 2024 por departamento (INE, microdatos vía el paquete censosbo), para el gasto por habitante.
# Salida: datos/procesado/poblacion_2024.csv. Uso: Rscript analisis/05_poblacion.R
suppressPackageStartupMessages({ library(censosbo); library(dplyr); library(readr) })
source("analisis/rutas.R")
pob <- get_personas_2024(variables = "idep", as = "arrow", verbose = FALSE) |>
  count(idep) |> collect() |>
  left_join(departamentos(), by = "idep") |>
  transmute(idep = as.integer(idep), departamento = nombre_dep, poblacion_2024 = as.integer(n)) |>
  arrange(idep)
write_csv(pob, file.path(PROCESADO, "poblacion_2024.csv"))
print(pob); message("Total: ", sum(pob$poblacion_2024))
