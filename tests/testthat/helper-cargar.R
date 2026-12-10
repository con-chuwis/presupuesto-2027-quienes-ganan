# Carga las funciones del repositorio y apunta a sus datos (las pruebas corren desde tests/testthat/, sin red).
suppressPackageStartupMessages({ library(dplyr); library(readr) })
RAIZ <- normalizePath(file.path("..", ".."))
for (f in list.files(file.path(RAIZ, "R"), pattern = "\\.R$", full.names = TRUE)) source(f, encoding = "UTF-8")
source(file.path(RAIZ, "analisis", "supuestos.R"))
PROC <- file.path(RAIZ, "datos", "procesado")
