# 04 · Contexto del reformulado: presupuesto aprobado y vigente 2026 de cada entidad (SIGEP público, "Presupuesto y su
# Ejecución Gestión 2026", corte al 30-09-2026).
#
# El "Ppto. Aprobado" es el PGE 2026 inicial (Ley 1705); el "Crédito Vigente" ya trae las modificaciones del año, entre
# ellas el reformulado (Ley 1755, julio de 2026). Los dos son presupuesto **agregado** de la entidad (con las
# transferencias que hace a otras), igual que B + E del flujo. Sirve para ver si 2027 sigue lo que el Gobierno ya cambió
# en 2026 o va más allá. El devengado no se usa: el foco es lo programado.
#
# Entrada: datos/crudo/historia/sigep_ejecucion_gasto_por_entidad_2026-09-30.pdf
# Salida:  datos/procesado/aprobado_vigente_2026.csv
# Uso: Rscript analisis/04_vigente_2026.R

suppressPackageStartupMessages({ library(dplyr); library(readr); library(stringr) })
source("analisis/rutas.R")

pdf <- "datos/crudo/historia/sigep_ejecucion_gasto_por_entidad_2026-09-30.pdf"
stopifnot(file.exists(pdf))
txt <- system2("pdftotext", c("-layout", shQuote(pdf), "-"), stdout = TRUE)
num <- "(-?[\\d,]+\\.\\d{2})"
m <- str_match(txt, paste0("^\\s*(\\d+)\\s+(.+?)\\s+(\\d{2} \\w{3} \\d{4})\\s+", paste(rep(num, 7), collapse = "\\s+"), "\\s*$"))
m <- m[!is.na(m[, 1]), , drop = FALSE]
a <- function(x) as.numeric(str_remove_all(x, ","))
tab <- tibble(codigo = as.integer(m[, 2]), nombre_ejecucion = str_squish(m[, 3]),
              aprobado_2026 = a(m[, 5]), vigente_2026 = a(m[, 6])) |>
  distinct(codigo, .keep_all = TRUE)
write_csv(tab, file.path(PROCESADO, "aprobado_vigente_2026.csv"))
message("aprobado_vigente_2026: ", nrow(tab), " entidades; aprobado ", round(sum(tab$aprobado_2026) / 1e6),
        " M Bs, vigente ", round(sum(tab$vigente_2026) / 1e6), " M Bs")
