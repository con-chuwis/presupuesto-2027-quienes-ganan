# 01 · Lee el flujo financiero institucional de cada entidad (SIGEP público, Tomo II) del PGE 2026 y del proyecto 2027.
#
# Entrada: datos/crudo/sigep_pge{2026,2027}/tomo2/flujo_<código>.pdf y entidades.json (los baja
#          captura/sigep_tomo2.py; ya vienen en el repositorio).
# Salida:  datos/procesado/flujos_cuentas.csv.gz  una fila por año, entidad y cuenta del flujo (en bolivianos)
#          datos/procesado/entidades.csv          código, nombre, nivel institucional y si está en 2026 y en 2027
#
# Necesita `pdftotext` (poppler: `brew install poppler` o `apt install poppler-utils`).
# Uso, desde la raíz del repositorio: Rscript analisis/01_leer_flujos.R

suppressPackageStartupMessages({
  library(dplyr); library(purrr); library(readr); library(stringr); library(jsonlite)
})
source("analisis/rutas.R")

leer_pdf <- function(pdf) {
  txt <- system2("pdftotext", c("-layout", shQuote(pdf), "-"), stdout = TRUE)
  # Cuenta (1.2.2.1 o una letra de total: B, E, C=A-B…), descripción e importe. El importe viene con comas de miles,
  # salvo en los resultados (puntos de miles); los montos del flujo son enteros en bolivianos.
  m <- str_match(txt, "^\\s{0,4}([0-9][0-9.]*|[A-J](?:=[A-J+\\-]+)?)\\s{2,}(\\S.*?)\\s{2,}(-?[0-9][0-9.,]*)\\s*$")
  m <- m[!is.na(m[, 1]), , drop = FALSE]
  tibble(cuenta = m[, 2], descripcion = str_squish(m[, 3]),
         importe = as.numeric(str_remove_all(m[, 4], "[.,]")))
}

leer_anio <- function(anio) {
  d <- file.path(CRUDO, sprintf("sigep_pge%d", anio), "tomo2")
  ent <- fromJSON(file.path(d, "entidades.json"))
  pdfs <- list.files(d, pattern = "^flujo_\\d+\\.pdf$", full.names = TRUE)
  cod <- as.integer(str_extract(basename(pdfs), "\\d+"))
  faltan <- setdiff(ent$codigo, cod)
  if (length(faltan)) message(anio, ": faltan ", length(faltan), " flujos (", paste(head(faltan, 10), collapse = ", "), "…)")
  cuentas <- map2(pdfs, cod, \(p, c) leer_pdf(p) |> mutate(codigo = c)) |> list_rbind() |> mutate(anio = anio)
  # Una cuenta puede repetirse al cortar de página: se queda la primera aparición de cada (cuenta, descripción).
  cuentas <- distinct(cuentas, anio, codigo, cuenta, descripcion, .keep_all = TRUE)
  list(cuentas = cuentas, entidades = mutate(as_tibble(ent), anio = anio))
}

r26 <- leer_anio(2026); r27 <- leer_anio(2027)
cuentas <- bind_rows(r26$cuentas, r27$cuentas) |> select(anio, codigo, cuenta, descripcion, importe)

entidades <- bind_rows(r26$entidades, r27$entidades) |>
  group_by(codigo) |>
  summarise(nombre_2026 = nombre[anio == 2026][1], nombre_2027 = nombre[anio == 2027][1],
            nivel = coalesce(nivel[anio == 2027][1], nivel[anio == 2026][1]),
            en_2026 = any(anio == 2026), en_2027 = any(anio == 2027), .groups = "drop") |>
  mutate(nombre = coalesce(nombre_2027, nombre_2026))

dir.create(PROCESADO, showWarnings = FALSE, recursive = TRUE)
write_csv(cuentas, file.path(PROCESADO, "flujos_cuentas.csv.gz"))
write_csv(entidades, file.path(PROCESADO, "entidades.csv"))

# Control: cada flujo trae los totales B (gasto corriente) y E (gasto de capital), y la suma de sus partes cuadra.
ctl <- cuentas |> group_by(anio, codigo) |>
  summarise(B = sum(importe[cuenta == "B"]), cor = sum(importe[cuenta == "1.2"]),
            E = sum(importe[cuenta == "E"]), cap = sum(importe[cuenta == "2.2"]), .groups = "drop") |>
  filter(abs(B - cor) > 1 | abs(E - cap) > 1)
if (nrow(ctl)) { print(ctl); stop("Hay flujos donde B o E no cuadran con 1.2 o 2.2: revisar el lector") }
message("flujos_cuentas: ", nrow(cuentas), " filas; ", n_distinct(cuentas$codigo[cuentas$anio == 2026]), " entidades 2026, ",
        n_distinct(cuentas$codigo[cuentas$anio == 2027]), " entidades 2027")
