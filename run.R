#!/usr/bin/env Rscript
# Punto de entrada: verifica los archivos originales, corre los pasos del análisis en orden y compara cada cifra
# recalculada con la del artículo.
#
#   Rscript run.R             # con los datos incluidos en el repositorio, sin red
#   Rscript run.R --censo     # además, vuelve a sacar la población y los municipios del INE con el paquete censosbo
#
# Los pasos 02 (clave funcional, desde la base de Presupuesto Abierto, de 128 MB) y 05 (población por departamento, con
# censosbo) necesitan datos que no vienen en el repositorio. Se saltan, y los pasos siguientes usan los resultados que ya
# están en datos/procesado/ (clave_funcional_2025.csv, departamento_entidad_2025.csv, poblacion_2024.csv):
#   - 02 corre solo si la variable PA_GASTO apunta a gasto.parquet.
#   - 05 corre solo con --censo.

args <- commandArgs(trailingOnly = TRUE)
raiz <- local({
  f <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  if (length(f)) dirname(normalizePath(f)) else getwd()
})
setwd(raiz)
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f, encoding = "UTF-8")

message("Verificando el sha256 de los archivos originales...")
v <- verificar_manifiesto("datos/crudo")
if (!all(v$ok)) {
  print(v[!v$ok, c("archivo", "sha256", "sha256_actual")])
  stop("Hay archivos que no cuadran con su sha256 en datos/crudo/fuentes.csv")
}
message("  ", nrow(v), " archivos, todos con su sha256.")

# Con --censo, 08 usa censosbo; sin él, usa los CSV incluidos.
Sys.setenv(SIN_CENSOSBO = if ("--censo" %in% args) "0" else "1")

correr <- function(script) {
  message("\n== ", script, " ==")
  st <- system2(file.path(R.home("bin"), "Rscript"), script)
  if (st != 0) stop(script, " falló (estado ", st, ")")
}

correr("analisis/01_leer_flujos.R")
pa <- Sys.getenv("PA_GASTO", "")
if (nzchar(pa) && file.exists(path.expand(pa))) {
  correr("analisis/02_clave_funcional.R")
} else {
  message("\n== analisis/02_clave_funcional.R: se salta (PA_GASTO no apunta a gasto.parquet); ",
          "se usa datos/procesado/clave_funcional_2025.csv ==")
}
correr("analisis/03_tipologia.R")
correr("analisis/04_vigente_2026.R")
if ("--censo" %in% args) {
  correr("analisis/05_poblacion.R")
} else {
  message("\n== analisis/05_poblacion.R: se salta (sin --censo); se usa datos/procesado/poblacion_2024.csv ==")
}
correr("analisis/06_comparar.R")
correr("analisis/08_municipios.R")
correr("analisis/cifras.R")

message("\n== Concordancia con el artículo ==")
cc <- concordancia()
utils::write.csv(cc, "salida/concordancia.csv", row.names = FALSE, na = "", fileEncoding = "UTF-8")
message(sum(cc$coincide), " de ", nrow(cc), " cifras coinciden.")
if (!all(cc$coincide)) {
  print(cc[!cc$coincide, c("clave", "valor_referencia", "valor_r", "diferencia")], row.names = FALSE)
  stop("Hay cifras que no concuerdan con las del artículo.")
}
message("Listo.")
