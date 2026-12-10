# Manifiesto de los archivos originales (datos/crudo/fuentes.csv): cada archivo con su url, su fecha de captura y su
# sha256. Sirve para comprobar que los archivos con que se corre el análisis son los que se bajaron del SIGEP.

#' sha256 de un archivo.
sha256_archivo <- function(ruta) digest::digest(file = ruta, algo = "sha256")

#' Lee el manifiesto de la carpeta de crudos.
leer_manifiesto <- function(crudo = "datos/crudo") {
  utils::read.csv(file.path(crudo, "fuentes.csv"), colClasses = "character", encoding = "UTF-8")
}

#' Verifica el sha256 de cada archivo del manifiesto.
#' @return El manifiesto con `existe`, `sha256_actual` y `ok` (el archivo existe y su sha256 es el anotado).
verificar_manifiesto <- function(crudo = "datos/crudo") {
  m <- leer_manifiesto(crudo)
  ruta <- file.path(crudo, m$archivo)
  m$existe <- file.exists(ruta)
  m$sha256_actual <- NA_character_
  m$sha256_actual[m$existe] <- vapply(ruta[m$existe], sha256_archivo, character(1), USE.NAMES = FALSE)
  m$ok <- m$existe & !is.na(m$sha256_actual) & m$sha256_actual == m$sha256
  m
}
