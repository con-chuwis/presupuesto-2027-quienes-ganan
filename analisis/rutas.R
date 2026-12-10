# Rutas del análisis, relativas a la raíz del repositorio (los scripts se corren desde ahí).
CRUDO <- "datos/crudo"
PROCESADO <- "datos/procesado"
stopifnot(dir.exists(file.path(CRUDO, "sigep_pge2027")))
# Ejecución 2016-2025 (Presupuesto Abierto): presupuestado, vigente y devengado por año, nivel y grupo de gasto. Es un
# resultado ya calculado sobre la base de Presupuesto Abierto (ver el README, "Datos que no se regeneran aquí").
EJECUCION_HISTORIA <- "datos/historia/ejecucion.json"
