# Cifras del artículo, cada una con su clave y su cálculo. Lee las salidas de los pasos 01 a 08.
# Uso, desde la raíz del repositorio: Rscript analisis/cifras.R  → salida/cifras.json

# --- Registro de cifras: cada `cifra(clave, valor, unidad)` queda en el JSON con la línea de este script que la calcula -
.cifras <- new.env()
.cifras$claves <- character()
.cifras$datos <- list()

.cifras_script <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  f <- sub("^--file=", "", args[grepl("^--file=", args)])
  if (length(f)) return(normalizePath(f[1L], mustWork = FALSE))
  for (fr in rev(sys.frames())) if (!is.null(fr$ofile)) return(normalizePath(fr$ofile, mustWork = FALSE))   # source()
  NULL
}

.cifras_linea <- function(clave, srcref) {
  if (!is.null(srcref)) return(as.integer(srcref[1L]))
  ruta <- .cifras_script()
  if (is.null(ruta) || !file.exists(ruta)) return(NULL)
  lineas <- readLines(ruta, warn = FALSE, encoding = "UTF-8")
  buscar <- c(paste0('cifra("', clave, '"'), paste0("cifra('", clave, "'"))
  for (i in seq_along(lineas)) {
    if (grepl("^\\s*#", lineas[i])) next
    if (any(vapply(buscar, grepl, logical(1), x = lineas[i], fixed = TRUE))) return(i)
  }
  NULL
}

cifra <- function(clave, valor, unidad = NULL, nota = NULL) {
  if (!is.character(clave) || length(clave) != 1L) stop("cifra(): la clave es un texto, p. ej. \"entel.caja.2025\".")
  if (!is.numeric(valor) || length(valor) != 1L) stop("cifra(", clave, "): el valor es un solo número.")
  if (!clave %in% .cifras$claves) .cifras$claves <- c(.cifras$claves, clave)
  .cifras$datos[[clave]] <- list(valor = valor, unidad = unidad, linea = .cifras_linea(clave, attr(sys.call(), "srcref")), nota = nota)
  invisible(valor)
}

.sha256_archivo <- function(ruta) {
  if (requireNamespace("digest", quietly = TRUE)) return(digest::digest(file = ruta, algo = "sha256"))
  if (requireNamespace("openssl", quietly = TRUE)) return(as.character(openssl::sha256(file(ruta, "rb"))))
  for (prog in c("shasum", "sha256sum")) {
    if (nzchar(Sys.which(prog))) {
      args <- if (prog == "shasum") c("-a", "256", ruta) else ruta
      return(strsplit(system2(prog, args, stdout = TRUE), " ", fixed = TRUE)[[1L]][1L])
    }
  }
  stop("No hay cómo calcular sha256: instala el paquete `digest` (install.packages(\"digest\")).")
}

.ruta_relativa <- function(ruta, base) {
  p <- strsplit(normalizePath(ruta, mustWork = FALSE), "/", fixed = TRUE)[[1L]]
  b <- strsplit(normalizePath(base, mustWork = FALSE), "/", fixed = TRUE)[[1L]]
  n <- 0L
  while (n < length(p) && n < length(b) && p[n + 1L] == b[n + 1L]) n <- n + 1L
  paste(c(rep("..", length(b) - n), p[seq_len(length(p) - n) + n]), collapse = "/")
}

.json_texto <- function(x) {
  x <- gsub("\\", "\\\\", x, fixed = TRUE)
  x <- gsub("\"", "\\\"", x, fixed = TRUE)
  x <- gsub("\n", "\\n", x, fixed = TRUE)
  x <- gsub("\r", "\\r", x, fixed = TRUE)
  x <- gsub("\t", "\\t", x, fixed = TRUE)
  paste0("\"", enc2utf8(x), "\"")
}

.json_valor <- function(x) {
  if (is.null(x) || length(x) == 0L || is.na(x)) return("null")
  if (is.numeric(x)) return(if (is.finite(x)) sprintf("%.15g", x) else "null")
  .json_texto(as.character(x))
}

guardar_cifras <- function(ruta, entradas = character(), script = NULL) {
  ruta <- normalizePath(ruta, mustWork = FALSE)
  pieza <- dirname(dirname(ruta))   # la carpeta de la pieza, la que contiene analisis/
  if (is.null(script)) script <- .cifras_script()
  entradas <- as.character(entradas)
  ent <- vapply(entradas, function(e) {
    sprintf("    {\"ruta\": %s, \"sha256\": %s}", .json_texto(.ruta_relativa(e, pieza)), .json_texto(.sha256_archivo(e)))
  }, character(1), USE.NAMES = FALSE)
  cif <- vapply(.cifras$claves, function(k) {
    d <- .cifras$datos[[k]]
    sprintf("    %s: {\"valor\": %s, \"unidad\": %s, \"linea\": %s, \"nota\": %s}", .json_texto(k),
            .json_valor(d$valor), .json_valor(d$unidad), .json_valor(d$linea), .json_valor(d$nota))
  }, character(1), USE.NAMES = FALSE)
  bloque <- function(filas, abre, cierra) if (length(filas)) paste0(abre, "\n", paste(filas, collapse = ",\n"), "\n  ", cierra) else paste0(abre, cierra)
  texto <- paste0("{\n  \"version\": 1,\n  \"script\": ", if (is.null(script)) "null" else .json_texto(.ruta_relativa(script, pieza)),
                  ",\n  \"entradas\": ", bloque(ent, "[", "]"), ",\n  \"cifras\": ", bloque(cif, "{", "}"), "\n}\n")
  writeLines(texto, ruta, useBytes = TRUE, sep = "")
  invisible(ruta)
}

# --- Cifras -----------------------------------------------------------------------------------------------------------
suppressPackageStartupMessages({ library(dplyr); library(readr) })
source("analisis/rutas.R"); source("analisis/supuestos.R")
M <- 1e6
RES <- file.path(PROCESADO, "resultados")
real <- function(a, b) 100 * (b / DEFLACTOR_2027 / a - 1)    # variación real 2026 → 2027, en %
nom <- function(a, b) 100 * (b / a - 1)

eco <- read_csv(file.path(PROCESADO, "entidad_anio.csv"), show_col_types = FALSE) |> filter(!excluida)
cuentas <- read_csv(file.path(PROCESADO, "flujos_cuentas.csv.gz"), show_col_types = FALSE)
fun <- read_csv(file.path(PROCESADO, "gasto_funcional.csv"), show_col_types = FALSE)
ent <- read_csv(file.path(RES, "entidades.csv"), show_col_types = FALSE)
s <- function(d, col, a) sum(d[[col]][d$anio == a]) / M
cta <- function(cod, cuenta, a) sum(cuentas$importe[cuentas$codigo %in% cod & cuentas$cuenta == cuenta & cuentas$anio == a]) / M

# Total consolidado
t26 <- s(eco, "gasto", 2026); t27 <- s(eco, "gasto", 2027)
cifra("total.2026", t26, "MBs", "Gasto consolidado 2026 (PGE inicial), sin instituciones financieras")
cifra("total.2027", t27, "MBs", "Gasto consolidado 2027 (proyecto)")
cifra("total.var_nominal", nom(t26, t27), "%"); cifra("total.var_real", real(t26, t27), "%")

# YPFB, Tesoro y el resto del Estado
y <- filter(eco, codigo == 513); tg <- filter(eco, codigo == 99); r <- filter(eco, !codigo %in% c(99, 513))
cifra("ypfb.2026", s(y, "gasto", 2026), "MBs"); cifra("ypfb.2027", s(y, "gasto", 2027), "MBs")
cifra("ypfb.var_real", real(s(y, "gasto", 2026), s(y, "gasto", 2027)), "%")
cifra("ypfb.bys.2026", s(y, "bienes_servicios", 2026), "MBs", "Bienes y servicios de YPFB: sobre todo combustible importado")
cifra("ypfb.bys.2027", s(y, "bienes_servicios", 2027), "MBs")
cifra("ypfb.transferencias.2026", cta(513, "1.1.9.2", 2026), "MBs", "Transferencias corrientes que recibe YPFB del sector público")
cifra("ypfb.transferencias.2027", cta(513, "1.1.9.2", 2027), "MBs")
cifra("ypfb.ventas.2026", cta(513, "1.1.1.1.1", 2026), "MBs", "Venta de bienes de YPFB"); cifra("ypfb.ventas.2027", cta(513, "1.1.1.1.1", 2027), "MBs")
cifra("tgn.2026", s(tg, "gasto", 2026), "MBs"); cifra("tgn.2027", s(tg, "gasto", 2027), "MBs")
cifra("tgn.var_real", real(s(tg, "gasto", 2026), s(tg, "gasto", 2027)), "%")
prev <- fun |> filter(categoria == "Previsiones del TGN sin destino publicado")
cifra("tgn.previsiones.2026", s(prev, "monto", 2026), "MBs"); cifra("tgn.previsiones.2027", s(prev, "monto", 2027), "MBs")
cifra("tgn.previsiones.pct_2027", 100 * s(prev, "monto", 2027) / t27, "%", "Peso de las previsiones en el gasto consolidado 2027")
cifra("tgn.otros_gastos.2026", s(tg, "otros_corrientes", 2026), "MBs"); cifra("tgn.otros_gastos.2027", s(tg, "otros_corrientes", 2027), "MBs")
cifra("tgn.sueldos.2027", s(tg, "remuneraciones", 2027), "MBs", "Sueldos presupuestados en el TGN, sin entidad (reserva)")
cifra("tgn.sueldos.2026", s(tg, "remuneraciones", 2026), "MBs")
cifra("tgn.intereses.2026", s(tg, "intereses", 2026), "MBs", "Intereses que paga el TGN (el resto, otras entidades)")
cifra("tgn.intereses.2027", s(tg, "intereses", 2027), "MBs")
r26 <- s(r, "gasto", 2026); r27 <- s(r, "gasto", 2027)
cifra("resto.con_reserva.var_nominal", nom(r26, r27 + s(prev, "monto", 2027) - s(prev, "monto", 2026)), "%",
      "El resto del Estado si recibiera todo lo que crecen las previsiones del TGN")
cifra("resto.2026", r26, "MBs", "Todo el Estado menos YPFB y el TGN"); cifra("resto.2027", r27, "MBs")
cifra("resto.var_nominal", nom(r26, r27), "%"); cifra("resto.var_real", real(r26, r27), "%")
cifra("resto.dif_real", r27 / DEFLACTOR_2027 - r26, "MBs", "Diferencia en bolivianos de 2026")
cifra("resto.caida_nominal", -nom(r26, r27), "%", "La caída nominal del resto del Estado, en positivo (el artículo dice 'X % menos en bolivianos')")
cifra("resto.caida_real", -real(r26, r27), "%", "La caída real del resto del Estado, en positivo (el artículo dice 'la caída es de')")
cifra("resto.perdida_real", r26 - r27 / DEFLACTOR_2027, "MBs", "Lo que pierde el resto del Estado, en bolivianos de 2026, en positivo")
cifra("aumento.ypfb_tgn.pct", 100 * ((s(y, "gasto", 2027) + s(tg, "gasto", 2027)) - (s(y, "gasto", 2026) + s(tg, "gasto", 2026))) / (t27 - t26), "%",
      "Parte del aumento nominal del gasto que se llevan YPFB y el TGN")

# Todo el Estado, políticas económicas (con YPFB y el TGN)
de <- filter(fun, categoria == "Políticas económicas")
cifra("todo.economica.var_real", real(s(de, "monto", 2026), s(de, "monto", 2027)), "%", "Con YPFB y el TGN")
cifra("todo.economica.var_nominal", nom(s(de, "monto", 2026), s(de, "monto", 2027)), "%", "Con YPFB y el TGN")

# Resto del Estado por categoría funcional (asignado con la estructura 2025)
fr <- fun |> filter(!codigo %in% c(99, 513))
for (k in list(c("social", "Políticas sociales"), c("economica", "Políticas económicas"), c("administracion", "Administración del Estado"),
               c("orden", "Orden, seguridad y justicia"), c("ambiente", "Medio ambiente y bienes colectivos"))) {
  d <- filter(fr, categoria == k[2])
  cifra(paste0("resto.", k[1], ".2026"), s(d, "monto", 2026), "MBs"); cifra(paste0("resto.", k[1], ".2027"), s(d, "monto", 2027), "MBs")
  cifra(paste0("resto.", k[1], ".var_real"), real(s(d, "monto", 2026), s(d, "monto", 2027)), "%")
  cifra(paste0("resto.", k[1], ".var_nominal"), nom(s(d, "monto", 2026), s(d, "monto", 2027)), "%")
}
for (k in list(c("salud", 7), c("educacion", 9), c("proteccion", 10))) {
  d <- filter(fr, finalidad == as.integer(k[2]))
  cifra(paste0("resto.", k[1], ".var_real"), real(s(d, "monto", 2026), s(d, "monto", 2027)), "%")
  cifra(paste0("resto.", k[1], ".var_nominal"), nom(s(d, "monto", 2026), s(d, "monto", 2027)), "%")
}
fs <- function(f) { d <- filter(fr, finalidad == f); -real(s(d, "monto", 2026), s(d, "monto", 2027)) }
cifra("resto.salud.caida_real", fs(7), "%", "Caída real de salud (finalidad 07), en positivo")
cifra("resto.educacion.caida_real", fs(9), "%", "Caída real de educación (finalidad 09), en positivo")

# Rubros (todo el Estado)
cifra("obras.2026", s(eco, "fbkf", 2026), "MBs", "Formación bruta de capital fijo: construcciones, maquinaria y equipo, estudios")
cifra("obras.2027", s(eco, "fbkf", 2027), "MBs"); cifra("obras.var_real", real(s(eco, "fbkf", 2026), s(eco, "fbkf", 2027)), "%")
cifra("obras.var_nominal", nom(s(eco, "fbkf", 2026), s(eco, "fbkf", 2027)), "%")
cifra("construcciones.2026", cta(eco$codigo, "2.2.1.1.5", 2026) , "MBs"); cifra("construcciones.2027", cta(eco$codigo, "2.2.1.1.5", 2027), "MBs")
cifra("sueldos.2026", s(eco, "remuneraciones", 2026), "MBs"); cifra("sueldos.2027", s(eco, "remuneraciones", 2027), "MBs")
cifra("sueldos.var_nominal", nom(s(eco, "remuneraciones", 2026), s(eco, "remuneraciones", 2027)), "%")
cifra("sueldos.var_real", real(s(eco, "remuneraciones", 2026), s(eco, "remuneraciones", 2027)), "%")
cifra("intereses.2026", s(eco, "intereses", 2026), "MBs"); cifra("intereses.2027", s(eco, "intereses", 2027), "MBs")
cifra("intereses_externos.usd.2026", s(eco, "intereses_externos", 2026) / TIPO_CAMBIO[["2026"]], "MUSD")
cifra("intereses_externos.usd.2027", s(eco, "intereses_externos", 2027) / TIPO_CAMBIO[["2027"]], "MUSD")
cifra("intereses_externos.2026", s(eco, "intereses_externos", 2026), "MBs"); cifra("intereses_externos.2027", s(eco, "intereses_externos", 2027), "MBs")
cifra("corriente.pct_2027", 100 * s(eco, "gasto_corriente", 2027) / t27, "%")

# Empresas públicas: lo que reciben de otras entidades públicas (transferencias corrientes y de capital)
emp <- eco$codigo[grepl("^EMP", eco$nivel)]
te <- function(a) cta(emp, "1.1.9.2", a) + cta(emp, "2.1.3.2", a)
cifra("empresas.transferencias.2026", te(2026), "MBs"); cifra("empresas.transferencias.2027", te(2027), "MBs")
cifra("empresas.transferencias.pct", 100 * te(2027) / te(2026), "%", "Lo que reciben en 2027 como % de lo de 2026 (nominal)")

# Entidades
e <- function(cod, clave, nota = NULL) {
  x <- filter(ent, codigo == cod)
  cifra(paste0(clave, ".2026"), x$m2026, "MBs", nota); cifra(paste0(clave, ".2027"), x$m2027, "MBs")
  cifra(paste0(clave, ".var_real"), x$var_real, "%"); cifra(paste0(clave, ".dif_real"), x$dif_real, "MBs")
  cifra(paste0(clave, ".var_nominal"), x$var_nominal, "%")
  cifra(paste0(clave, ".caida_nominal"), -x$var_nominal, "%", "La variación nominal en positivo (el artículo dice 'X % menos')")
}
e(572, "emapa"); e(132, "sedem"); e(517, "comibol"); e(573, "mutun"); e(599, "eba"); e(291, "abc")
e(41, "produccion", "Ministerio de Desarrollo Productivo, Rural y Agua con los que absorbe (Desarrollo Rural y Tierras, Medio Ambiente y Agua)")
e(46, "minsalud"); e(417, "cns"); e(20, "defensa"); e(290, "sin")
e(578, "boa"); e(520, "vinto"); e(81, "obras_publicas"); e(10, "cancilleria"); e(595, "gestora"); e(287, "fps"); e(597, "ylb")
e(1201, "gam_la_paz"); e(1701, "gam_santa_cruz")
# Inversión (formación bruta de capital fijo) del sector de obras públicas: el ministerio sube, pero la ABC, que
# depende de él y construye las carreteras, cae más. Ministerio (81) + ABC (291) + Agencia Estatal de Vivienda (342).
sop <- filter(eco, codigo %in% c(81, 291, 342))
cifra("abc.inversion.2026", s(filter(eco, codigo == 291), "fbkf", 2026), "MBs", "Formación bruta de capital fijo de la ABC")
cifra("abc.inversion.2027", s(filter(eco, codigo == 291), "fbkf", 2027), "MBs")
cifra("abc.inversion.perdida", s(filter(eco, codigo == 291), "fbkf", 2026) - s(filter(eco, codigo == 291), "fbkf", 2027), "MBs",
      "Lo que pierde de inversión la ABC, nominal, en positivo")
cifra("obras_publicas.inversion.2026", s(filter(eco, codigo == 81), "fbkf", 2026), "MBs")
cifra("obras_publicas.inversion.2027", s(filter(eco, codigo == 81), "fbkf", 2027), "MBs")
cifra("sector_obras.inversion.2026", s(sop, "fbkf", 2026), "MBs", "Ministerio de Obras Públicas + ABC + Agencia Estatal de Vivienda")
cifra("sector_obras.inversion.2027", s(sop, "fbkf", 2027), "MBs")
cifra("sector_obras.inversion.caida_nominal", -nom(s(sop, "fbkf", 2026), s(sop, "fbkf", 2027)), "%", "En positivo (el artículo dice 'invierten X % menos bolivianos')")
cifra("sector_obras.inversion.caida_real", -real(s(sop, "fbkf", 2026), s(sop, "fbkf", 2027)), "%", "Caída real, en positivo (el artículo dice 'invierten X % menos')")
cifra("gestora.transferencias.2027", cta(595, "1.2.7.1", 2027), "MBs", "Transferencias al sector privado de la Gestora en 2027 (nuevas)")

# Municipios: el dinero para obras que reciben de otras entidades públicas (transferencias de capital, cuenta de recursos
# 2.1.3.2) y quién lo enviaba (cuenta de gasto de transferencias de capital al sector público). analisis/08_municipios.R.
mu <- read_csv(file.path(RES, "municipios.csv"), show_col_types = FALSE) |> filter(!is.na(cod_ine), g2026 > 0)
cifra("municipios.n", nrow(mu), "n", "Gobiernos municipales y autonomías indígenas con gasto en los dos años")
cifra("municipios.tc.con_2026", sum(mu$tc2026 > 0), "n", "Municipios que recibían transferencias de capital en 2026")
cifra("municipios.tc.2026", sum(mu$tc2026) / M, "MBs"); cifra("municipios.tc.2027", sum(mu$tc2027) / M, "MBs")
tcp <- function(cod, a) s(filter(eco, codigo %in% cod), "transf_capital_publico", a)
cifra("presidencia.tc.2026", tcp(25, 2026), "MBs", "Transferencias de capital del Ministerio de la Presidencia a otras entidades públicas")
cifra("presidencia.tc.2027", tcp(25, 2027), "MBs")
cifra("planificacion.tc.2026", tcp(66, 2026), "MBs"); cifra("planificacion.tc.2027", tcp(66, 2027), "MBs")
cifra("agua.tc.2026", tcp(86, 2026), "MBs", "Ministerio de Medio Ambiente y Agua")
cifra("agua.tc.2027", tcp(41, 2027), "MBs", "El ministerio productivo, que lo absorbe")
tramo <- function(d, clave) {
  cifra(paste0(clave, ".n"), nrow(d), "n"); cifra(paste0(clave, ".pierden"), sum(d$var_real < 0), "n")
  cifra(paste0(clave, ".mediana_real"), 100 * median(d$var_real), "%")
  cifra(paste0(clave, ".mediana_caida_real"), -100 * median(d$var_real), "%", "En positivo (el artículo dice 'caída mediana de')")
}
tramo(filter(mu, dependencia_capital >= 0.25), "municipios.dep25")
tramo(filter(mu, tc2026 == 0), "municipios.dep0")

# Las tres situaciones frente a la inflación esperada, entidad por entidad, sin YPFB ni el Tesoro: recibe menos
# bolivianos que en 2026; recibe más, pero sube menos que la inflación; sube más que la inflación.
sit <- filter(ent, !grupo %in% c("YPFB", "Tesoro General de la Nación (deuda, rentas y previsiones)"), m2026 > 0, m2027 > 0)
cifra("situacion.entidades", nrow(sit), "n", "Entidades con presupuesto en los dos años, sin YPFB ni el Tesoro")
cifra("situacion.menos_bolivianos", sum(sit$var_nominal < 0), "n")
cifra("situacion.bajo_inflacion", sum(sit$var_nominal >= 0 & sit$var_real < 0), "n")
cifra("situacion.sobre_inflacion", sum(sit$var_real >= 0), "n")

# Grupos institucionales (medidos)
g <- read_csv(file.path(RES, "tipo_grupo.csv"), show_col_types = FALSE) |> group_by(grupo) |> summarise(a = sum(m2026), b = sum(m2027))
gg <- function(nombre, clave) { x <- filter(g, grupo == nombre); cifra(paste0(clave, ".var_real"), real(x$a, x$b), "%"); cifra(paste0(clave, ".var_nominal"), nom(x$a, x$b), "%"); cifra(paste0(clave, ".caida_real"), -real(x$a, x$b), "%", "La caída real, en positivo (el artículo dice 'pierden')"); cifra(paste0(clave, ".2027"), x$b, "MBs"); cifra(paste0(clave, ".2026"), x$a, "MBs") }
gg("Gobernaciones", "gobernaciones"); gg("Municipios y autonomías indígenas y regional", "municipios")
gg("Universidades públicas", "universidades"); gg("Seguridad social (cajas de salud)", "cajas")
gg("Nivel central: ministerios, órganos y control", "ministerios"); gg("Nivel central: entidades descentralizadas", "descentralizadas")
gg("Otras empresas públicas", "otras_empresas")
# Peso de cada grupo en el gasto consolidado total (no depende de la inflación)
peso <- function(nombre, clave) { x <- filter(g, grupo == nombre); cifra(paste0(clave, ".peso_2026"), 100 * x$a / sum(g$a), "%"); cifra(paste0(clave, ".peso_2027"), 100 * x$b / sum(g$b), "%") }
peso("YPFB", "ypfb"); peso("Tesoro General de la Nación (deuda, rentas y previsiones)", "tgn")
peso("Nivel central: entidades descentralizadas", "descentralizadas"); peso("Nivel central: ministerios, órganos y control", "ministerios")

# Territorios: lo que reciben gobernaciones y municipios (transferencias públicas + regalías) frente a lo que gastan
terr <- eco$codigo[eco$nivel %in% c("GAD", "GAM", "GAIOC", "GAR")]
rec <- function(a) cta(terr, "1.1.9.2", a) + cta(terr, "2.1.3.2", a) + cta(terr, "1.1.4", a)
cifra("territorios.recursos.var_nominal", nom(rec(2026), rec(2027)), "%", "Transferencias del sector público y regalías de gobernaciones y municipios")
cifra("territorios.regalias.2026", cta(terr, "1.1.4", 2026), "MBs"); cifra("territorios.regalias.2027", cta(terr, "1.1.4", 2027), "MBs")
cifra("territorios.activos_financieros.2026", cta(terr, "3.2.1", 2026), "MBs", "Incremento de la inversión financiera (disponibilidades y otros activos): recursos que no se programan como gasto")
cifra("territorios.activos_financieros.2027", cta(terr, "3.2.1", 2027), "MBs")
gam <- eco$codigo[eco$nivel %in% c("GAM", "GAIOC", "GAR")]
cifra("municipios.inversion.2026", cta(gam, "2.2.1.1", 2026), "MBs", "Formación bruta de capital fijo de municipios y autonomías")
cifra("municipios.inversion.2027", cta(gam, "2.2.1.1", 2027), "MBs")
cifra("municipios.inversion.var_nominal", nom(cta(gam, "2.2.1.1", 2026), cta(gam, "2.2.1.1", 2027)), "%")
cifra("municipios.inversion.var_real", real(cta(gam, "2.2.1.1", 2026), cta(gam, "2.2.1.1", 2027)), "%")
cifra("municipios.corriente.var_nominal", nom(cta(gam, "B", 2026), cta(gam, "B", 2027)), "%")
gt <- filter(eco, codigo %in% terr)
cifra("territorios.gasto.var_nominal", nom(s(gt, "gasto", 2026), s(gt, "gasto", 2027)), "%")
dep <- read_csv(file.path(RES, "departamentos.csv"), show_col_types = FALSE) |> filter(!is.na(departamento))
for (i in seq_len(nrow(dep))) {
  k <- tolower(chartr("áéíóú ", "aeiou_", dep$departamento[i]))
  cifra(paste0("dep.", k, ".pc_var_real"), real(dep$pc2026[i], dep$pc2027[i]), "%", "Gasto por habitante de gobernación, municipios y universidad")
}

# El total que se difundió (Bs 411.244 M): gastos + usos de fondos (amortizaciones, activos financieros) de todas las entidades
todo <- function(a) sum(cuentas$importe[cuentas$anio == a & cuentas$cuenta %in% c("B", "E", "J")]) / M
cifra("agregado_con_financiamiento.2027", todo(2027), "MBs", "Suma sin consolidar de gastos y usos de fondos de todas las entidades, financieras incluidas")
cifra("amortizaciones.2027", sum(cuentas$importe[cuentas$anio == 2027 & cuentas$cuenta == "3.2.2"]) / M, "MBs")

# Validación y contexto
c2 <- read_csv(file.path(RES, "validacion_cuadro2.csv"), show_col_types = FALSE)
av <- read_csv(file.path(PROCESADO, "aprobado_vigente_2026.csv"), show_col_types = FALSE)
cifra("validacion.cuadro2.coinciden", sum(abs(c2$dif) < 0.1), "n"); cifra("validacion.cuadro2.total", nrow(c2), "n")
cifra("entidades.2026", n_distinct(cuentas$codigo[cuentas$anio == 2026]), "n"); cifra("entidades.2027", n_distinct(cuentas$codigo[cuentas$anio == 2027]), "n")
cifra("reformulado.var", nom(sum(av$aprobado_2026), sum(av$vigente_2026)), "%", "Vigente al 30-09-2026 frente al aprobado (agregado, todas las entidades)")
# El vigente por nivel: gobernaciones y municipios suman cada año los saldos de caja del anterior.
niv <- read_csv(file.path(PROCESADO, "entidades.csv"), show_col_types = FALSE) |> select(codigo, nivel)
avn <- av |> left_join(niv, by = "codigo")
vg <- function(n) { d <- filter(avn, nivel %in% n); nom(sum(d$aprobado_2026), sum(d$vigente_2026)) }
cifra("reformulado.gobernaciones.var", vg("GAD"), "%", "Vigente al 30-09-2026 frente al aprobado, gobernaciones")
cifra("reformulado.municipios.var", vg(c("GAM", "GAIOC")), "%", "Vigente al 30-09-2026 frente al aprobado, municipios y autonomías indígenas")

# Historia (Presupuesto Abierto 2016-2025, datos/historia/ejecucion.json): ejecución de la inversión y vigente frente
# al inicial. La inversión ahí es el gasto de las aperturas de proyecto (no la formación bruta de capital fijo).
ejec <- jsonlite::fromJSON(EJECUCION_HISTORIA)
tot <- ejec |> filter(nivel == "total", anio >= 2016, anio <= 2025)
inv <- filter(tot, grupo == "inversion_proyectos")
cifra("historia.inversion.ejecutada_pct", 100 * sum(inv$ejecutado_mbs) / sum(inv$presupuestado_mbs), "%",
      "Inversión en proyectos devengada como % de la aprobada, 2016-2025")
cifra("historia.inversion.ejecutada_pct_2025", with(filter(inv, anio == 2025), 100 * ejecutado_mbs / presupuestado_mbs), "%",
      "Inversión en proyectos devengada como % de la aprobada, 2025")
tg_ <- filter(tot, grupo == "total")
cifra("historia.vigente_sobre_inicial", 100 * (mean(tg_$vigente_mbs / tg_$presupuestado_mbs) - 1), "%",
      "Cuánto supera en promedio el presupuesto vigente al aprobado, 2016-2025 (agregado)")
cifra("validacion.cuadro2.ministerios", n_distinct(c2$codigo), "n")
tot <- read_csv(file.path(RES, "totales.csv"), show_col_types = FALSE)
cifra("validacion.consolidado.dif_2026", -tot$diferencia_pct[tot$anio == 2026], "%", "Cuánto menor es nuestro consolidado que el oficial")
cifra("validacion.consolidado.dif_2027", -tot$diferencia_pct[tot$anio == 2027], "%")
cifra("oficial.consolidado.2027", tot$oficial[tot$anio == 2027], "MBs", "Gasto consolidado oficial 2027 (flujo financiero del sector público)")
# 2026 de cada entidad (gastos + usos de fondos) frente al "Ppto. Aprobado" del reporte de ejecución del SIGEP
bej <- cuentas |> filter(anio == 2026, cuenta %in% c("B", "E", "J")) |> summarise(bej = sum(importe), .by = codigo)
cruce <- inner_join(av, bej, by = "codigo") |> mutate(dif = bej - aprobado_2026, pct = 100 * abs(dif) / aprobado_2026)
cifra("validacion.aprobado.cruzadas", nrow(cruce), "n"); cifra("validacion.aprobado.coinciden", sum(abs(cruce$dif) < 1), "n")
cifra("validacion.aprobado.difieren", sum(abs(cruce$dif) >= 1), "n")
cifra("validacion.aprobado.max_pct", max(cruce$pct[abs(cruce$dif) >= 1]), "%", "Mayor diferencia entre las que no coinciden al boliviano")
cifra("inflacion.2027", INFLACION_2027, "%")
cifra("deflactor.2027", DEFLACTOR_2027, "")
# Sensibilidad: el cambio real con la inflación de promedio anual que proyecta el FMI para 2027 (supuestos.R).
cifra("inflacion.fmi_fin_2027", INFLACION_2027, "%", "Inflación a fin de 2027 del FMI (la misma del proyecto)")
cifra("inflacion.fmi_promedio_2027", INFLACION_2027_PROMEDIO_FMI, "%", "Inflación de promedio anual 2027 del FMI")
real_fmi <- function(a, b) 100 * (b / (1 + INFLACION_2027_PROMEDIO_FMI / 100) / a - 1)
cifra("sensibilidad.total.var_real", real_fmi(t26, t27), "%", "Total, con la inflación promedio del FMI")
cifra("sensibilidad.resto.caida_real", -real_fmi(r26, r27), "%", "Resto del Estado, caída con la inflación promedio del FMI, en positivo")
cifra("sensibilidad.obras.caida_real", -real_fmi(s(eco, "fbkf", 2026), s(eco, "fbkf", 2027)), "%", "Inversión, caída con la inflación promedio del FMI, en positivo")
xg <- filter(g, grupo == "Gobernaciones")
cifra("sensibilidad.gobernaciones.var_real", real_fmi(xg$a, xg$b), "%", "Gobernaciones, con la inflación promedio del FMI")
# Caídas que el texto escribe en positivo ("54,1 % menos"): la misma variación, con el signo cambiado
caida <- function(desde, clave) cifra(clave, -.cifras$datos[[desde]]$valor, "%", paste0("-", desde, ", en positivo"))
caida("produccion.var_real", "produccion.caida_real"); caida("obras.var_nominal", "obras.caida_nominal")
caida("obras.var_real", "obras.caida_real"); caida("municipios.inversion.var_real", "municipios.inversion.caida_real")
caida("resto.economica.var_real", "resto.economica.caida_real"); caida("resto.social.var_real", "resto.social.caida_real")
caida("resto.economica.var_nominal", "resto.economica.caida_nominal"); caida("sensibilidad.total.var_real", "sensibilidad.total.caida_real")
cifra("tipo_cambio.2026", TIPO_CAMBIO[["2026"]], "Bs/USD"); cifra("tipo_cambio.2027", TIPO_CAMBIO[["2027"]], "Bs/USD")

# Lo que hay detrás de quién gana y quién pierde.
# YPFB en dólares, con el tipo de cambio de cada presupuesto: su aumento en bolivianos es el dólar más caro.
cifra("ypfb.usd.2026", s(y, "gasto", 2026) / TIPO_CAMBIO[["2026"]], "MUSD", "Gasto consolidado de YPFB en dólares (6,96)")
cifra("ypfb.usd.2027", s(y, "gasto", 2027) / TIPO_CAMBIO[["2027"]], "MUSD", "Gasto consolidado de YPFB en dólares (12,02)")
cifra("ypfb.usd.caida", -nom(s(y, "gasto", 2026) / TIPO_CAMBIO[["2026"]], s(y, "gasto", 2027) / TIPO_CAMBIO[["2027"]]), "%",
      "Caída del presupuesto de YPFB en dólares, en positivo")
# Empresas que caen: lo que esperan vender (ingresos de operación, 1.1.1) y lo que el Estado les da (transferencias
# corrientes 1.1.9.2 y aportes de capital 3.1.3, cuentas de recursos).
cifra("emapa.ventas.2026", cta(572, "1.1.1", 2026), "MBs", "Ingresos de operación de EMAPA"); cifra("emapa.ventas.2027", cta(572, "1.1.1", 2027), "MBs")
cifra("mutun.ventas.2026", cta(573, "1.1.1", 2026), "MBs", "Ingresos de operación del Mutún"); cifra("mutun.ventas.2027", cta(573, "1.1.1", 2027), "MBs")
cifra("emapa.transferencias.2026", cta(572, "1.1.9.2", 2026), "MBs", "Transferencias corrientes que recibe EMAPA del sector público")
cifra("emapa.transferencias.2027", cta(572, "1.1.9.2", 2027), "MBs")
cifra("sedem.aportes_capital.2026", cta(132, "3.1.3", 2026), "MBs", "Aportes de capital que recibe SEDEM"); cifra("sedem.aportes_capital.2027", cta(132, "3.1.3", 2027), "MBs")
# Revisión incremental (2026-12-10): COMIBOL vende casi lo mismo, pero gasta menos y guarda; EBA recibe menos aportes.
cifra("comibol.ventas.2026", cta(517, "1.1.1", 2026), "MBs", "Ingresos de operación de COMIBOL"); cifra("comibol.ventas.2027", cta(517, "1.1.1", 2027), "MBs")
cifra("comibol.activos_financieros.2027", cta(517, "3.2.1.4", 2027), "MBs", "Lo que COMIBOL presupuesta guardar en activos financieros (3.2.1.4)")
cifra("comibol.activos_financieros.2026", cta(517, "3.2.1.4", 2026), "MBs")
cifra("eba.aportes_capital.2026", cta(599, "3.1.3", 2026), "MBs", "Aportes de capital que recibe EBA"); cifra("eba.aportes_capital.2027", cta(599, "3.1.3", 2027), "MBs")
# La Gestora: en 2027 recibe de otras entidades públicas el bono PEPE II y lo paga a personas.
cifra("gestora.recibe.2027", cta(595, "1.1.9.2", 2027) + cta(595, "2.1.3.2", 2027), "MBs", "Transferencias que recibe la Gestora del sector público en 2027 (bono PEPE II)")
fp <- filter(fr, finalidad == 10L); fpg <- filter(fp, codigo != 595)
cifra("resto.proteccion.sin_gestora.var_nominal", nom(s(fpg, "monto", 2026), s(fpg, "monto", 2027)), "%", "Protección social sin YPFB, el TGN ni la Gestora")
cifra("resto.proteccion.gestora.pct_aumento", 100 * (s(filter(fp, codigo == 595), "monto", 2027) - s(filter(fp, codigo == 595), "monto", 2026)) /
        (s(fp, "monto", 2027) - s(fp, "monto", 2026)), "%", "Parte del aumento de la protección social que es de la Gestora")
# El vigente de 2026 (con el reformulado de la Ley 1755) frente al aprobado, agregado de la entidad
vr <- function(cod) { x <- filter(av, codigo == cod); x$vigente_2026 / x$aprobado_2026 }
cifra("obras_publicas.vigente_veces", vr(81), "veces", "Vigente 2026 al 30-09 / aprobado, Ministerio de Obras Públicas (agregado)")
cifra("gestora.vigente_veces", vr(595), "veces", "Vigente 2026 al 30-09 / aprobado, Gestora (agregado)")
# Gobernaciones: sus regalías (se liquidan en dólares) y las que crecen menos que la inflación
gad <- eco$codigo[eco$nivel == "GAD"]
cifra("gobernaciones.regalias.2026", cta(gad, "1.1.4", 2026), "MBs", "Regalías que presupuestan las 9 gobernaciones")
cifra("gobernaciones.regalias.2027", cta(gad, "1.1.4", 2027), "MBs")
cifra("gobernaciones.depositos.2026", cta(gad, "3.2.1", 2026), "MBs", "Lo que las gobernaciones presupuestan guardar (incremento de activos financieros, 3.2.1)")
cifra("gobernaciones.depositos.2027", cta(gad, "3.2.1", 2027), "MBs")
GOBERNACIONES_OFICIAL <- c(vigente_2026 = 4338, proyecto_2027 = 7016)   # techos que difundió el Gobierno (Red Uno, 4-nov-2026)
cifra("gobernaciones.oficial.var", nom(GOBERNACIONES_OFICIAL[["vigente_2026"]], GOBERNACIONES_OFICIAL[["proyecto_2027"]]), "%",
      "Recursos de gobernaciones y regionales que difundió el Gobierno, frente al vigente 2026")
for (k in list(c(903, "cochabamba"), c(906, "tarija"), c(901, "chuquisaca"))) {
  x <- filter(eco, codigo == as.integer(k[1]))
  cifra(paste0("gad_", k[2], ".var_nominal"), nom(s(x, "gasto", 2026), s(x, "gasto", 2027)), "%", paste("Gobernación de", k[2]))
}
# El Ministerio de Obras Públicas frente a las principales instituciones de salud y educación (gráfico pge27-obras; 07_graficos.R, 5b)
cifra("obras_publicas.dif_nominal", ent$dif_nominal[ent$codigo == 81], "MBs", "Lo que crece el Ministerio de Obras Públicas, en Bs corrientes")
cifra("minsalud.menos_bolivianos", -ent$dif_nominal[ent$codigo == 46], "MBs", "En positivo (el artículo dice 'recibe Bs X millones menos')")
cifra("mineducacion.menos_bolivianos", -ent$dif_nominal[ent$codigo == 16], "MBs", "Ministerio de Educación, en positivo")
cifra("dde_lp.var_nominal", ent$var_nominal[ent$codigo == 266], "%", "Dirección Departamental de Educación de La Paz")
cifra("dde.n", sum(grepl("^Direc\\. Dptal\\. de Educación", ent$nombre)), "n", "Direcciones departamentales de educación")
cifra("umsa.caida_nominal", -ent$var_nominal[ent$codigo == 139], "%", "Universidad Mayor de San Andrés, en positivo")

# Frente al vigente de 2026 (agregado, sin consolidar, solo las entidades con vigente en el reporte de ejecución)
cv <- filter(ent, !is.na(vigente_2026), vigente_2026 > 0)
vv <- function(d) nom(sum(d$vigente_2026), sum(d$m2027_agregado))
cifra("vigente.resto.var", vv(filter(cv, !codigo %in% c(99, 513))), "%", "Proyecto 2027 frente al vigente 2026 (30-sep), resto del Estado, agregado")
cifra("vigente.resto.caida", -vv(filter(cv, !codigo %in% c(99, 513))), "%", "En positivo")
cifra("vigente.ypfb_tgn.caida", -vv(filter(cv, codigo %in% c(99, 513))), "%", "YPFB y TGN frente al vigente 2026, en positivo")

# Comparación con el gasto consolidado oficial (flujo financiero del sector público, Tomo I) y la subvención anunciada
cifra("oficial.consolidado.2026", tot$oficial[tot$anio == 2026], "MBs", "Gasto consolidado oficial 2026 (flujo financiero del sector público)")
cifra("oficial.consolidado.var_nominal", nom(tot$oficial[tot$anio == 2026], tot$oficial[tot$anio == 2027]), "%", "Crecimiento del gasto consolidado oficial")
PRESUPUESTO_CONSOLIDADO_OFICIAL_2027 <- 335139.8   # 'presupuesto consolidado' del art. 2 del PL 003 (con amortizaciones y entidades financieras)
cifra("oficial.presupuesto_consolidado.2027", PRESUPUESTO_CONSOLIDADO_OFICIAL_2027, "MBs", "Presupuesto consolidado que difundió el Gobierno (art. 2 del PL 003)")
PRESUPUESTO_AGREGADO_OFICIAL_2027 <- 411244   # 'importe agregado' de la exposición de motivos, pág. 25 (con financiamiento y entidades financieras)
cifra("oficial.presupuesto_agregado.2027", PRESUPUESTO_AGREGADO_OFICIAL_2027, "MBs", "Presupuesto agregado que difundió el Gobierno (exposición de motivos, pág. 25)")
# Lo que el consolidado oficial deja y nosotros quitamos: los impuestos que pagan entidades públicas (fila "Impuestos, regalías,
# tasas y otros" del consolidado del Tomo I). Explica la diferencia entre nuestro 13,1 % y el 11,3 % oficial.
cifra("oficial.impuestos.2026", tot$impuestos_que_deja_el_oficial[tot$anio == 2026], "MBs", "Impuestos entre entidades que deja el consolidado oficial, 2026")
cifra("oficial.impuestos.2027", tot$impuestos_que_deja_el_oficial[tot$anio == 2027], "MBs", "Impuestos entre entidades que deja el consolidado oficial, 2027")
SUBVENCION_GASOLINA_2027 <- 11000   # Bs millones que anunció el ministro Morales para la gasolina y el GNV (El País, 31-oct-2026)
cifra("subvencion.anunciada.2027", SUBVENCION_GASOLINA_2027, "MBs", "Subvención a la gasolina y el GNV que anunció el ministro (prensa)")
cifra("total.var_nominal_sin_subvencion", nom(t26, t27 - SUBVENCION_GASOLINA_2027), "%", "Crecimiento del total si se quitan los Bs 11.000 M, por si están en los otros gastos del TGN")
cifra("situacion.sobre_inflacion_fmi", sum(100 * (sit$m2027 / (1 + INFLACION_2027_PROMEDIO_FMI / 100) / sit$m2026 - 1) >= 0), "n",
      "Entidades que crecen más que la inflación promedio del FMI (15,8 %)")

dir.create("salida", showWarnings = FALSE)
guardar_cifras("salida/cifras.json", entradas = c(file.path(PROCESADO, "entidad_anio.csv"), file.path(PROCESADO, "gasto_funcional.csv"),
                                                    file.path(PROCESADO, "flujos_cuentas.csv.gz"), file.path(RES, "entidades.csv")))
x <- jsonlite::fromJSON("salida/cifras.json")$cifras
for (k in names(x)) cat(sprintf("%-38s %12s %s\n", k, format(round(x[[k]]$valor, if (identical(x[[k]]$unidad, "Bs/USD")) 2 else 1), big.mark = ".", decimal.mark = ","), x[[k]]$unidad %||% ""))
