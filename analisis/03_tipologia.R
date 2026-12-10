# 03 · Gasto consolidado de cada entidad (2026 y 2027) y su reparto en la tipología funcional de 6 categorías (COFOG).
#
# 1. Consolidación. Del flujo de cada entidad: gasto = gastos corrientes (B) + gastos de capital (E)
#    − transferencias corrientes y de capital **al sector público** (1.2.7.2 y 2.2.2.2), que gasta quien las recibe
#    − impuestos, regalías y tasas que pagan las entidades (1.2.1.3 y 1.2.2.3: sobre todo regalías e IDH de YPFB, que
#      gastan el TGN, las gobernaciones y los municipios).
#    Así no se cuenta dos veces la misma plata. La misma regla para los dos años. Amortizaciones y compra de activos
#    financieros quedan fuera (financiamiento, no gasto). Las instituciones financieras públicas (BCB, fondos) quedan
#    fuera del análisis, como en el flujo oficial del sector público (columna `excluida`).
# 2. Función. Los intereses (1.2.3) van a "Obligaciones financieras". El resto del gasto de cada entidad se reparte según
#    la estructura funcional de su presupuesto inicial 2025 (02_clave_funcional.R), salvo:
#    - las entidades de datos/tipologia/entidades_manual.csv (nuevas, fusionadas o con mandato distinto), y
#    - el TGN, que se reparte por sus cuentas (ver `tgn()`): sus previsiones ("otros gastos" y "otros activos") no
#      tienen destino publicado y van a una categoría propia.
# Salidas: datos/procesado/entidad_anio.csv (una fila por entidad y año, en bolivianos)
#          datos/procesado/gasto_funcional.csv (entidad × año × finalidad COFOG × categoría)
# Uso: Rscript analisis/03_tipologia.R

suppressPackageStartupMessages({ library(dplyr); library(tidyr); library(readr); library(stringr) })
source("analisis/rutas.R")

cuentas <- read_csv(file.path(PROCESADO, "flujos_cuentas.csv.gz"), show_col_types = FALSE)
entidades <- read_csv(file.path(PROCESADO, "entidades.csv"), show_col_types = FALSE)
clave25 <- read_csv(file.path(PROCESADO, "clave_funcional_2025.csv"), show_col_types = FALSE)
cofog <- read_csv("datos/tipologia/cofog_categorias.csv", show_col_types = FALSE, col_types = cols(cofog = "c"))
manual <- read_csv("datos/tipologia/entidades_manual.csv", comment = "#", col_types = cols(codigo = "i", finalidad = "i", parte = "d", motivo = "c"))

# Nombres de función de Presupuesto Abierto: algunos vienen en mayúsculas o con erratas.
limpiar_funcion <- function(f) {
  f <- str_replace_all(f, c("servicos" = "servicios", "Servicos" = "Servicios"))
  mayus <- !is.na(f) & f == toupper(f)
  f[mayus] <- str_to_sentence(f[mayus], locale = "es")
  coalesce(f, "Sin función identificada")
}

v <- function(x, cta) sum(x$importe[x$cuenta == cta], na.rm = TRUE)   # importe de una cuenta (0 si no está)

# --- 1. Una fila por entidad y año, con las partes económicas del gasto -------------------------------------------------
eco <- cuentas |>
  group_by(anio, codigo) |>
  group_modify(\(x, k) tibble(
    gasto_corriente_agregado = v(x, "B"), gasto_capital_agregado = v(x, "E"),
    remuneraciones = v(x, "1.2.1.1") + v(x, "1.2.2.1"),
    bienes_servicios = v(x, "1.2.1.2") + v(x, "1.2.2.2"),
    impuestos = v(x, "1.2.1.3") + v(x, "1.2.2.3"),
    concesion_prestamos = v(x, "1.2.8"),
    intereses = v(x, "1.2.3"), intereses_externos = v(x, "1.2.3.2"),
    prestaciones = v(x, "1.2.4"), otros_corrientes = v(x, "1.2.6"),
    transf_privado = v(x, "1.2.7.1"), transf_publico = v(x, "1.2.7.2"), transf_exterior = v(x, "1.2.7.3"),
    inversion_real = v(x, "2.2.1"), fbkf = v(x, "2.2.1.1"), otros_activos = v(x, "2.2.1.5"),
    transf_capital = v(x, "2.2.2"), transf_capital_publico = v(x, "2.2.2.2"),
    amortizacion = v(x, "3.2.2"))) |>
  ungroup() |>
  mutate(gasto_corriente = gasto_corriente_agregado - transf_publico - impuestos,
         gasto_capital = gasto_capital_agregado - transf_capital_publico,
         gasto = gasto_corriente + gasto_capital,
         # lo que el flujo no detalla en las cuentas de arriba (debe ser ~0)
         resto_corriente = gasto_corriente - remuneraciones - bienes_servicios - intereses - prestaciones -
           otros_corrientes - transf_privado - transf_exterior - concesion_prestamos) |>
  left_join(select(entidades, codigo, nombre, nivel), by = "codigo") |>
  mutate(excluida = nivel %in% c("INSFINOBAN", "INSFINOBANREG", "IFB"))
write_csv(eco, file.path(PROCESADO, "entidad_anio.csv"))
eco <- filter(eco, !excluida)
stopifnot(all(abs(eco$resto_corriente) < 1))   # cada boliviano del gasto corriente está en un rubro

# --- 2. Reparto funcional -----------------------------------------------------------------------------------------------
# Clave por entidad: la de 2025, o la manual si la hay (la manual manda).
clave <- bind_rows(
  manual |> transmute(codigo, finalidad, desc_funcion = motivo, parte),
  clave25 |> filter(!codigo %in% manual$codigo) |> transmute(codigo, finalidad, desc_funcion, parte))
# Ministerios fusionados: en 2027 el sucesor hereda la mezcla de claves de sus predecesores, ponderada por su gasto 2026.
fus <- read_csv("datos/tipologia/fusiones.csv", comment = "#",
                col_types = cols(sucesor = "i", predecesor = "i", finalidades = "c", grupo = "c", nota = "c"))
peso26 <- eco |> filter(anio == 2026) |> transmute(origen = codigo, peso = gasto - intereses)
mezcla <- function(s) {
  propios <- clave |> filter(codigo == s) |> mutate(origen = s)
  heredados <- fus |> filter(sucesor == s) |> rowwise() |>
    reframe({
      k <- filter(clave, codigo == predecesor)
      if (!is.na(finalidades)) k <- filter(k, finalidad %in% as.integer(str_split_1(finalidades, ";")))
      mutate(k, origen = predecesor)
    })
  bind_rows(propios, heredados) |>
    left_join(peso26, by = "origen") |>
    mutate(w = parte * pmax(coalesce(peso, 0), 0)) |>
    summarise(w = sum(w), .by = c(finalidad, desc_funcion)) |>
    mutate(codigo = s, parte = w / sum(w)) |>
    select(codigo, finalidad, desc_funcion, parte)
}
clave27 <- bind_rows(filter(clave, !codigo %in% fus$sucesor), lapply(unique(fus$sucesor), mezcla))
clave_anio <- bind_rows(mutate(clave, anio = 2026), mutate(clave27, anio = 2027))

sin_clave <- eco |> filter(!codigo %in% c(clave$codigo, 99), gasto != 0) |> distinct(codigo, nombre, nivel)
if (nrow(sin_clave)) {
  write_csv(sin_clave, file.path(PROCESADO, "sin_clave.csv"))
  message("AVISO: ", nrow(sin_clave), " entidades con gasto y sin clave funcional (datos/procesado/sin_clave.csv)")
} else unlink(file.path(PROCESADO, "sin_clave.csv"))

# El TGN, por cuentas. Las "previsiones" (objeto 99000 y 15000 en el clasificador; "otros gastos", "otros activos" y
# sueldos del TGN en el flujo) no tienen destino publicado en 2026 ni en 2027.
tgn <- function(e) {
  with(e, tibble(
    finalidad = c(NA, 10, 1, 1, 1, NA),
    funcion = c("Intereses de la deuda pública", "Rentas y pensiones (prestaciones de la seguridad social del TGN)",
                "Gastos del TGN en bienes y servicios", "Cuotas y transferencias al exterior",
                "Transferencias del TGN al sector privado", "Previsiones del TGN sin destino publicado"),
    componente = c("intereses", "prestaciones (rentas)", "bienes y servicios", "transferencias al exterior",
                   "transferencias al sector privado", "previsiones sin destino publicado"),
    monto = c(intereses, prestaciones, bienes_servicios + concesion_prestamos, transf_exterior, transf_privado,
              otros_corrientes + otros_activos + remuneraciones + resto_corriente +
                (gasto_capital - otros_activos))))
}

fun <- eco |> filter(codigo != 99) |>
  mutate(operativo = gasto - intereses) |>
  select(anio, codigo, intereses, operativo) |>
  left_join(clave_anio, by = c("anio", "codigo"), relationship = "many-to-many") |>
  transmute(anio, codigo, finalidad, funcion = desc_funcion, componente = "gasto propio",
            monto = operativo * coalesce(parte, 1),
            intereses = intereses) |>
  group_by(anio, codigo) |>
  group_modify(\(x, k) bind_rows(select(x, -intereses),
                                 tibble(finalidad = NA, funcion = "Intereses de la deuda pública",
                                        componente = "intereses", monto = x$intereses[1]))) |>
  ungroup() |>
  bind_rows(eco |> filter(codigo == 99) |> group_by(anio, codigo) |> group_modify(\(x, k) tgn(x)) |> ungroup())

fun <- fun |>
  left_join(select(cofog, finalidad, categoria), by = "finalidad") |>
  mutate(categoria = case_when(componente == "intereses" ~ "Obligaciones financieras",
                               componente == "previsiones sin destino publicado" ~ "Previsiones del TGN sin destino publicado",
                               is.na(categoria) ~ "Sin clasificar",
                               .default = categoria)) |>
  filter(monto != 0) |>
  mutate(funcion = limpiar_funcion(funcion)) |>
  left_join(select(entidades, codigo, nombre, nivel), by = "codigo")
write_csv(fun, file.path(PROCESADO, "gasto_funcional.csv"))

# Control: el reparto no pierde ni inventa gasto.
dif <- full_join(eco |> group_by(anio) |> summarise(gasto = sum(gasto)),
                 fun |> group_by(anio) |> summarise(funcional = sum(monto)), by = "anio")
print(dif |> mutate(across(-anio, \(x) round(x / 1e6, 1))))
stopifnot(all(abs(dif$gasto - dif$funcional) < 1e6))
