# 06 · Comparación 2026 (PGE inicial) frente a 2027 (proyecto), en nominal y en real, por los cinco ejes del análisis:
# función, rubro económico, entidad, grupo institucional y territorio. Escribe datos/procesado/resultados/.
#
# Real: bolivianos de 2026, deflactando 2027 con la inflación que supone el proyecto (10,7 %, Cuadro N° 1 de la
# exposición de motivos; el mismo documento menciona también 10,4 %: la sensibilidad con otra inflación está en cifras.R).
# Uso: Rscript analisis/06_comparar.R

suppressPackageStartupMessages({ library(dplyr); library(tidyr); library(readr); library(jsonlite); library(stringr) })
source("analisis/rutas.R")
source("analisis/supuestos.R")

eco_todo <- read_csv(file.path(PROCESADO, "entidad_anio.csv"), show_col_types = FALSE)
eco <- filter(eco_todo, !excluida)
fun <- read_csv(file.path(PROCESADO, "gasto_funcional.csv"), show_col_types = FALSE)
cofog <- read_csv("datos/tipologia/cofog_categorias.csv", show_col_types = FALSE, col_types = cols(cofog = "c"))
fus <- read_csv("datos/tipologia/fusiones.csv", comment = "#", show_col_types = FALSE)
av <- read_csv(file.path(PROCESADO, "aprobado_vigente_2026.csv"), show_col_types = FALSE)
dep <- read_csv(file.path(PROCESADO, "departamento_entidad_2025.csv"), show_col_types = FALSE)
pob <- read_csv(file.path(PROCESADO, "poblacion_2024.csv"), show_col_types = FALSE)

M <- 1e6
var_pct <- function(a, b) ifelse(a > 0, 100 * (b / a - 1), NA_real_)
comparar <- function(d, ...) d |>
  summarise(m2026 = sum(monto[anio == 2026]) / M, m2027 = sum(monto[anio == 2027]) / M, .by = c(...)) |>
  mutate(dif_nominal = m2027 - m2026, var_nominal = var_pct(m2026, m2027),
         m2027_real = m2027 / DEFLACTOR_2027, dif_real = m2027_real - m2026, var_real = var_pct(m2026, m2027_real))

# Grupos institucionales (nivel institucional del SIGEP)
grupo_nivel <- function(n, cod) case_when(
  cod == 99 ~ "Tesoro General de la Nación (deuda, rentas y previsiones)",
  cod == 513 ~ "YPFB",
  n %in% c("GAD", "INT-DESC-DEP") ~ "Gobernaciones",
  n %in% c("GAM", "GAIOC", "GAR", "INT-DESC-MUN") ~ "Municipios y autonomías indígenas y regional",
  n == "UNIV-PUB" ~ "Universidades públicas",
  grepl("^EMP", n) ~ "Otras empresas públicas",
  n == "ISS" ~ "Seguridad social (cajas de salud)",
  n %in% c("INSFINOBAN", "INSFINOBANREG", "IFB") ~ "Instituciones financieras",
  n == "INS-DESC" ~ "Nivel central: entidades descentralizadas",
  .default = "Nivel central: ministerios, órganos y control")
territorial <- c("Gobernaciones", "Municipios y autonomías indígenas y regional", "Universidades públicas")

eco <- eco |> mutate(grupo = grupo_nivel(nivel, codigo))
fun <- fun |> mutate(grupo = grupo_nivel(nivel, codigo))

# --- Eje 1: categorías de la tipología (y su detalle COFOG) -------------------------------------------------------------
orden_cat <- c(setNames(cofog$orden, cofog$categoria), "Obligaciones financieras" = 5,
               "Medio ambiente y bienes colectivos" = 6, "Previsiones del TGN sin destino publicado" = 7, "Sin clasificar" = 8)
categorias <- comparar(fun, categoria) |> mutate(orden = orden_cat[categoria]) |> arrange(orden)
cat_cofog <- comparar(fun, categoria, finalidad) |>
  left_join(select(cofog, finalidad, cofog, desc_cofog), by = "finalidad") |> arrange(orden_cat[categoria], finalidad)
cat_funcion <- comparar(fun, categoria, finalidad, funcion) |> arrange(orden_cat[categoria], desc(m2027))
cat_grupo <- comparar(fun, categoria, grupo)
# Sin gobiernos territoriales (su reparto funcional sale de su estructura 2025, no de su presupuesto 2027)
cat_central <- comparar(filter(fun, !grupo %in% territorial), categoria) |> arrange(orden_cat[categoria])
cofog_central <- comparar(filter(fun, !grupo %in% territorial), categoria, finalidad) |>
  left_join(select(cofog, finalidad, cofog, desc_cofog), by = "finalidad") |> arrange(orden_cat[categoria], finalidad)
funcion_central <- comparar(filter(fun, !grupo %in% territorial), categoria, finalidad, funcion) |>
  arrange(orden_cat[categoria], desc(m2027))

# --- Eje 2: corriente e inversión ---------------------------------------------------------------------------------------
# Rubros: la inversión real se parte en obras y equipo (formación bruta de capital fijo, 2.2.1.1) y el resto, que es
# sobre todo "otros activos" (en el TGN 2026, una previsión de 9.282 M que no es obra).
eco_largo <- eco |> select(anio, codigo, grupo, remuneraciones, bienes_servicios, intereses, prestaciones,
                           otros_corrientes, transf_privado, transf_exterior, concesion_prestamos, fbkf,
                           inversion_real, gasto_capital) |>
  mutate(otra_inversion = inversion_real - fbkf, transf_capital_privado = gasto_capital - inversion_real) |>
  select(-inversion_real, -gasto_capital) |>
  pivot_longer(c(remuneraciones:transf_capital_privado), names_to = "rubro", values_to = "monto")
rubros <- comparar(eco_largo, rubro)
rubros_grupo <- comparar(eco_largo, grupo, rubro)
tipo <- eco |> select(anio, grupo, corriente = gasto_corriente, capital = gasto_capital) |>
  pivot_longer(c(corriente, capital), names_to = "tipo", values_to = "monto")
tipo_total <- comparar(tipo, tipo)
# YPFB y el Tesoro frente al resto del Estado
bloques <- eco |> mutate(bloque = case_when(codigo == 513 ~ "YPFB", codigo == 99 ~ "Tesoro General de la Nación",
                                            .default = "Resto del Estado")) |>
  select(anio, bloque, monto = gasto) |> comparar(bloque)
tipo_grupo <- comparar(tipo, grupo, tipo)
# Corriente e inversión dentro de cada categoría: la parte corriente/capital de cada entidad, repartida con su clave.
part <- eco |> transmute(anio, codigo, p_cap = ifelse(gasto - intereses != 0, (gasto_capital) / (gasto - intereses), 0))
tipo_categoria <- fun |> filter(categoria != "Obligaciones financieras") |>
  left_join(part, by = c("anio", "codigo")) |>
  mutate(capital = monto * coalesce(p_cap, 0), corriente = monto - capital) |>
  select(anio, categoria, corriente, capital) |>
  pivot_longer(c(corriente, capital), names_to = "tipo", values_to = "monto") |>
  comparar(categoria, tipo)

# --- Eje 3: entidades (los ministerios fusionados se agrupan con su sucesor) --------------------------------------------
sucesor <- bind_rows(distinct(fus, codigo = predecesor, sucesor), distinct(fus, codigo = sucesor, sucesor)) |>
  distinct(codigo, .keep_all = TRUE)
cat_principal <- fun |> filter(anio == 2026 | !codigo %in% fun$codigo[fun$anio == 2026]) |>
  summarise(m = sum(monto), .by = c(codigo, categoria)) |> slice_max(m, n = 1, by = codigo, with_ties = FALSE) |>
  select(codigo, categoria_principal = categoria)
ent <- eco |> select(anio, codigo, nombre, nivel, grupo, monto = gasto) |>
  left_join(sucesor, by = "codigo") |>
  mutate(clave = coalesce(sucesor, codigo))
nombres <- ent |> arrange(desc(anio)) |> distinct(clave, .keep_all = TRUE) |> select(clave, nombre, nivel, grupo)
# Agregado (sin consolidar) por entidad, para compararlo con el aprobado y el vigente 2026 del reporte de ejecución.
agregado <- eco |> left_join(sucesor, by = "codigo") |> mutate(clave = coalesce(sucesor, codigo),
                                                            monto = gasto_corriente_agregado + gasto_capital_agregado) |>
  summarise(m2026_agregado = sum(monto[anio == 2026]) / M, m2027_agregado = sum(monto[anio == 2027]) / M, .by = clave)
entidades <- ent |> select(anio, clave, monto) |> comparar(clave) |>
  left_join(agregado, by = "clave") |>
  left_join(nombres, by = "clave") |>
  left_join(fus |> distinct(clave = sucesor, grupo_fusion = grupo) |> distinct(clave, .keep_all = TRUE), by = "clave") |>
  mutate(nombre = coalesce(grupo_fusion, nombre)) |> select(-grupo_fusion) |>
  left_join(rename(cat_principal, clave = codigo), by = "clave") |>
  left_join(dep |> transmute(clave = codigo, departamento = str_to_title(departamento, locale = "es")), by = "clave") |>
  left_join(av |> select(clave = codigo, aprobado_2026, vigente_2026), by = "clave") |>
  mutate(across(c(aprobado_2026, vigente_2026), \(x) x / M)) |>
  rename(codigo = clave) |> arrange(desc(abs(dif_real)))


# --- Eje 4: territorios -------------------------------------------------------------------------------------------------
terr <- eco |> filter(grupo %in% territorial) |> left_join(dep |> select(codigo, idep), by = "codigo") |>
  select(anio, idep, grupo, monto = gasto)
departamentos <- comparar(terr, idep) |> left_join(pob, by = "idep") |>
  mutate(pc2026 = m2026 * M / poblacion_2024, pc2027 = m2027 * M / poblacion_2024,
         pc2027_real = m2027_real * M / poblacion_2024) |> arrange(idep)
departamentos_grupo <- comparar(terr, idep, grupo) |> left_join(select(pob, idep, departamento), by = "idep")

# --- Totales y cuadre con el flujo oficial ------------------------------------------------------------------------------
# 1) El agregado (B + E, sin instituciones financieras) tiene que ser igual al del Tomo I, al millón.
# 2) Conciliación: nuestro consolidado + los impuestos que el consolidado oficial no elimina = consolidado oficial.
totales <- eco |> summarise(agregado = sum(gasto_corriente_agregado + gasto_capital_agregado) / M,
                            transferencias_publicas = sum(transf_publico + transf_capital_publico) / M,
                            impuestos = sum(impuestos) / M, propio = sum(gasto) / M, .by = anio) |>
  left_join(tibble(anio = c(2026, 2027), agregado_oficial = OFICIAL_AGREGADO / M,
                   oficial = OFICIAL_CONSOLIDADO / M), by = "anio") |>
  mutate(impuestos_que_deja_el_oficial = oficial - propio, diferencia_pct = 100 * (propio / oficial - 1))
print(as.data.frame(totales))
stopifnot(all(abs(totales$agregado - totales$agregado_oficial) < 1))

# 3) Cada ministerio frente al Cuadro N° 2 de la exposición de motivos (gastos + usos de fondos, B + E + J).
cuentas_be <- read_csv(file.path(PROCESADO, "flujos_cuentas.csv.gz"), show_col_types = FALSE) |>
  filter(cuenta %in% c("B", "E", "J")) |> summarise(propio = sum(importe) / M, .by = c(anio, codigo))
cuadro2 <- read_csv("datos/tipologia/cuadro2_ministerios.csv", comment = "#", show_col_types = FALSE) |>
  filter(comparable) |> pivot_longer(c(m2026, m2027), names_to = "anio", values_to = "oficial") |>
  mutate(anio = as.numeric(sub("m", "", anio))) |>
  left_join(cuentas_be, by = c("anio", "codigo")) |> mutate(propio = coalesce(propio, 0), dif = propio - oficial)
dir.create(file.path(PROCESADO, "resultados"), showWarnings = FALSE)
write_csv(cuadro2, file.path(PROCESADO, "resultados", "validacion_cuadro2.csv"))
message("Cuadro N° 2: ", sum(abs(cuadro2$dif) < 0.1), " de ", nrow(cuadro2), " ministerio-año coinciden al 0,1 M")
stopifnot(all(abs(cuadro2$dif) < 0.1))

dir.create(file.path(PROCESADO, "resultados"), showWarnings = FALSE)
for (n in c("bloques", "categorias", "cat_cofog", "cat_funcion", "cat_grupo", "cat_central", "cofog_central", "funcion_central", "rubros", "rubros_grupo", "tipo_total",
            "tipo_grupo", "tipo_categoria", "entidades", "departamentos", "departamentos_grupo", "totales"))
  write_csv(get(n), file.path(PROCESADO, "resultados", paste0(n, ".csv")))
