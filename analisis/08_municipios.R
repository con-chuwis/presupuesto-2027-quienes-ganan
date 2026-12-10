# 08 · Municipios: correspondencia código SIGEP <-> código INE (geometría), población 2024 por municipio y cambio del gasto
# por habitante 2026 -> 2027 de cada gobierno municipal (GAM) y autonomía indígena (GAIOC).
# Salidas: datos/tipologia/municipios_sigep_ine.csv, datos/procesado/poblacion_municipios_2024.csv,
#          datos/procesado/resultados/municipios.csv. Uso: Rscript analisis/08_municipios.R
# La correspondencia y la población salen del paquete censosbo (municipios del INE y microdatos del Censo 2024). Si el
# paquete no está instalado (o si la variable SIN_CENSOSBO vale 1), el script usa los dos CSV que ya vienen en el
# repositorio y solo recalcula datos/procesado/resultados/municipios.csv. No depende de 05_poblacion.R.
suppressPackageStartupMessages({ library(dplyr); library(readr); library(stringr) })
CENSOSBO <- requireNamespace("censosbo", quietly = TRUE) && Sys.getenv("SIN_CENSOSBO") != "1"
if (CENSOSBO) suppressPackageStartupMessages(library(censosbo)) else
  message("Sin censosbo (no instalado o SIN_CENSOSBO=1): se usan datos/tipologia/municipios_sigep_ine.csv y datos/procesado/poblacion_municipios_2024.csv")
source("analisis/rutas.R"); source("analisis/supuestos.R")

norm <- function(x) x |> str_remove("\\(.*?\\)") |> str_remove("^(Gobierno|GAIOC|Autonom).*?( de la | del | de )") |>
  iconv(to = "ASCII//TRANSLIT") |> str_to_lower() |> str_replace_all("[^a-z ]", " ") |> str_squish()

ent <- read_csv(file.path(PROCESADO, "entidad_anio.csv"), show_col_types = FALSE) |>
  filter(!excluida, nivel %in% c("GAM", "GAIOC"))
dep <- read_csv(file.path(PROCESADO, "departamento_entidad_2025.csv"), show_col_types = FALSE)
sigep <- ent |> filter(anio == 2027) |> select(codigo, nombre, nivel) |>
  left_join(dep |> select(codigo, idep), by = "codigo") |> mutate(k = norm(nombre))
stopifnot(!anyDuplicated(sigep$codigo))

if (CENSOSBO) {
# Municipios del INE (geometría y censo). Código de 6 dígitos: departamento, provincia, municipio.
ine <- municipios() |> mutate(cod_ine = paste0(idep, iprov, imun), idep = as.integer(idep), k = norm(nombre_mun)) |>
  select(cod_ine, idep, nombre_ine = nombre_mun, k)

# Autonomías indígenas: cada una ocupa un municipio del INE (el INE las lista con su nombre de autonomía).
AIOC <- tribble(
  ~codigo, ~cod_ine, ~nota,
  3101, "011002", "AIOC Guaraní Chaqueña de Huacaya (Chuquisaca)",
  3301, "031304", "TIOC Raqaypampa (Mizque, Cochabamba)",
  3302, NA,       "Gobierno Autónomo Originario Challa: el INE no lo lista como municipio (no hay geometría ni población propia); sin departamento en el presupuesto 2025",
  3401, "040903", "Nación Originaria Uru Chipaya",
  3402, "040801", "Salinas de Garci Mendoza (AIOC)",
  3501, "051204", "TIOC Jatun Ayllu Yura (Potosí)",
  3701, "070702", "Charagua Iyambae (Santa Cruz)",
  3702, "070705", "Kereimba Iyaambae (Gutiérrez, Santa Cruz)",
  3801, "080901", "Territorio Indígena Multiétnico (Beni)")
manual <- read_csv("datos/tipologia/municipios_manual.csv", col_types = "cc") |> mutate(codigo = as.numeric(codigo))

cruce <- sigep |>
  left_join(ine |> select(idep, k, cod_nombre = cod_ine), by = c("idep", "k")) |>
  left_join(manual |> rename(cod_manual = cod_ine, nota_m = nota), by = "codigo") |>
  left_join(AIOC |> rename(cod_aioc = cod_ine, nota_a = nota), by = "codigo") |>
  mutate(cod_ine = coalesce(cod_aioc, cod_manual, if_else(nivel == "GAM", cod_nombre, NA_character_)),
         metodo = case_when(codigo %in% AIOC$codigo ~ "autonomía indígena", !is.na(cod_manual) ~ "manual", !is.na(cod_nombre) ~ "nombre", TRUE ~ "sin cruce"),
         nota = coalesce(nota_a, nota_m)) |>
  left_join(ine |> select(cod_ine, nombre_ine), by = "cod_ine") |>
  transmute(codigo, nombre_sigep = nombre, nivel, idep, cod_ine, nombre_ine, metodo, nota)

stopifnot(!anyDuplicated(na.omit(cruce$cod_ine)))
sin_pres <- ine |> filter(!cod_ine %in% cruce$cod_ine)
cat("Entidades SIGEP (GAM+GAIOC, no excluidas):", nrow(cruce), "\n")
cat("  cruzadas con un municipio INE:", sum(!is.na(cruce$cod_ine)), "(por nombre:", sum(cruce$metodo == "nombre"),
    "| manual:", sum(cruce$metodo == "manual"), "| autonomía indígena:", sum(cruce$metodo == "autonomía indígena" & !is.na(cruce$cod_ine)), ")\n")
cat("  sin municipio INE:\n"); print(cruce |> filter(is.na(cod_ine)) |> select(codigo, nombre_sigep, nota), width = 200)
cat("Municipios INE sin presupuesto:", nrow(sin_pres), "\n"); if (nrow(sin_pres)) print(sin_pres)
# Departamento de la entidad sin idep (Challa): sin dato, se deja NA.
write_csv(cruce, "datos/tipologia/municipios_sigep_ine.csv")
} else cruce <- read_csv("datos/tipologia/municipios_sigep_ine.csv", col_types = cols(.default = "c")) |>
  mutate(codigo = as.numeric(codigo), idep = as.integer(idep))

# Población del Censo 2024 por municipio.
if (CENSOSBO) {
pob <- get_personas_2024(variables = c("idep", "iprov", "imun"), as = "arrow", verbose = FALSE) |>
  count(idep, iprov, imun) |> collect() |>
  transmute(cod_ine = paste0(idep, iprov, imun), poblacion = as.integer(n))
stopifnot(nrow(pob) == 343, sum(pob$poblacion) > 11e6)
write_csv(arrange(pob, cod_ine), file.path(PROCESADO, "poblacion_municipios_2024.csv"))
} else pob <- read_csv(file.path(PROCESADO, "poblacion_municipios_2024.csv"), col_types = "ci")

gasto <- ent |> select(anio, codigo, gasto) |> tidyr::pivot_wider(names_from = anio, values_from = gasto, names_prefix = "g", values_fill = 0)
mun <- cruce |> left_join(gasto, by = "codigo") |> left_join(pob, by = "cod_ine") |>
  mutate(g2027_real = g2027 / DEFLACTOR_2027,
         pc2026 = g2026 / poblacion, pc2027 = g2027 / poblacion, pc2027_real = g2027_real / poblacion,
         var_nominal = g2027 / g2026 - 1, var_real = g2027_real / g2026 - 1)
# Lo que cada municipio recibía en 2026 de otras entidades públicas como transferencias de capital (cuenta de recursos
# 2.1.3.2: dinero para obras que no es suyo) y su peso en el gasto: el factor que más se asocia con el cambio de 2027.
suppressPackageStartupMessages(library(tidyr))
flujos <- read_csv(file.path(PROCESADO, "flujos_cuentas.csv.gz"), col_types = cols(cuenta = "c"), show_col_types = FALSE)
tc <- flujos |> filter(cuenta == "2.1.3.2", codigo %in% mun$codigo) |>
  summarise(v = sum(importe), .by = c(codigo, anio)) |>
  pivot_wider(names_from = anio, values_from = v, names_prefix = "tc", values_fill = 0)
mun <- mun |> left_join(tc, by = "codigo") |>
  mutate(across(c(tc2026, tc2027), \(x) coalesce(x, 0)), dependencia_capital = if_else(g2026 > 0, tc2026 / g2026, NA_real_))
write_csv(mun, file.path(PROCESADO, "resultados", "municipios.csv"))
cat("\nSuma GAM+GAIOC 2026:", sum(mun$g2026), " 2027:", sum(mun$g2027), "\n")
cat("Sin gasto en 2026 o 2027:", sum(mun$g2026 == 0 | mun$g2027 == 0), "\n")

# ---------------------------------------------------------------------------------------------------------------------
# ¿Hay un patrón? Solo se imprime en la consola (no se guarda). Descriptivo: cambio real por departamento, por
# tamaño y por la dependencia de 2026 en transferencias de capital del sector público (cuenta 2.1.3.2: dinero de otros niveles
# para inversión) y en transferencias corrientes (1.1.9.2: coparticipación e IDH), y regalías (1.1.4).
w <- flujos |> filter(cuenta %in% c("1.1.9.2", "1.1.4", "2.1.3.2"), codigo %in% mun$codigo, anio == 2026) |>
  select(codigo, cuenta, importe) |> pivot_wider(names_from = cuenta, values_from = importe, values_fill = 0)
p <- mun |> filter(!is.na(cod_ine), g2026 > 0) |> left_join(w, by = "codigo") |>
  mutate(sh_cap = `2.1.3.2` / g2026, sh_transf = `1.1.9.2` / g2026, con_regalias = `1.1.4` > 0,
         tam = cut(poblacion, c(0, 5e3, 1e4, 2e4, 5e4, Inf), labels = c("<5 mil", "5-10 mil", "10-20 mil", "20-50 mil", ">50 mil")))
resumen <- function(d) summarise(d, n = n(), pierden = sum(var_real < 0), pct_pierden = round(100 * mean(var_real < 0)),
                                 mediana = round(100 * median(var_real), 1), agregado = round(100 * (sum(g2027_real) / sum(g2026) - 1), 1))
cat("\n== Municipios con gasto en los dos años:", nrow(p), "| pierden:", sum(p$var_real < 0), "| ganan:", sum(p$var_real >= 0),
    "| mediana real:", round(100 * median(p$var_real), 1), "%\n")
cat("-- por departamento\n"); print(p |> group_by(idep) |> resumen())
cat("-- por tamaño\n"); print(p |> group_by(tam) |> resumen())
cat("-- por cuartil de dependencia de transferencias de capital en 2026\n")
print(p |> mutate(cuartil = ntile(sh_cap, 4)) |> group_by(cuartil) |> resumen() |> left_join(
  p |> mutate(cuartil = ntile(sh_cap, 4)) |> group_by(cuartil) |> summarise(mediana_sh_cap = round(100 * median(sh_cap))), by = "cuartil"))
cat("-- con y sin regalías (1.1.4)\n"); print(p |> group_by(con_regalias) |> resumen())
cat("-- correlación de Spearman con el cambio real: transf. de capital", round(cor(p$sh_cap, p$var_real, method = "spearman"), 2),
    "| transf. corrientes", round(cor(p$sh_transf, p$var_real, method = "spearman"), 2),
    "| población", round(cor(p$poblacion, p$var_real, method = "spearman"), 2),
    "| gasto por hab. 2026", round(cor(p$pc2026, p$var_real, method = "spearman"), 2), "\n")
cat("-- ±40 % o más:", sum(p$var_real >= .4), "suben,", sum(p$var_real <= -.4), "bajan. Santa Cruz de la Sierra explica",
    round(100 * (p$g2027_real - p$g2026)[p$codigo == 1701] / sum(pmin(p$g2027_real - p$g2026, 0))), "% de la caída total.\n")
