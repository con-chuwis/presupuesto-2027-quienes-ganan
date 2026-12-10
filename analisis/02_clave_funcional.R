# 02 · Estructura funcional (COFOG) del presupuesto inicial 2025 de cada entidad, de Presupuesto Abierto (MEFP).
#
# El SIGEP público no publica la clasificación por finalidad y función del PGE 2026 ni del proyecto 2027 (sus reportes
# por programa salen en cero; comprobado el 10-12-2026), y Presupuesto Abierto llega a 2025. Por eso la función se le
# asigna a cada **entidad**: este script calcula qué parte de su presupuesto inicial 2025 iba a cada finalidad y función,
# y 03_tipologia.R decide con eso (y con el mandato de la entidad) cómo se reparte su gasto de 2026 y 2027.
#
# "Consolidado": sin transferencias a otras entidades públicas (subgrupos 72000, 73000, 77000, 78000: las cuenta quien
# las recibe), sin servicio de la deuda ni disminución de pasivos (grupo 60000) y sin activos financieros (50000).
#
# Entrada: gasto.parquet de Presupuesto Abierto
#          (https://abierto.economiayfinanzas.gob.bo/presupuesto/descargas/gasto/ultimo/gasto.parquet, versión del
#          19-08-2026, 128 MB, sha256 1432627d…). Ruta en la variable de entorno PA_GASTO.
# Salida:  datos/procesado/clave_funcional_2025.csv   entidad × finalidad × función: monto inicial 2025 y su parte
# Uso: PA_GASTO=/ruta/a/gasto.parquet Rscript analisis/02_clave_funcional.R
#      (los CSV de salida ya vienen en el repositorio; el parquet no hace falta para el resto de los pasos)

suppressPackageStartupMessages({ library(duckdb); library(dplyr); library(readr) })
source("analisis/rutas.R")

pa <- Sys.getenv("PA_GASTO", "")
if (!nzchar(pa) || !file.exists(path.expand(pa))) stop("No encuentro gasto.parquet de Presupuesto Abierto: define PA_GASTO con su ruta")
con <- dbConnect(duckdb(shared_home = FALSE))
q <- sprintf("
  select entidad as codigo, any_value(entidad_desc_entidad) as nombre_2025,
         finfun_finalidad as finalidad, any_value(finfun_desc_finalidad) as desc_finalidad,
         finfun_funcion as funcion, any_value(finfun_desc_funcion) as desc_funcion,
         sum(inicial) as inicial
  from read_parquet('%s')
  where gestion = 2025
    and objeto_grupo not in (50000, 60000)
    and objeto_subgrupo not in (72000, 73000, 77000, 78000)
  group by entidad, finfun_finalidad, finfun_funcion", path.expand(pa))
clave <- dbGetQuery(con, q) |> as_tibble() |>
  filter(inicial != 0) |>
  group_by(codigo) |> mutate(parte = inicial / sum(inicial)) |> ungroup() |>
  arrange(codigo, desc(inicial))
# Departamento de cada entidad: donde está la mayor parte de su presupuesto inicial 2025 (sirve para las entidades
# subnacionales; un ministerio sale "La Paz" aunque su gasto sea nacional, y el eje territorial no lo usa).
depto <- dbGetQuery(con, sprintf("
  select entidad as codigo, departamento as idep, any_value(desc_departamento) as departamento, sum(inicial) as inicial
  from read_parquet('%s') where gestion = 2025 group by entidad, departamento
  qualify row_number() over (partition by entidad order by sum(inicial) desc) = 1", path.expand(pa))) |> as_tibble()
dbDisconnect(con, shutdown = TRUE)
write_csv(select(depto, codigo, idep, departamento), file.path(PROCESADO, "departamento_entidad_2025.csv"))

write_csv(clave, file.path(PROCESADO, "clave_funcional_2025.csv"))
message("clave_funcional_2025: ", n_distinct(clave$codigo), " entidades, ", nrow(clave), " filas; total ",
        round(sum(clave$inicial) / 1e6), " M Bs")
