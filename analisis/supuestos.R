# Supuestos y totales oficiales que usan los scripts (una sola fuente para los scripts del análisis).

# Inflación que supone el proyecto de PGE 2027 (exposición de motivos, Cuadro N° 1). El mismo documento menciona 10,4 %;
# con 10,4 los cambios reales mejoran 0,3 puntos.
INFLACION_2027 <- 10.7
DEFLACTOR_2027 <- 1 + INFLACION_2027 / 100
# El 10,7 % es la inflación de fin de año (dic-2027 frente a dic-2026) que proyecta el FMI y copia el proyecto. Para comparar
# dos presupuestos anuales, la técnicamente más precisa es la de promedio anual, que el FMI proyecta en 15,8 % (Country
# Report 26/259, tabla 1). Usamos la del Gobierno, que es la más favorable para él: con la del FMI las caídas son mayores.
# La promedio va solo como sensibilidad (cifras.R, "sensibilidad.*").
INFLACION_2027_PROMEDIO_FMI <- 15.8

# Bolivianos por dólar con que se armó cada presupuesto (PGE 2026: tipo fijo; proyecto 2027: prensa, MEFP).
TIPO_CAMBIO <- list(`2026` = 6.96, `2027` = 12.02)

# Gasto total consolidado del sector público, flujo financiero del sector público del SIGEP (Tomo I), en bolivianos:
# 2026 (PGE inicial) y 2027 (proyecto). La suma propia, entidad por entidad, se compara con estos totales.
OFICIAL_CONSOLIDADO <- c(224608525799, 249983790516)
# Gasto total agregado (corriente + capital) del mismo cuadro: la suma de los flujos de todas las entidades, sin las
# instituciones financieras, tiene que darlo exacto.
OFICIAL_AGREGADO <- c(253305920033 + 47438111768, 292865241853 + 26305399963)

FUENTES <- list(
  flujos = "SIGEP público, Presupuesto General del Estado 2026 y 2027, Tomo II, flujo financiero institucional de cada entidad",
  totales = "SIGEP público, Tomo I, flujo financiero del sector público (consolidado)",
  funcion = "MEFP, Presupuesto Abierto, presupuesto inicial 2025 por entidad, finalidad y función (versión del 19-08-2026)",
  vigente = "SIGEP público, Presupuesto y su Ejecución Gestión 2026, por entidad (corte al 30-09-2026)",
  poblacion = "INE, Censo de Población y Vivienda 2024 (microdatos, paquete censosbo)")
