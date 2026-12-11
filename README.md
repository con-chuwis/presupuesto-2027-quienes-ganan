# presupuesto-2027-quienes-ganan

Cálculo reproducible, en R, del artículo de Con Chuwis "Presupuesto 2027: ¿quiénes ganan y quiénes pierden?" (se
publica en [conchuwis.com](https://conchuwis.com)).

El artículo compara el presupuesto inicial 2026 de cada entidad pública de Bolivia con el proyecto de Presupuesto
General del Estado (PGE) 2027, consolidado, en bolivianos corrientes (nominal) y en bolivianos de 2026 (real), y responde
una pregunta: **¿qué entidades, funciones del Estado y territorios ganan y cuáles pierden recursos programados en 2027?**
Este repositorio trae los reportes públicos del SIGEP con que se hizo, los scripts que los leen y los calculan, y una
comprobación que compara cada cifra recalculada con la de referencia: las que cita el artículo y otras de contexto que
calcula el mismo análisis (por departamento, por municipio y de validación). Con los mismos archivos,
**las 382 cifras coinciden**.

## Qué encuentra

Montos en bolivianos de cada año (nominal), gasto consolidado (sin las transferencias entre entidades públicas, para no
contar dos veces la misma plata). Cada cambio se mide contra la inflación de 10,7 % que supone el proyecto, y eso separa
tres situaciones: recibir menos bolivianos que en 2026, recibir más pero menos que la inflación, y crecer más que ella.
El detalle de cada cifra está en `salida/cifras.json`.

- El gasto consolidado sube de Bs 218.734 millones (2026) a Bs 247.407 millones (2027), 13,1 %, apenas más que la
  inflación esperada (2,2 % descontada).
- **YPFB y el Tesoro General de la Nación (TGN) explican el aumento.** YPFB pasa de Bs 43.904 a 62.745 millones y el TGN
  de 45.576 a 56.893 millones. Juntos se llevan el 105 % del aumento del total.
- **El aumento de YPFB es el dólar.** Compra el combustible que importa con el dólar a Bs 12,02 (6,96 en el PGE 2026) y
  ahora lo paga con sus ventas: el Tesoro le transfiere Bs 493 millones, frente a 12.010 millones en 2026. En dólares, su
  presupuesto baja 17,2 %, de USD 6.308 a 5.220 millones.
- **El Tesoro guarda una reserva sin entidad asignada** de Bs 20.276 millones, frente a 12.894 millones en 2026.
- **El resto del Estado recibe menos bolivianos**, de Bs 129.254 a 127.769 millones (−1,1 %), en un año con 10,7 % de
  inflación esperada.
- De 571 entidades con presupuesto en los dos años, sin YPFB ni el Tesoro, 230 reciben menos bolivianos, 141 reciben
  más pero menos que la inflación y 200 crecen más que ella.
- Por función, en el resto del Estado: políticas económicas −13,7 %, medio ambiente −6,1 %, administración +0,2 %, orden y
  seguridad +5,7 %, políticas sociales +5,9 % (salud +4,2 %, educación +4,6 %, protección social +33,1 %). La protección
  social crece casi toda por el bono PEPE II, que paga la Gestora Pública de la Seguridad Social (recibe Bs 1.287
  millones de otras entidades para pagarlo): sin la Gestora, crecería 1,2 %.
- Por grupo de entidades: descentralizadas −7,3 %, ministerios −3,3 %, otras empresas públicas −2,9 %, cajas de salud
  −0,3 %, universidades +3,6 %, municipios +5,7 % y gobernaciones +16,8 %, el único grupo que crece más que la inflación.
  Las gobernaciones crecen por sus regalías, que se cobran en dólares: pasan de Bs 2.537 a 5.415 millones.
- **Las empresas públicas que más caen esperan vender menos.** EMAPA (−64,2 %) prevé ingresos de operación de Bs 1.415
  millones, frente a 3.165 millones en 2026, y la Siderúrgica del Mutún (−72,3 %), de Bs 411 millones, frente a 1.428.
- **La inversión en obras y equipos** (formación bruta de capital fijo) cae de Bs 25.536 a 19.822 millones, 22,4 % menos
  bolivianos.
- **Sensibilidad a la inflación.** El 10,7 % es la inflación de fin de 2027 que proyectan el Gobierno y el FMI. El FMI
  proyecta 15,8 % de promedio anual. Con ella, el resto del Estado perdería 14,6 % en términos reales, en lugar de 10,7 %;
  la inversión caería 33 % y las gobernaciones crecerían apenas 0,9 %. Las entidades que crecen más que la inflación
  bajarían de 200 a 141.

El repositorio calcula también el cambio por departamento y por municipio, que el artículo no usa.

## Correrlo

Requisitos: R 4.4 o más (probado con 4.6.0) y `pdftotext` (poppler: `brew install poppler` o `apt install poppler-utils`).

```bash
git clone https://github.com/con-chuwis/presupuesto-2027-quienes-ganan.git
cd presupuesto-2027-quienes-ganan
Rscript -e 'install.packages("renv"); renv::restore()'   # las versiones exactas de renv.lock
# o, sin renv: install.packages(c("digest", "dplyr", "jsonlite", "purrr", "readr", "stringr", "testthat", "tidyr"))

Rscript run.R                                          # corre todo con los datos incluidos, sin red (unos 30 s)
Rscript -e 'testthat::test_dir("tests/testthat")'      # pruebas
```

`run.R` verifica el sha256 de los 1.217 archivos originales de `datos/crudo/`, corre los pasos 01, 03, 04, 06 y 08 y
`cifras.R`, y compara las cifras con las del artículo. Falla si algún archivo no coincide con su sha256, si una validación
no se cumple o si alguna cifra difiere de la publicada. Los resultados se escriben en `datos/procesado/` (que en el
repositorio ya están calculados: si el cálculo es reproducible, `git status` queda limpio después de correr) y en `salida/`.

### Datos que no se regeneran por defecto

Algunos pasos parten de datos grandes o externos. Sus resultados ya vienen en el repositorio y `run.R` los usa tal cual:

| Paso | Qué hace | Cuándo corre | Resultado incluido |
|---|---|---|---|
| `02_clave_funcional.R` | Estructura funcional (COFOG) del presupuesto inicial 2025 de cada entidad, desde la base de gasto de Presupuesto Abierto (`gasto.parquet`, 128 MB, versión del 19-08-2026) | Solo si `PA_GASTO` apunta a ese archivo: `PA_GASTO=/ruta/gasto.parquet Rscript run.R`. Necesita el paquete `duckdb` | `datos/procesado/clave_funcional_2025.csv`, `departamento_entidad_2025.csv` |
| `05_poblacion.R` | Población por departamento, Censo 2024 (microdatos del INE, paquete `censosbo`) | Solo con `Rscript run.R --censo` | `datos/procesado/poblacion_2024.csv` |
| `08_municipios.R` (parte del INE) | Correspondencia entre los códigos del SIGEP y los municipios del INE, y población 2024 por municipio | Con `--censo` usa `censosbo`; sin esa opción, o si el paquete no está instalado, usa los dos CSV incluidos y solo recalcula `resultados/municipios.csv` | `datos/tipologia/municipios_sigep_ine.csv`, `datos/procesado/poblacion_municipios_2024.csv` |
| Ejecución 2016-2025 | Presupuestado, vigente y devengado por año, nivel y grupo de gasto, calculado sobre la misma base de Presupuesto Abierto | No se recalcula en este repositorio | `datos/historia/ejecucion.json` |

La ejecución histórica solo alimenta las cifras de contexto (`historia.*` en `salida/cifras.json`: la inversión en
proyectos se ejecutó en promedio 65 % de lo aprobado entre 2016 y 2025, y 51 % en 2025).

## Qué hay

| Ruta | Qué |
|---|---|
| `run.R` | Punto de entrada: verificar sha256 → pasos del análisis → concordancia |
| `analisis/01_leer_flujos.R` | Lee con `pdftotext` el flujo financiero institucional de cada entidad (Tomo II del SIGEP, 602 entidades en 2026 y 599 en 2027) → `datos/procesado/flujos_cuentas.csv.gz`, `entidades.csv` |
| `analisis/02_clave_funcional.R` | Estructura funcional 2025 de cada entidad (Presupuesto Abierto) |
| `analisis/03_tipologia.R` | Gasto consolidado de cada entidad y su reparto en las seis categorías funcionales → `entidad_anio.csv`, `gasto_funcional.csv` |
| `analisis/04_vigente_2026.R` | Presupuesto aprobado y vigente 2026 por entidad (reporte de ejecución del SIGEP) |
| `analisis/05_poblacion.R` | Población por departamento (Censo 2024) |
| `analisis/06_comparar.R` | Comparaciones 2026-2027 en nominal y real por función, rubro, entidad, grupo y departamento → `datos/procesado/resultados/`; comprueba los totales y el Cuadro N° 2 |
| `analisis/08_municipios.R` | Gasto por habitante de cada municipio y autonomía indígena → `resultados/municipios.csv` |
| `analisis/cifras.R` | Cada cifra del artículo, y las de contexto, con su clave → `salida/cifras.json` |
| `analisis/supuestos.R` | Inflación, tipo de cambio y totales oficiales que usan los scripts |
| `R/` | Funciones de `run.R` y las pruebas: manifiesto con sha256 y concordancia |
| `captura/sigep_tomo2.py` | Script (Python y Playwright) con que se bajaron los PDF del Tomo II; instrucciones en su cabecera |
| `datos/crudo/` | PDF originales del SIGEP (`sigep_pge2026/`, `sigep_pge2027/`: Tomo I y Tomo II de cada entidad; `historia/`: ejecución 2026) y `fuentes.csv`, con url, fecha de captura y sha256 de cada uno |
| `datos/tipologia/` | Decisiones de clasificación, con su motivo: categorías COFOG, fusiones de ministerios, claves manuales, Cuadro N° 2 y correspondencia de municipios |
| `datos/procesado/` | Tablas que producen los scripts (documentadas abajo) |
| `datos/historia/` | Ejecución 2016-2025 (ver arriba) |
| `datos/referencia/` | `cifras_articulo.csv`: las 382 cifras de referencia, calculadas con el análisis con que se escribió el artículo (clave, descripción, valor y redondeo) |
| `salida/` | `cifras.json` (cifras recalculadas) y `concordancia.csv` (la comparación) |
| `tests/testthat/` | Pruebas: totales, categorías, validaciones, concordancia y manifiesto |

### Las tablas de `datos/procesado/`

Montos en bolivianos corrientes, salvo `resultados/` (millones de bolivianos).

- `flujos_cuentas.csv.gz`: una fila por año, entidad y cuenta del flujo financiero (`cuenta`, `descripcion`, `importe`).
  Es lo que publica el SIGEP, sin cambios.
- `entidades.csv`: código, nombre en cada año y nivel institucional del SIGEP.
- `entidad_anio.csv`: una fila por año y entidad, con el gasto por rubro. `gasto` es el consolidado; las columnas
  `*_agregado` son el gasto sin consolidar. `excluida` marca las instituciones financieras que el análisis deja fuera.
- `gasto_funcional.csv`: el consolidado repartido por finalidad y función COFOG, con su `categoria`. Es un dato
  **asignado** (una estimación), no medido: ver el método.
- `aprobado_vigente_2026.csv`: presupuesto aprobado y vigente al 30-09-2026 por entidad.
- `resultados/*.csv`: las comparaciones 2026-2027, con variación nominal y real.

## Método

- **Fuente de cada entidad.** El flujo financiero institucional del Tomo II del SIGEP público, del PGE 2026 (Ley 1705) y
  del proyecto 2027 (PL 003/2026-2027, enviado a la Asamblea el 30-10-2026). Es el único reporte público que da el gasto
  programado de cada entidad en los dos años: los reportes por programa y por finalidad y función salen en cero.
- **Consolidación.** Gasto de cada entidad = gastos corrientes + gastos de capital − transferencias corrientes y de
  capital a otras entidades públicas − impuestos, regalías y tasas que paga (sobre todo YPFB). Así no se cuenta dos veces
  lo que gasta quien las recibe. Las amortizaciones de deuda y la compra de activos financieros no son gasto. El Banco
  Central de Bolivia y los fondos financieros públicos quedan fuera, como en el consolidado oficial. La misma regla para
  los dos años.
- **Nominal y real.** Real es en bolivianos de 2026: 2027 se divide entre 1,107 (inflación de 10,7 % del Cuadro N° 1 de la
  exposición de motivos). La sensibilidad usa 15,8 % (inflación promedio anual 2027, tabla 1 del informe del FMI, Country
  Report 26/259).
- **Tipología funcional.** Seis categorías sobre la clasificación de las funciones del gobierno (COFOG): Administración del
  Estado, Orden seguridad y justicia, Políticas sociales, Políticas económicas (incluye las empresas públicas),
  Obligaciones financieras (intereses) y Medio ambiente y bienes colectivos (`datos/tipologia/cofog_categorias.csv`).
- **Cómo se asigna la función.** Como el SIGEP no publica la función del gasto 2026 ni 2027, se reparte el gasto de cada
  entidad según la estructura funcional de su presupuesto inicial 2025 en Presupuesto Abierto del Ministerio de Economía.
  Excepciones: los intereses van a Obligaciones financieras; el TGN se reparte por sus cuentas (sus previsiones sin
  destino publicado forman una categoría propia); las entidades nuevas o que Presupuesto Abierto clasifica contra su
  mandato tienen una clave manual con su motivo (`datos/tipologia/entidades_manual.csv`).
- **Fusiones de ministerios.** Por los decretos supremos 5488 y 5675 pasan de 17 a 12. En 2027 el ministerio sucesor hereda
  la mezcla de funciones de sus predecesores, ponderada por su gasto 2026 (`datos/tipologia/fusiones.csv`).
- **Territorios.** El gasto por habitante de cada departamento usa el departamento donde está la mayor parte del
  presupuesto 2025 de cada entidad y la población del Censo 2024. Los municipios se cruzan con los códigos del INE
  (343 de 344 entidades; la autonomía de Challa no figura como municipio en el INE).

## Validaciones

Las comprueban los scripts (`stopifnot`) y las pruebas:

- La suma de las entidades (sin las financieras) es igual al gasto agregado del Tomo I del SIGEP, al millón, en 2026 y
  2027.
- Los 16 ministerios del Cuadro N° 2 de la exposición de motivos del proyecto coinciden al décimo de millón (gastos más
  usos de fondos), en los dos años: 32 de 32.
- 582 de 588 entidades de 2026 coinciden al boliviano con el "Ppto. Aprobado" del reporte de ejecución del SIGEP; las seis
  restantes difieren como máximo 3,4 %.
- El consolidado propio es 2,6 % (2026) y 1,0 % (2027) menor que el oficial, porque el oficial no elimina todos los
  impuestos y regalías entre entidades. El total de Bs 411.244 millones que circuló en la
  prensa es la suma de gastos y usos de fondos de todas las entidades sin consolidar; con esta base da Bs 411.120 millones.

## Concordancia

`datos/referencia/cifras_articulo.csv` guarda, para cada cifra, el valor con que se escribió el artículo y su redondeo
(1 decimal en porcentajes; enteros en millones de bolivianos o de dólares y en conteos). Son las cifras que cita el
artículo y otras de contexto que el artículo no usa (por departamento, por municipio, validaciones). `run.R` recalcula
todas y las compara: una cifra coincide si la diferencia no pasa de media unidad de la última cifra publicada (0,5 para
"Bs 247.407 millones"; 0,05 para "13,1 %") y, redondeada igual, es el mismo número. Resultado: 382 de
382, con diferencia cero.

## Límites

- **Presupuestado no es ejecutado.** Son techos de gasto. La inversión pública se ejecutó en promedio 65 % de lo aprobado
  entre 2016 y 2025 (51 % en 2025): parte de la caída de la inversión programada puede ser un sinceramiento.
- **La función se asigna por entidad**, con su estructura de 2025. Si una entidad cambió de prioridades por dentro, este
  método no lo ve: solo ve los cambios entre entidades.
- **Dólar.** El PGE 2026 se armó con el dólar a Bs 6,96 y el proyecto 2027 con unos Bs 12. Lo que se paga en dólares
  (intereses externos, importación de combustibles de YPFB) crece en bolivianos sin que cambie la política.
- **No se compara con el presupuesto vigente de 2026**, que ya incluye el reformulado (Ley 1755) y los saldos de caja del
  año anterior: a septiembre era 6,2 % mayor que el aprobado (las gobernaciones, 23,3 %, y los municipios, 19,9 %). Se
  usa solo como contexto.
- **Lectura de los PDF.** Si el SIGEP cambia el formato de sus reportes, `01_leer_flujos.R` falla en su control (en cada
  flujo, los totales de gastos corrientes y de capital tienen que cuadrar con la suma de sus partes).

## Captura de los PDF

Los PDF del Tomo II se bajaron el 10-12-2026 con `captura/sigep_tomo2.py`: un Chrome real, perfil temporal, sin cabeceras
propias, con pausas de 2 a 3,5 segundos entre acciones y a un ritmo bajo. No envía el nombre, el correo ni la dirección de
ninguna persona ni organización. Si el SIGEP se ve distinto en el futuro, el script puede necesitar ajustes. El Tomo I y
los demás reportes están en `datos/crudo/` con su url y su sha256.

## Fuentes

- Ministerio de Economía y Finanzas Públicas (MEFP), SIGEP público: Presupuesto General del Estado 2026 y 2027, Tomo I
  (flujo financiero del sector público) y Tomo II (flujo financiero institucional de cada entidad), y "Presupuesto y su
  Ejecución Gestión 2026" (<https://sigep.gob.bo/sigep_publico/>).
- MEFP, Presupuesto Abierto: gasto 2016-2025 por entidad, finalidad y función
  (<https://presupuestoabierto.economiayfinanzas.gob.bo>).
- Proyecto de ley PL 003/2026-2027 y su exposición de motivos (Cámara de Diputados de Bolivia).
- Instituto Nacional de Estadística (INE), Censo de Población y Vivienda 2024.
- Fondo Monetario Internacional, Bolivia: Country Report No. 26/259 (tabla 1, inflación proyectada).

## Licencia y cómo citar

El código, bajo [MIT](LICENSE). Los textos, las tablas derivadas, las tipologías y las cifras de referencia, bajo
[CC BY 4.0](LICENSE-datos). Los PDF de `datos/crudo/` son reportes públicos del SIGEP y conservan los términos de su
fuente.

Cómo citar: Con Chuwis, "Presupuesto 2027: ¿quiénes ganan y quiénes pierden?", 2026,
<https://github.com/con-chuwis/presupuesto-2027-quienes-ganan>.
