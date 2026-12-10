# Las validaciones que imprime el análisis, con sus cifras.
test_that("los ministerios coinciden con el Cuadro N° 2 de la exposición de motivos (32 de 32)", {
  c2 <- read_csv(file.path(PROC, "resultados", "validacion_cuadro2.csv"), show_col_types = FALSE)
  expect_equal(nrow(c2), 32)
  expect_true(all(abs(c2$dif) < 0.1))
})

test_that("582 de 588 entidades coinciden al boliviano con el presupuesto aprobado del reporte de ejecución", {
  x <- leer_cifras(file.path(RAIZ, "salida", "cifras.json"))
  v <- function(k) x$valor[x$clave == k]
  expect_equal(v("validacion.aprobado.cruzadas"), 588)
  expect_equal(v("validacion.aprobado.coinciden"), 582)
  expect_lt(v("validacion.aprobado.max_pct"), 4)
})

test_that("las entidades de 2026 y 2027 son 602 y 599", {
  x <- leer_cifras(file.path(RAIZ, "salida", "cifras.json"))
  expect_equal(x$valor[x$clave == "entidades.2026"], 602)
  expect_equal(x$valor[x$clave == "entidades.2027"], 599)
})
