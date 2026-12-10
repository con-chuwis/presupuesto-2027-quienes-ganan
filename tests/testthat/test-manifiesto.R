# Los archivos originales son los que se bajaron del SIGEP.
test_that("cada archivo de datos/crudo/ tiene el sha256 del manifiesto", {
  v <- verificar_manifiesto(file.path(RAIZ, "datos", "crudo"))
  expect_gt(nrow(v), 1000)
  expect_true(all(v$existe))
  expect_true(all(v$ok))
})

test_that("hay un flujo por cada entidad de la lista del SIGEP", {
  for (anio in 2026:2027) {
    d <- file.path(RAIZ, "datos", "crudo", paste0("sigep_pge", anio), "tomo2")
    ent <- jsonlite::fromJSON(file.path(d, "entidades.json"))
    expect_true(all(file.exists(file.path(d, sprintf("flujo_%d.pdf", ent$codigo)))), info = anio)
  }
})
