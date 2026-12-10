# Cada cifra recalculada tiene que ser la del artículo: la diferencia con el valor de referencia no puede pasar de media
# unidad de la última cifra publicada.
test_that("las cifras recalculadas concuerdan con las publicadas", {
  cc <- concordancia(leer_cifras(file.path(RAIZ, "salida", "cifras.json")),
                     leer_referencia(file.path(RAIZ, "datos", "referencia", "cifras_articulo.csv")))
  expect_false(anyNA(cc$valor_r))
  expect_gt(nrow(cc), 100)
  for (i in seq_len(nrow(cc))) {
    expect_true(cc$coincide[i], info = sprintf("%s: referencia %s, recalculado %s", cc$clave[i], cc$valor_referencia[i],
                                               cc$valor_r[i]))
  }
})

test_that("la comparación detecta una cifra que cambió", {
  ref <- data.frame(clave = "a", descripcion = "", unidad = "%", publicado = "13,1", decimales = 1L, valor = 13.11)
  expect_true(concordancia(data.frame(clave = "a", valor = 13.12), ref)$coincide)
  expect_false(concordancia(data.frame(clave = "a", valor = 13.2), ref)$coincide)
  expect_false(concordancia(data.frame(clave = "b", valor = 13.11), ref)$coincide)
  expect_equal(leer_publicado(c("247.407", "13,1", "-2,3")), c(247407, 13.1, -2.3))
})
