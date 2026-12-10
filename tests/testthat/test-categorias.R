# Ninguna entidad con gasto puede quedar sin categoría funcional, y el reparto no pierde ni inventa gasto.
eco <- read_csv(file.path(PROC, "entidad_anio.csv"), show_col_types = FALSE) |> filter(!excluida)
fun <- read_csv(file.path(PROC, "gasto_funcional.csv"), show_col_types = FALSE)

test_that("no hay gasto sin clasificar", {
  expect_false(any(fun$categoria == "Sin clasificar"))
  expect_false(anyNA(fun$categoria))
})

test_that("toda entidad con gasto tiene reparto funcional", {
  con_gasto <- eco |> filter(abs(gasto) > 0) |> distinct(anio, codigo)
  sin <- anti_join(con_gasto, distinct(fun, anio, codigo), by = c("anio", "codigo"))
  expect_equal(nrow(sin), 0)
})

test_that("el reparto funcional suma el gasto consolidado de cada año", {
  a <- eco |> summarise(g = sum(gasto), .by = anio) |> arrange(anio)
  b <- fun |> summarise(g = sum(monto), .by = anio) |> arrange(anio)
  expect_lt(max(abs(a$g - b$g)), 1e6)
})

test_that("hay las seis categorías de la tipología y la de las previsiones del Tesoro", {
  cat <- unique(fun$categoria)
  esperadas <- read_csv(file.path(RAIZ, "datos", "tipologia", "cofog_categorias.csv"), show_col_types = FALSE,
                        col_types = cols(cofog = "c"))$categoria
  expect_true(all(esperadas %in% cat))
  expect_true("Obligaciones financieras" %in% cat)
  expect_true("Previsiones del TGN sin destino publicado" %in% cat)
})
