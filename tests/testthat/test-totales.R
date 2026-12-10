# La suma de las entidades tiene que cuadrar con los totales oficiales del Tomo I del SIGEP.
eco <- read_csv(file.path(PROC, "entidad_anio.csv"), show_col_types = FALSE)

test_that("el gasto agregado de las entidades es el del Tomo I, al millón", {
  agr <- eco |> filter(!excluida) |>
    summarise(a = sum(gasto_corriente_agregado + gasto_capital_agregado), .by = anio) |> arrange(anio)
  expect_lt(max(abs(agr$a - OFICIAL_AGREGADO)), 1e6)
})

test_that("el consolidado propio es algo menor que el oficial, no mayor ni muy distinto", {
  prop <- eco |> filter(!excluida) |> summarise(g = sum(gasto), .by = anio) |> arrange(anio)
  dif <- 100 * (prop$g / OFICIAL_CONSOLIDADO - 1)
  expect_true(all(dif < 0 & dif > -4))
})

test_that("las instituciones financieras están fuera del análisis", {
  expect_true(all(eco$excluida[eco$nivel %in% c("INSFINOBAN", "INSFINOBANREG", "IFB")]))
  expect_equal(sum(eco$excluida[eco$anio == 2027]), 5)
})
