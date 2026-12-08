# Pruebas de R/08-entrega.R
for (f in c("02-limpieza.R", "03-modelos.R", "05-referentes.R", "08-entrega.R")) {
  source(here::here("R", f), encoding = "UTF-8")
}

test_that("el naive estacional entrega factor 1 y el horizonte solo recorta la tabla mensual", {
  set.seed(1)
  serie <- leer_serie_procesada()
  p <- pronostico_entrega(serie, "2024-12", horizonte = 3, R = 200)
  expect_equal(nrow(p$mensual), 3)
  expect_equal(p$M, sum(serie$hurtos[serie$mes > tsibble::yearmonth("2023-12") &
                                       serie$mes <= tsibble::yearmonth("2024-12")]))
  naive <- p$totales[p$totales$metodo == "naive_estacional", ]
  expect_equal(naive$factor, 1)
  expect_true(all(p$totales$inf_95 <= p$totales$inf_80 & p$totales$sup_80 <= p$totales$sup_95))
  expect_match(lectura_entrega(p), "Factor de tendencia recomendado: 1")
  expect_error(pronostico_entrega(serie, "2017-12"), "96 meses")
})
