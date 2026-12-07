# Pruebas de R/02-limpieza.R
source(here::here("R", "02-limpieza.R"), encoding = "UTF-8")

registros_prueba <- tibble::tibble(
  municipio     = c("Medellín (CT)", "Medellín (CT)", "Medellín (CT)", "Bello", "Medellín (CT)"),
  tipo_de_hurto = c(rep("ARTÍCULO 239. HURTO AUTOMOTORES", 4), "ARTÍCULO 239. HURTO MOTOCICLETAS"),
  fecha_hecho   = as.Date(c("2011-01-05", "2011-01-20", "2011-03-02", "2011-02-10", "2011-02-11")),
  cantidad      = c(1L, 1L, 1L, 1L, 1L)
)

test_that("cuenta por mes del hecho y rellena con cero los meses sin registros", {
  s <- construir_serie_mensual(registros_prueba, desde = "2011-01", hasta = "2011-04")
  expect_s3_class(s, "tbl_ts")
  expect_equal(s$hurtos, c(2L, 0L, 1L, 0L))
})

test_that("filtra municipio y tipo de hurto", {
  s <- construir_serie_mensual(registros_prueba, municipio = "Bello",
                               desde = "2011-01", hasta = "2011-03")
  expect_equal(s$hurtos, c(0L, 1L, 0L))
})

test_that("la participación por municipio suma 1 y respeta tipo y periodo", {
  p <- participacion_municipios(registros_prueba, desde = "2011-01", hasta = "2011-02")
  expect_equal(p$municipio, c("Medellín (CT)", "Bello"))
  expect_equal(p$hurtos, c(2L, 1L))
  expect_equal(sum(p$proporcion), 1)
  expect_true(all(p$valle_aburra))
  # marzo queda fuera del periodo y la motocicleta de febrero no es automotor
  expect_equal(sum(p$hurtos), 3L)
})

test_that("guardar y leer la serie la devuelve igual", {
  s    <- construir_serie_mensual(registros_prueba, desde = "2011-01", hasta = "2011-04")
  ruta <- tempfile(fileext = ".csv")
  guardar_serie(s, ruta)
  expect_equal(leer_serie_procesada(ruta)$hurtos, s$hurtos)
})

test_that("lee la tasa de desempleo de Medellín A.M. del anexo versionado y la fecha por el último mes del trimestre", {
  d <- leer_desempleo_geih(here::here("datos", "crudos", "anex-GEIH-oct2026.xlsx"))
  expect_s3_class(d, "tbl_ts")
  expect_equal(range(d$mes), tsibble::yearmonth(c("2007-03", "2026-10")))
  expect_false(anyNA(d$desempleo))
  expect_equal(nrow(d), 236)
  # agosto a octubre de 2026, según el anexo publicado el 30 de noviembre de 2026
  expect_equal(d$desempleo[d$mes == tsibble::yearmonth("2026-10")], 7.4254, tolerance = 1e-4)
  expect_error(leer_desempleo_geih(here::here("datos", "crudos", "anex-GEIH-oct2026.xlsx"),
                                   ciudad = "Ciudad inexistente"), "única fila")
})

test_that("unir la covariable falla si falta algún mes", {
  s <- construir_serie_mensual(registros_prueba, desde = "2011-01", hasta = "2011-04")
  x <- tsibble::tsibble(mes = tsibble::yearmonth("2011-01") + 0:2, desempleo = 1:3, index = mes)
  expect_error(unir_covariable(s, x), "1 meses")
  x4 <- tsibble::tsibble(mes = tsibble::yearmonth("2011-01") + 0:5, desempleo = 1:6, index = mes)
  expect_equal(unir_covariable(s, x4)$desempleo, 1:4)
})

test_that("todo municipio con hurtos tiene polígono en GADM y no se pierden hurtos", {
  participacion <- readr::read_csv(here::here("datos", "procesados", "participacion_municipios_autos.csv"),
                                   show_col_types = FALSE)
  mapa <- mapa_participacion(participacion)
  expect_equal(nrow(mapa), 125)
  expect_equal(sum(mapa$hurtos, na.rm = TRUE), sum(participacion$hurtos))
  expect_error(mapa_participacion(tibble::tibble(municipio = "Gotham", hurtos = 1, proporcion = 1)),
               "sin polígono")
})
