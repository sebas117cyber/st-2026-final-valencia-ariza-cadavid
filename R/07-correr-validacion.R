# 07-correr-validacion.R ---------------------------------------------------------
# Corre la validación de origen móvil del informe (OE4) con la serie real y
# devuelve todo lo que el informe lee. Las reglas se fijaron antes de correrla:
# 96 meses de entrenamiento inicial, 73 orígenes, h = 12, logaritmo, SARIMA
# (0,1,1)(0,0,1)12 con los atípicos de 2012 elegido en el entrenamiento inicial,
# y el criterio de respuesta (b) del informe. Requiere R/03-modelos.R,
# R/05-referentes.R y R/06-validacion.R.
# ------------------------------------------------------------------------------

#' Pronosticadores del diseño
#'
#' @param intervalos Si TRUE, el SARIMA, Holt-Winters y el naive estacional
#'   devuelven intervalos simulados.
#' @param R Trayectorias por tipo de intervalo.
#' @param covariable Si TRUE, agrega el SARIMA con desempleo (sin intervalos).
pronosticadores_diseno <- function(intervalos = FALSE, R = 1000, covariable = TRUE) {
  ao <- c("2012-09", "2012-11", "2012-12")
  lista <- list(
    sarima = function(e) pronosticar_sarima(e, ao = ao, intervalos = intervalos, R = R),
    holt_winters = function(e) pronosticar_ets(e, intervalos = intervalos, R = R),
    naive_estacional = function(e) pronosticar_naive_estacional(e, intervalos = intervalos, R = R),
    tendencia_lineal = function(e) pronosticar_recta_totales(e, n_w = 36)
  )
  if (covariable) {
    lista$sarima_desempleo <- function(e) pronosticar_sarima(e, ao = ao, covariable = "desempleo")
  }
  lista
}

#' Validación completa: ventana creciente con intervalos y ventana fija
#'
#' @param serie tsibble con `mes`, `hurtos` y `desempleo`.
#' @param R Trayectorias por tipo de intervalo en cada origen.
#' @param semilla Semilla de las simulaciones.
#' @return Lista con `creciente` y `fija` (salidas de validacion_origen_movil())
#'   y el tiempo de cómputo en minutos.
correr_validacion <- function(serie, R = 1000, semilla = 20261203) {
  set.seed(semilla)
  inicio <- Sys.time()
  creciente <- validacion_origen_movil(serie, pronosticadores_diseno(intervalos = TRUE, R = R))
  fija <- validacion_origen_movil(serie, pronosticadores_diseno(intervalos = FALSE),
                                  ventana = "fija")
  list(creciente = creciente, fija = fija, R = R, semilla = semilla,
       minutos = as.numeric(difftime(Sys.time(), inicio, units = "mins")))
}
