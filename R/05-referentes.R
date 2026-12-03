# 05-referentes.R --------------------------------------------------------------
# Pronosticadores del SARIMA y de los tres referentes para la validación (OE4).
# Todos reciben el entrenamiento (tsibble mensual con `mes` y `hurtos`) y
# devuelven una lista con `y_hat` (pronóstico de cada mes, h = 1, ..., 12) y
# `S_hat` (pronóstico del total de los 12 meses siguientes). La recta sobre
# totales solo pronostica el total, así que su `y_hat` es NULL.
# Requiere R/03-modelos.R (ajustar_sarima, agregar_intervenciones).
# ------------------------------------------------------------------------------

#' Totales de 12 meses móviles
#'
#' @param y Vector mensual.
#' @return Vector de la misma longitud con M_t = y_t + ... + y_{t-11} (NA en t < 12).
totales_moviles <- function(y) {
  as.numeric(stats::filter(y, rep(1, 12), sides = 1))
}

#' Resuelve lambda: un número fijo o una función del entrenamiento
#'
#' @param lambda Número, o función que recibe el vector de hurtos y devuelve lambda
#'   (por ejemplo, para reestimar Guerrero en cada origen).
#' @param y Hurtos del entrenamiento.
resolver_lambda <- function(lambda, y) {
  if (is.function(lambda)) lambda(y) else lambda
}

#' Naive estacional: repite el mes del año anterior
#'
#' @param entrenamiento tsibble con `hurtos`.
#' @param h Horizonte (a lo sumo 12, para no usar pronósticos de pronósticos).
pronosticar_naive_estacional <- function(entrenamiento, h = 12) {
  stopifnot(h <= 12)
  y <- entrenamiento$hurtos
  t0 <- length(y)
  y_hat <- y[t0 + seq_len(h) - 12]
  list(y_hat = y_hat, S_hat = sum(y_hat))
}

#' Tendencia lineal sobre totales de 12 meses móviles (práctica actuarial)
#'
#' Ajusta por mínimos cuadrados M_t = k0 + k1 t con los últimos `n_w` totales y
#' proyecta el total a t0 + 12.
#'
#' @inheritParams pronosticar_naive_estacional
#' @param n_w Número de totales de la ventana (36 en el diseño).
pronosticar_recta_totales <- function(entrenamiento, h = 12, n_w = 36) {
  stopifnot(h == 12)
  M <- totales_moviles(entrenamiento$hurtos)
  t0 <- length(M)
  t <- (t0 - n_w + 1):t0
  if (anyNA(M[t])) stop("Hacen falta al menos n_w + 11 meses de entrenamiento.", call. = FALSE)
  k <- stats::coef(stats::lm(M[t] ~ t))
  list(y_hat = NULL, S_hat = unname(k[1] + k[2] * (t0 + 12)))
}

#' Holt-Winters aditivo sin amortiguar, ETS(A,A,A), sobre la serie transformada
#'
#' Parámetros por máxima verosimilitud en espacio de estados (fable::ETS). El
#' pronóstico es la media con corrección de sesgo de la transformación inversa
#' (`.mean` de fable), no la mediana.
#'
#' @inheritParams pronosticar_naive_estacional
#' @param lambda Ver resolver_lambda().
pronosticar_ets <- function(entrenamiento, h = 12, lambda = 0) {
  box_cox <- fabletools::box_cox
  l <- resolver_lambda(lambda, entrenamiento$hurtos)
  lado_izq <- if (l == 0) "log(hurtos)" else sprintf("box_cox(hurtos, %.10g)", l)
  formula <- stats::as.formula(paste(lado_izq, '~ error("A") + trend("A") + season("A")'))
  environment(formula) <- environment()
  ajuste <- fabletools::model(entrenamiento, ets = fable::ETS(formula))
  y_hat <- fabletools::forecast(ajuste, h = h)$.mean
  list(y_hat = y_hat, S_hat = sum(y_hat))
}

#' SARIMA con intervenciones
#'
#' Regla de intervenciones en el origen móvil: una intervención entra al modelo
#' solo si su mes ya pertenece al entrenamiento (mes <= t0). En los meses
#' pronosticados, un atípico aditivo vale 0 y un cambio de nivel vale 1.
#'
#' @inheritParams pronosticar_ets
#' @param orden Vector c(p, d, q, P, D, Q).
#' @param ao,ls Meses ("AAAA-MM") de atípicos aditivos y cambios de nivel.
pronosticar_sarima <- function(entrenamiento, h = 12, orden = c(0, 1, 1, 0, 0, 1),
                               lambda = 0, ao = character(), ls = character()) {
  ultimo_mes <- max(entrenamiento$mes)
  ao <- ao[tsibble::yearmonth(ao) <= ultimo_mes]
  ls <- ls[tsibble::yearmonth(ls) <= ultimo_mes]
  datos <- agregar_intervenciones(entrenamiento, ao, ls)
  regresores <- c(if (length(ao)) paste0("ao_", gsub("-", "", ao)),
                  if (length(ls)) paste0("ls_", gsub("-", "", ls)))
  l <- resolver_lambda(lambda, entrenamiento$hurtos)
  ajuste <- ajustar_sarima(datos, orden, regresores, lambda = l)
  futuro <- tsibble::new_data(entrenamiento, n = h) |> agregar_intervenciones(ao, ls)
  y_hat <- fabletools::forecast(ajuste, new_data = futuro)$.mean
  list(y_hat = y_hat, S_hat = sum(y_hat))
}
