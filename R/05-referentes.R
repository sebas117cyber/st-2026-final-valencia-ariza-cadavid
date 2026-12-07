# 05-referentes.R --------------------------------------------------------------
# Pronosticadores del SARIMA y de los tres referentes para la validación (OE4).
# Todos reciben el entrenamiento (tsibble mensual con `mes` y `hurtos`) y
# devuelven una lista con `y_hat` (pronóstico de cada mes, h = 1, ..., 12) y
# `S_hat` (pronóstico del total de los 12 meses siguientes). La recta sobre
# totales solo pronostica el total, así que su `y_hat` es NULL. Con
# `intervalos = TRUE`, el naive estacional, Holt-Winters y el SARIMA devuelven
# además `intervalos`: límites al 80 y 95 % de cada mes y del total, gaussianos y
# por bootstrap, a partir de trayectorias simuladas.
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

#' Intervalos de cada mes y del total a partir de trayectorias simuladas
#'
#' Simula `R` trayectorias de los `h` meses con innovaciones gaussianas y otras
#' `R` remuestreando los residuos del ajuste (fabletools::generate), y toma los
#' cuantiles de cada mes y de su suma. Las trayectorias quedan en la escala de
#' los hurtos porque fable deshace la transformación.
#'
#' @param ajuste mable de una columna.
#' @param futuro tsibble con los meses que se pronostican (y sus regresores).
#' @param niveles Niveles de confianza, en porcentaje.
#' @param R Número de trayectorias por tipo.
#' @return tibble con tipo ("gaussiano" o "bootstrap"), nivel, objetivo ("mes" o
#'   "total"), h (NA en el total), inf y sup.
intervalos_simulados <- function(ajuste, futuro, niveles = c(80, 95), R = 1000) {
  h <- nrow(futuro)
  purrr::map_dfr(c(gaussiano = FALSE, bootstrap = TRUE), function(b) {
    sim <- fabletools::generate(ajuste, new_data = futuro, times = R, bootstrap = b) |>
      tibble::as_tibble() |>
      dplyr::arrange(.rep, mes)
    trayectorias <- matrix(sim$.sim, nrow = h)   # una columna por trayectoria
    purrr::map_dfr(niveles, function(n) {
      probs <- c(1 - n / 100, 1 + n / 100) / 2
      q_mes <- apply(trayectorias, 1, stats::quantile, probs = probs, names = FALSE)
      q_tot <- stats::quantile(colSums(trayectorias), probs = probs, names = FALSE)
      tibble::tibble(nivel = n, objetivo = c(rep("mes", h), "total"), h = c(seq_len(h), NA),
                     inf = c(q_mes[1, ], q_tot[1]), sup = c(q_mes[2, ], q_tot[2]))
    })
  }, .id = "tipo")
}

#' Naive estacional: repite el mes del año anterior
#'
#' @param entrenamiento tsibble con `hurtos`.
#' @param h Horizonte (a lo sumo 12, para no usar pronósticos de pronósticos).
#' @param intervalos Si TRUE, agrega los intervalos de intervalos_simulados().
#' @param R Trayectorias por tipo de intervalo.
pronosticar_naive_estacional <- function(entrenamiento, h = 12, intervalos = FALSE, R = 1000) {
  stopifnot(h <= 12)
  y <- entrenamiento$hurtos
  t0 <- length(y)
  y_hat <- y[t0 + seq_len(h) - 12]
  salida <- list(y_hat = y_hat, S_hat = sum(y_hat))
  if (intervalos) {
    ajuste <- fabletools::model(entrenamiento, snaive = fable::SNAIVE(hurtos))
    salida$intervalos <- intervalos_simulados(ajuste, tsibble::new_data(entrenamiento, n = h), R = R)
  }
  salida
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
pronosticar_ets <- function(entrenamiento, h = 12, lambda = 0, intervalos = FALSE, R = 1000) {
  box_cox <- fabletools::box_cox
  l <- resolver_lambda(lambda, entrenamiento$hurtos)
  lado_izq <- if (l == 0) "log(hurtos)" else sprintf("box_cox(hurtos, %.10g)", l)
  formula <- stats::as.formula(paste(lado_izq, '~ error("A") + trend("A") + season("A")'))
  environment(formula) <- environment()
  ajuste <- fabletools::model(entrenamiento, ets = fable::ETS(formula))
  y_hat <- fabletools::forecast(ajuste, h = h)$.mean
  salida <- list(y_hat = y_hat, S_hat = sum(y_hat))
  if (intervalos) {
    salida$intervalos <- intervalos_simulados(ajuste, tsibble::new_data(entrenamiento, n = h), R = R)
  }
  salida
}

#' SARIMA con intervenciones
#'
#' Regla de intervenciones en el origen móvil: una intervención entra al modelo
#' solo si su mes pertenece al entrenamiento (mes <= t0 y, con ventana fija,
#' mes >= primer mes de la ventana). En los meses
#' pronosticados, un atípico aditivo vale 0 y un cambio de nivel vale 1.
#'
#' @inheritParams pronosticar_ets
#' @param orden Vector c(p, d, q, P, D, Q).
#' @param ao,ls Meses ("AAAA-MM") de atípicos aditivos y cambios de nivel.
#' @param covariable Nombre de una columna del entrenamiento que entra como
#'   regresor (NULL: sin covariable). Sus valores futuros no se conocen en el
#'   origen: se pronostican con un ARIMA elegido por fable::ARIMA() sobre el
#'   entrenamiento de la covariable.
#' @param constante Si TRUE, incluye una constante (con d = 0, la media).
pronosticar_sarima <- function(entrenamiento, h = 12, orden = c(0, 1, 1, 0, 0, 1),
                               lambda = 0, ao = character(), ls = character(),
                               covariable = NULL, intervalos = FALSE, R = 1000,
                               constante = FALSE) {
  # Con ventana fija, una intervención anterior al primer mes del entrenamiento
  # sería una columna constante (0 si es AO, 1 si es LS) y se descarta.
  primer_mes <- min(entrenamiento$mes)
  ultimo_mes <- max(entrenamiento$mes)
  ao <- ao[tsibble::yearmonth(ao) >= primer_mes & tsibble::yearmonth(ao) <= ultimo_mes]
  ls <- ls[tsibble::yearmonth(ls) > primer_mes & tsibble::yearmonth(ls) <= ultimo_mes]
  datos <- agregar_intervenciones(entrenamiento, ao, ls)
  regresores <- c(if (length(ao)) paste0("ao_", gsub("-", "", ao)),
                  if (length(ls)) paste0("ls_", gsub("-", "", ls)), covariable)
  l <- resolver_lambda(lambda, entrenamiento$hurtos)
  ajuste <- ajustar_sarima(datos, orden, regresores, lambda = l, constante = constante)
  futuro <- tsibble::new_data(entrenamiento, n = h) |> agregar_intervenciones(ao, ls)
  if (!is.null(covariable)) {
    modelo_x <- fabletools::model(entrenamiento, x = fable::ARIMA(!!rlang::sym(covariable)))
    futuro[[covariable]] <- fabletools::forecast(modelo_x, h = h)$.mean
  }
  y_hat <- fabletools::forecast(ajuste, new_data = futuro)$.mean
  salida <- list(y_hat = y_hat, S_hat = sum(y_hat))
  if (intervalos) salida$intervalos <- intervalos_simulados(ajuste, futuro, R = R)
  salida
}
