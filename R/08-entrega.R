# 08-entrega.R ------------------------------------------------------------------
# Pronóstico que se entrega al área actuarial (OE5), común al informe y a la
# aplicación Shiny. La validación recomienda el naive estacional para el total de
# doce meses (factor de tendencia 1); el SARIMA elegido se entrega como
# complemento mes a mes. Requiere R/03-modelos.R y R/05-referentes.R.
# ------------------------------------------------------------------------------

#' Pronóstico de entrega en una fecha de corte
#'
#' Reestima el SARIMA(0,1,1)(0,0,1)12 en logaritmos con los atípicos de 2012 con
#' los datos hasta la fecha de corte, sin cambiar su especificación, y simula
#' los intervalos del naive estacional y del SARIMA. El total y el factor de
#' tendencia son siempre de los doce meses siguientes, porque ese es el periodo
#' de vigencia de la tarifa; `horizonte` solo recorta la tabla mensual.
#'
#' @param serie tsibble mensual con `mes` y `hurtos`.
#' @param fecha_corte Último mes observado ("AAAA-MM").
#' @param horizonte Meses del pronóstico mensual (1 a 12).
#' @param tipo Intervalo, "bootstrap" o "gaussiano"; la validación eligió bootstrap.
#' @param R Trayectorias simuladas por método.
#' @return Lista con `corte`, `M` (total de los doce meses hasta el corte),
#'   `mensual` (SARIMA: mes, h, pronóstico y límites al 80 y 95 %), `totales`
#'   (una fila por método con el total, el factor y sus límites al 80 y 95 %),
#'   `coeficientes` del SARIMA y `observado` (la serie hasta el corte).
pronostico_entrega <- function(serie, fecha_corte, horizonte = 12,
                               tipo = c("bootstrap", "gaussiano"), R = 5000) {
  tipo <- match.arg(tipo)
  stopifnot(horizonte >= 1, horizonte <= 12)
  corte <- tsibble::yearmonth(fecha_corte)
  datos <- dplyr::filter(serie, mes <= corte)
  if (nrow(datos) < 96) stop("Hacen falta al menos 96 meses hasta la fecha de corte.", call. = FALSE)
  ao <- c("2012-09", "2012-11", "2012-12")
  sarima <- pronosticar_sarima(datos, h = 12, ao = ao, intervalos = TRUE, R = R)
  naive <- pronosticar_naive_estacional(datos, h = 12, intervalos = TRUE, R = R)
  M <- sum(utils::tail(datos$hurtos, 12))
  meses <- tsibble::new_data(datos, n = 12)$mes

  limites <- function(iv, objetivo_) {
    iv |>
      dplyr::filter(tipo == .env$tipo, objetivo == objetivo_) |>
      tidyr::pivot_wider(id_cols = h, names_from = nivel, values_from = c(inf, sup))
  }
  mensual <- tibble::tibble(mes = meses, h = 1:12, pronostico = sarima$y_hat) |>
    dplyr::left_join(limites(sarima$intervalos, "mes"), by = "h") |>
    dplyr::filter(h <= horizonte)
  totales <- dplyr::bind_rows(
    naive_estacional = dplyr::bind_cols(total = naive$S_hat, limites(naive$intervalos, "total")),
    sarima = dplyr::bind_cols(total = sarima$S_hat, limites(sarima$intervalos, "total")),
    .id = "metodo"
  ) |>
    dplyr::select(-h) |>
    dplyr::mutate(factor = total / M,
                  dplyr::across(c(inf_80, sup_80, inf_95, sup_95), \(x) x / M, .names = "factor_{.col}"))
  coeficientes <- fabletools::tidy(ajustar_sarima(agregar_intervenciones(datos, ao = ao),
                                                  c(0, 1, 1, 0, 0, 1), paste0("ao_", gsub("-", "", ao))))
  list(corte = corte, M = M, mensual = mensual, totales = totales, tipo = tipo,
       coeficientes = coeficientes, observado = datos)
}

#' Lectura en texto del pronóstico de entrega
#'
#' @param p Salida de pronostico_entrega().
#' @return Cadena con la recomendación y la lectura del intervalo del SARIMA.
lectura_entrega <- function(p) {
  f <- function(x, d = 0) format(round(x, d), big.mark = " ", decimal.mark = ",", nsmall = d)
  n <- p$totales[p$totales$metodo == "naive_estacional", ]
  s <- p$totales[p$totales$metodo == "sarima", ]
  contiene_1 <- s$factor_inf_95 <= 1 && 1 <= s$factor_sup_95
  meses <- c("enero", "febrero", "marzo", "abril", "mayo", "junio", "julio", "agosto",
             "septiembre", "octubre", "noviembre", "diciembre")
  corte <- as.Date(p$corte)
  paste0(
    "Factor de tendencia recomendado: 1. En los doce meses hasta ",
    meses[as.integer(format(corte, "%m"))], " de ", format(corte, "%Y"),
    " hubo ", f(p$M), " hurtos, y el naive estacional pronostica el mismo total para los doce ",
    "meses siguientes (intervalo al 95 %: ", f(n$inf_95), " a ", f(n$sup_95), " hurtos). ",
    "En la validación fue tan preciso en el total como el SARIMA y más preciso que la tendencia lineal. ",
    "Como complemento, el SARIMA pronostica ", f(s$total), " hurtos, un factor de ", f(s$factor, 3),
    " con intervalo al 95 % de ", f(s$factor_inf_95, 2), " a ", f(s$factor_sup_95, 2), ". ",
    if (contiene_1) {
      "Ese intervalo contiene el 1: el SARIMA no distingue el próximo año del anterior, que es lo mismo que supone el naive estacional. "
    } else {
      "Ese intervalo no contiene el 1: el SARIMA sí anticipa un cambio frente al año anterior, aunque en la validación no fue más preciso en el total que el naive estacional. "
    },
    "Use el pronóstico mensual del SARIMA para el seguimiento mes a mes, no para cambiar el factor."
  )
}
