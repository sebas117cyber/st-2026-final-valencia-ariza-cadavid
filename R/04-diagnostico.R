# 04-diagnostico.R -------------------------------------------------------------
# Pruebas de raíz unitaria (OE2) y diagnóstico de residuos (OE3).
# Usa urca y tseries solo donde fable/feasts no tienen la prueba.
# ------------------------------------------------------------------------------

#' Pruebas ADF, PP y KPSS de una serie
#'
#' ADF con constante y rezagos elegidos por AIC (máximo 12) con urca; PP y KPSS
#' con feasts. ADF y PP tienen H0 de raíz unitaria; KPSS, de estacionariedad.
#'
#' @param x Vector numérico (sin NA).
#' @param nivel Nivel de significancia.
#' @return tibble con prueba, H0, estadístico, valor crítico (ADF) o valor p
#'   (PP y KPSS, acotado por feasts entre 0,01 y 0,1) y decisión.
pruebas_raiz_unitaria <- function(x, nivel = 0.05) {
  adf  <- urca::ur.df(x, type = "drift", lags = 12, selectlags = "AIC")
  tau  <- unname(adf@teststat[1, "tau2"])
  crit <- unname(adf@cval["tau2", "5pct"])
  pp   <- feasts::unitroot_pp(x)
  kpss <- feasts::unitroot_kpss(x)
  tibble::tibble(
    prueba      = c("ADF", "PP", "KPSS"),
    h0          = c("Raíz unitaria", "Raíz unitaria", "Estacionariedad"),
    estadistico = c(tau, unname(pp["pp_stat"]), unname(kpss["kpss_stat"])),
    valor_critico = c(crit, NA, NA),
    valor_p     = c(NA, unname(pp["pp_pvalue"]), unname(kpss["kpss_pvalue"])),
    rechaza_h0  = c(tau < crit, pp["pp_pvalue"] < nivel, kpss["kpss_pvalue"] < nivel)
  )
}

#' Prueba OCSB de raíz unitaria estacional
#'
#' Osborn, Chui, Smith y Birchenhall (1988), con la implementación de
#' forecast::ocsb.test(): rezagos aumentados elegidos por AIC (máximo 3) y valor
#' crítico al 5 % de forecast. H0: raíz unitaria estacional (tomar D = 1). Se
#' rechaza si el estadístico es menor que el valor crítico.
#'
#' @param x Vector numérico mensual (sin NA).
#' @param frecuencia Periodo estacional.
#' @return tibble de una fila con las mismas columnas que pruebas_raiz_unitaria().
prueba_ocsb <- function(x, frecuencia = 12) {
  o <- forecast::ocsb.test(stats::ts(x, frequency = frecuencia), lag.method = "AIC", maxlag = 3)
  tibble::tibble(
    prueba        = "OCSB",
    h0            = "Raíz unitaria estacional",
    estadistico   = unname(o$statistics),
    valor_critico = unname(o$critical),
    valor_p       = NA_real_,
    rechaza_h0    = unname(o$statistics < o$critical)
  )
}

#' Prueba de Zivot y Andrews de raíz unitaria con un quiebre
#'
#' Zivot y Andrews (1992), con urca::ur.za(). H0: raíz unitaria sin quiebre;
#' H1: estacionaria con un cambio de nivel en una fecha desconocida, que la
#' prueba estima. Sirve de contraste a ADF y PP, que pierden potencia con los
#' cambios de nivel de 2014 y 2017. Valor crítico al 5 % de Zivot y Andrews.
#'
#' @param x Vector numérico (sin NA).
#' @param rezagos Rezagos aumentados. ur.za() no los elige; por defecto (NULL) se
#'   usan los que elige por AIC el ADF de pruebas_raiz_unitaria() (máximo 12).
#' @param modelo "intercept" (cambio de nivel), "trend" o "both".
#' @return tibble de una fila con las columnas de pruebas_raiz_unitaria() más
#'   `rezagos` y `quiebre`, la posición estimada del quiebre en x.
prueba_zivot_andrews <- function(x, rezagos = NULL, modelo = "intercept") {
  if (is.null(rezagos)) {
    adf <- urca::ur.df(x, type = "drift", lags = 12, selectlags = "AIC")
    rezagos <- sum(grepl("^z\\.diff\\.lag", rownames(adf@testreg$coefficients)))
  }
  za <- urca::ur.za(x, model = modelo, lag = rezagos)
  tibble::tibble(
    prueba        = "Zivot-Andrews",
    h0            = "Raíz unitaria sin quiebre",
    estadistico   = unname(za@teststat),
    valor_critico = unname(za@cval[2]),
    valor_p       = NA_real_,
    rechaza_h0    = unname(za@teststat < za@cval[2]),
    rezagos       = as.integer(rezagos),
    quiebre       = as.integer(za@bpoint)
  )
}

#' Fuerza estacional de la descomposición STL y número de diferencias estacionales
#'
#' @param serie tsibble mensual.
#' @param variable Expresión de la variable (por ejemplo log(hurtos)).
#' @return tibble con la fuerza estacional (FE) y D sugerido (1 si FE >= 0,64).
fuerza_estacional <- function(serie, variable) {
  f <- fabletools::features(serie, {{ variable }}, feasts::feat_stl)
  tibble::tibble(fuerza_estacional = f$seasonal_strength_year,
                 D_sugerido = as.integer(f$seasonal_strength_year >= 0.64))
}

#' Diagnóstico de los residuos de un modelo
#'
#' @param e Residuos (innovaciones) del modelo.
#' @param K Número de parámetros AR y MA (se restan a los grados de libertad de Ljung-Box).
#' @param rezagos Rezagos de las pruebas de portmanteau.
#' @return tibble con prueba, H0, estadístico, grados de libertad y valor p.
diagnostico_residuos <- function(e, K, rezagos = 24) {
  lb <- stats::Box.test(e, lag = rezagos, type = "Ljung-Box", fitdf = K)
  ml <- stats::Box.test(e^2, lag = rezagos, type = "Ljung-Box")
  sw <- stats::shapiro.test(e)
  jb <- tseries::jarque.bera.test(e)
  tibble::tibble(
    prueba      = c("Ljung-Box", "McLeod-Li", "Shapiro-Wilk", "Jarque-Bera"),
    h0          = c("Residuos incorrelacionados", "Residuos al cuadrado incorrelacionados",
                    "Normalidad", "Normalidad"),
    estadistico = c(unname(lb$statistic), unname(ml$statistic), unname(sw$statistic),
                    unname(jb$statistic)),
    gl          = c(rezagos - K, rezagos, NA, 2),
    valor_p     = c(lb$p.value, ml$p.value, sw$p.value, jb$p.value)
  )
}

#' Residuos estandarizados con valor absoluto mayor que un umbral
#'
#' @param ajuste mable de una columna.
#' @param umbral Corte en desviaciones estándar.
#' @return tibble con mes, residuo estandarizado y valor observado.
atipicos_residuos <- function(ajuste, umbral = 3) {
  fabletools::augment(ajuste) |>
    tibble::as_tibble() |>
    dplyr::mutate(z = .innov / stats::sd(.innov, na.rm = TRUE)) |>
    dplyr::filter(abs(z) > umbral) |>
    dplyr::select(mes, hurtos, z)
}
