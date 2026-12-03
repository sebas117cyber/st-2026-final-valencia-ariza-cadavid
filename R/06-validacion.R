# 06-validacion.R --------------------------------------------------------------
# Validación de origen móvil (OE4): errores por horizonte y del total anual,
# MASE, pruebas de Diebold y Mariano (con corrección HLN) y de Clark y West, y
# el criterio de respuesta declarado en el informe. Requiere R/05-referentes.R
# (totales_moviles).
# ------------------------------------------------------------------------------

#' Escalador del MASE por horizonte: MAE del naive estacional en el entrenamiento
#'
#' @param y Vector mensual completo.
#' @param t0 Último mes del entrenamiento.
escalador_mensual <- function(y, t0) {
  mean(abs(y[13:t0] - y[1:(t0 - 12)]))
}

#' Escalador del MASE del total: MAE del naive estacional del total en el entrenamiento
#'
#' q^S = promedio de |M_t - M_{t-12}| para t = 24, ..., t0.
#' @inheritParams escalador_mensual
escalador_total <- function(y, t0) {
  M <- totales_moviles(y[seq_len(t0)])
  mean(abs(M[24:t0] - M[12:(t0 - 12)]))
}

#' Validación de origen móvil con orígenes fijos para todos los métodos
#'
#' En cada origen t0 = n0, ..., n0 + N - 1, cada método se estima con los meses
#' 1, ..., t0 (ventana creciente) o t0 - n0 + 1, ..., t0 (ventana fija de n0
#' meses) y pronostica t0 + 1, ..., t0 + h. Todos los métodos usan los mismos
#' orígenes y horizontes. Los escaladores del MASE se calculan con los meses
#' 1, ..., t0 en las dos ventanas, para que el MASE solo cambie por los
#' pronósticos.
#'
#' @param serie tsibble mensual con `mes` y `hurtos`.
#' @param pronosticadores Lista con nombre de funciones(entrenamiento) que
#'   devuelven list(y_hat, S_hat) y, opcionalmente, `intervalos`, como las de
#'   R/05-referentes.R.
#' @param n0 Meses del primer entrenamiento (96 en el diseño).
#' @param N Número de orígenes; por defecto, todos los posibles (73 con T = 180).
#' @param h Horizonte (12).
#' @param ventana "creciente" o "fija".
#' @return Lista con `horizontes` (una fila por método, origen y h), `totales`
#'   (una fila por método y origen) e `intervalos` (una fila por método, origen,
#'   tipo, nivel y objetivo, con el valor observado y si quedó cubierto).
validacion_origen_movil <- function(serie, pronosticadores, n0 = 96, N = NULL, h = 12,
                                    ventana = c("creciente", "fija")) {
  ventana <- match.arg(ventana)
  y <- serie$hurtos
  if (is.null(N)) N <- length(y) - n0 - h + 1
  if (n0 + N - 1 + h > length(y)) stop("La serie no alcanza para N orígenes con horizonte h.", call. = FALSE)
  if (is.null(names(pronosticadores)) || any(names(pronosticadores) == "")) {
    stop("Cada pronosticador necesita un nombre.", call. = FALSE)
  }
  por_origen <- purrr::map(n0:(n0 + N - 1), function(t0) {
    inicio <- if (ventana == "fija") t0 - n0 + 1 else 1
    entrenamiento <- serie[inicio:t0, ]
    observado <- y[t0 + seq_len(h)]
    q <- escalador_mensual(y, t0)
    q_S <- escalador_total(y, t0)
    purrr::imap(pronosticadores, function(f, metodo) {
      p <- f(entrenamiento)
      y_hat <- if (is.null(p$y_hat)) rep(NA_real_, h) else p$y_hat
      intervalos <- NULL
      if (!is.null(p$intervalos)) {
        intervalos <- p$intervalos |>
          dplyr::mutate(metodo = metodo, t0 = t0, mes_origen = serie$mes[t0], .before = 1) |>
          dplyr::mutate(observado = ifelse(objetivo == "total", sum(observado), observado[h]),
                        cubre = inf <= observado & observado <= sup)
      }
      list(
        horizontes = tibble::tibble(metodo = metodo, t0 = t0, mes_origen = serie$mes[t0],
                                    h = seq_len(h), y = observado, y_hat = y_hat,
                                    e = observado - y_hat, q = q),
        totales = tibble::tibble(metodo = metodo, t0 = t0, mes_origen = serie$mes[t0],
                                 S = sum(observado), S_hat = p$S_hat,
                                 e_S = sum(observado) - p$S_hat, q_S = q_S,
                                 M = sum(y[(t0 - 11):t0])),
        intervalos = intervalos
      )
    })
  })
  planos <- purrr::list_flatten(por_origen)
  list(horizontes = dplyr::bind_rows(purrr::map(planos, "horizontes")),
       totales    = dplyr::bind_rows(purrr::map(planos, "totales")),
       intervalos = dplyr::bind_rows(purrr::map(planos, "intervalos")),
       ventana    = ventana)
}

#' Excluye los orígenes cuyo horizonte incluye algún mes de un año
#'
#' Con h = 12, el horizonte de t0 toca 2020 si t0 va de enero de 2019 a
#' noviembre de 2020.
#'
#' @inheritParams resumen_validacion
#' @param anio Año que se excluye (2020, por el aislamiento obligatorio).
#' @param h Horizonte.
excluir_origenes <- function(validacion, anio = 2020, h = 12) {
  origenes <- tsibble::yearmonth(unique(validacion$totales$mes_origen))
  toca <- vapply(seq_along(origenes), function(i) {
    any(lubridate::year(as.Date(origenes[i] + seq_len(h))) == anio)
  }, logical(1))
  quitar <- origenes[toca]
  for (parte in c("horizontes", "totales", "intervalos")) {
    if (!is.null(validacion[[parte]]) && nrow(validacion[[parte]])) {
      validacion[[parte]] <- dplyr::filter(validacion[[parte]], !mes_origen %in% quitar)
    }
  }
  validacion
}

#' Cobertura empírica de los intervalos, con su error estándar
#'
#' La cobertura de cada método, tipo, nivel y objetivo es la proporción de
#' orígenes en que el valor observado cae en el intervalo. El error estándar
#' ingenuo supone orígenes independientes, sqrt(p (1 - p) / N); el robusto usa
#' la varianza de largo plazo de los indicadores de cobertura con pesos de
#' Bartlett y h - 1 rezagos (11 para el total), porque orígenes a menos de h
#' meses comparten meses.
#'
#' @inheritParams resumen_validacion
#' @param por_horizonte Si FALSE, la cobertura mensual se resume sobre los 12
#'   horizontes, con el error robusto de 11 rezagos sobre el promedio por origen.
cobertura <- function(validacion, por_horizonte = FALSE) {
  iv <- validacion$intervalos
  if (!por_horizonte) {
    iv <- iv |>
      dplyr::group_by(metodo, tipo, nivel, objetivo, t0) |>
      dplyr::summarise(cubre = mean(cubre), .groups = "drop") |>
      dplyr::mutate(h = ifelse(objetivo == "total", NA_integer_, 0L))
  }
  rezagos <- function(k) if (is.na(k) || k == 0) 11 else k - 1
  iv |>
    dplyr::arrange(t0) |>
    dplyr::group_by(metodo, tipo, nivel, objetivo, h) |>
    dplyr::summarise(
      cobertura = mean(cubre),
      N = dplyr::n(),
      ee_ingenuo = sqrt(cobertura * (1 - cobertura) / N),
      ee_robusto = sqrt(max(varianza_hac(cubre, min(rezagos(dplyr::first(h)), N - 1), "bartlett"),
                            0) / N),
      .groups = "drop"
    )
}

#' MASE del total y por horizonte, y RMSE por horizonte
#'
#' @param validacion Salida de validacion_origen_movil().
#' @return Lista con `total` (MASE_S por método) y `horizontes` (MASE_h y RMSE_h).
resumen_validacion <- function(validacion) {
  list(
    total = validacion$totales |>
      dplyr::group_by(metodo) |>
      dplyr::summarise(mase_total = mean(abs(e_S) / q_S), N = dplyr::n(), .groups = "drop"),
    horizontes = validacion$horizontes |>
      dplyr::filter(!is.na(y_hat)) |>
      dplyr::group_by(metodo, h) |>
      dplyr::summarise(mase = mean(abs(e) / q), rmse = sqrt(mean(e^2)), .groups = "drop")
  )
}

#' Varianza de largo plazo de una serie (estimador HAC)
#'
#' V = gamma(0) + 2 sum_{v=1}^{L} w_v gamma(v), con autocovarianzas de divisor N.
#'
#' @param x Vector numérico.
#' @param L Rezago máximo.
#' @param pesos "rectangular" (w_v = 1) o "bartlett" (w_v = 1 - v / (L + 1), Newey y West).
varianza_hac <- function(x, L, pesos = c("rectangular", "bartlett")) {
  pesos <- match.arg(pesos)
  N <- length(x)
  d <- x - mean(x)
  gamma <- vapply(0:L, function(v) sum(d[(1 + v):N] * d[1:(N - v)]) / N, numeric(1))
  w <- if (pesos == "rectangular") rep(1, L) else 1 - seq_len(L) / (L + 1)
  gamma[1] + 2 * sum(w * gamma[-1])
}

#' Prueba de Diebold y Mariano con la corrección de Harvey, Leybourne y Newbold
#'
#' delta = perdida_a - perdida_b; H1: E(delta) < 0 (el método a es más preciso).
#' Varianza rectangular con h - 1 rezagos; si sale no positiva, pesos de Bartlett.
#'
#' @param perdida_a,perdida_b Pérdidas por origen, en el mismo orden.
#' @param h Horizonte del pronóstico (12 para el total).
#' @return tibble con DM, DM* (HLN), valor p unilateral con t_{N-1}, la varianza
#'   usada, la media de delta y su error estándar.
prueba_dm <- function(perdida_a, perdida_b, h) {
  delta <- perdida_a - perdida_b
  N <- length(delta)
  L <- h - 1
  V <- varianza_hac(delta, L, "rectangular")
  tipo <- "rectangular"
  if (V <= 0) {
    V <- varianza_hac(delta, L, "bartlett")
    tipo <- "Bartlett"
  }
  dm <- mean(delta) / sqrt(V / N)
  dm_hln <- dm * sqrt((N + 1 - 2 * h + h * (h - 1) / N) / N)
  tibble::tibble(dm = dm, dm_hln = dm_hln, valor_p = stats::pt(dm_hln, df = N - 1),
                 varianza = tipo, N = N, h = h, media = mean(delta), ee = sqrt(V / N))
}

#' Diebold y Mariano del total: el modelo frente a cada referente
#'
#' La pérdida es el error absoluto del total escalado por q^S, la misma del MASE_S.
#'
#' @inheritParams resumen_validacion
#' @param modelo Nombre del método evaluado.
#' @param referentes Nombres de los referentes.
#' @param h Horizonte del total (12).
dm_total <- function(validacion, modelo, referentes, h = 12) {
  perdidas <- validacion$totales |>
    dplyr::mutate(perdida = abs(e_S) / q_S) |>
    dplyr::select(metodo, t0, perdida) |>
    tidyr::pivot_wider(names_from = metodo, values_from = perdida) |>
    dplyr::arrange(t0)
  purrr::map_dfr(referentes, function(r) {
    dplyr::mutate(prueba_dm(perdidas[[modelo]], perdidas[[r]], h), referente = r, .before = 1)
  })
}

#' Diebold y Mariano por horizonte: el modelo frente a cada referente
#'
#' La pérdida es |e_{t0,h}| / q_{t0}, la del MASE_h, y la varianza usa h - 1 rezagos.
#'
#' @inheritParams dm_total
dm_horizontes <- function(validacion, modelo, referentes) {
  perdidas <- validacion$horizontes |>
    dplyr::filter(!is.na(y_hat)) |>
    dplyr::mutate(perdida = abs(e) / q) |>
    dplyr::select(metodo, t0, h, perdida) |>
    tidyr::pivot_wider(names_from = metodo, values_from = perdida) |>
    dplyr::arrange(h, t0)
  purrr::map_dfr(intersect(referentes, names(perdidas)), function(r) {
    purrr::map_dfr(sort(unique(perdidas$h)), function(k) {
      d <- perdidas[perdidas$h == k, ]
      dplyr::mutate(prueba_dm(d[[modelo]], d[[r]], h = k), referente = r, .before = 1)
    })
  })
}

#' Criterio de respuesta declarado en el informe
#'
#' Criterio (b), fijado por el grupo antes de correr la validación: el modelo
#' mejora el pronóstico si su MASE del total es menor que el de cada referente y
#' si Diebold y Mariano (HLN) rechaza al nivel `alfa` frente a cada referente de
#' `referentes_dm` (la tendencia lineal en el informe). Con `referentes_dm =
#' referentes` es el criterio (a), más exigente.
#'
#' @inheritParams dm_total
#' @param referentes_dm Referentes frente a los que se exige el rechazo de DM.
#' @param alfa Nivel de cada prueba (prueba de intersección y unión).
#' @return Lista con la tabla por referente y la respuesta (TRUE o FALSE).
criterio_respuesta <- function(validacion, modelo, referentes, referentes_dm = referentes,
                               alfa = 0.05, h = 12) {
  stopifnot(all(referentes_dm %in% referentes))
  mase <- resumen_validacion(validacion)$total
  mase_modelo <- mase$mase_total[mase$metodo == modelo]
  tabla <- dm_total(validacion, modelo, referentes, h) |>
    dplyr::left_join(dplyr::select(mase, referente = metodo, mase_referente = mase_total),
                     by = "referente") |>
    dplyr::mutate(mase_modelo = mase_modelo,
                  menor_mase = mase_modelo < mase_referente,
                  rechaza_dm = valor_p < alfa,
                  exige_dm = referente %in% referentes_dm)
  list(tabla = tabla,
       respuesta = all(tabla$menor_mase) && all(tabla$rechaza_dm[tabla$exige_dm]))
}

#' Prueba de Clark y West para modelos anidados
#'
#' f = e1^2 - [e2^2 - (y_hat1 - y_hat2)^2], con el modelo 1 anidado en el 2.
#' Error estándar con pesos de Bartlett y h - 1 rezagos. Rechaza a favor del
#' modelo 2 si t > 1,645 (unilateral al 5 %).
#'
#' @param e1,e2 Errores de pronóstico de los modelos 1 (pequeño) y 2 (grande).
#' @param y_hat1,y_hat2 Pronósticos de los dos modelos.
#' @param h Horizonte.
prueba_cw <- function(e1, e2, y_hat1, y_hat2, h) {
  f <- e1^2 - (e2^2 - (y_hat1 - y_hat2)^2)
  N <- length(f)
  V <- varianza_hac(f, h - 1, "bartlett")
  t <- mean(f) / sqrt(V / N)
  tibble::tibble(estadistico = t, valor_p = 1 - stats::pnorm(t), rechaza = t > stats::qnorm(0.95),
                 N = N, h = h)
}

#' Clark y West del total: modelo pequeño frente al modelo con covariable
#'
#' @inheritParams resumen_validacion
#' @param pequeno,grande Nombres de los métodos (el pequeño anidado en el grande).
#' @param h Horizonte del total (12).
cw_total <- function(validacion, pequeno, grande, h = 12) {
  t <- validacion$totales |>
    dplyr::filter(metodo %in% c(pequeno, grande)) |>
    dplyr::select(metodo, t0, e_S, S_hat) |>
    tidyr::pivot_wider(names_from = metodo, values_from = c(e_S, S_hat)) |>
    dplyr::arrange(t0)
  prueba_cw(t[[paste0("e_S_", pequeno)]], t[[paste0("e_S_", grande)]],
            t[[paste0("S_hat_", pequeno)]], t[[paste0("S_hat_", grande)]], h)
}
