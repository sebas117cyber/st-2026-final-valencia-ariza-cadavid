# Pruebas de R/05-referentes.R y R/06-validacion.R (datos simulados)
source(here::here("R", "03-modelos.R"), encoding = "UTF-8")
source(here::here("R", "05-referentes.R"), encoding = "UTF-8")
source(here::here("R", "06-validacion.R"), encoding = "UTF-8")

serie_simulada <- function(T = 180, semilla = 1) {
  set.seed(semilla)
  nivel <- 4 + cumsum(rnorm(T, 0, 0.03))
  estacion <- rep(0.1 * sin(2 * pi * (1:12) / 12), length.out = T)
  tsibble::tsibble(mes = tsibble::yearmonth("2011-01") + 0:(T - 1),
                   hurtos = round(exp(nivel + estacion + rnorm(T, 0, 0.08))), index = mes)
}

test_that("los totales móviles suman los últimos 12 meses", {
  M <- totales_moviles(1:24)
  expect_true(all(is.na(M[1:11])))
  expect_equal(M[12], sum(1:12))
  expect_equal(M[24], sum(13:24))
})

test_that("el naive estacional repite el año anterior y su total es M_t0", {
  s <- serie_simulada(60)
  p <- pronosticar_naive_estacional(s)
  expect_equal(p$y_hat, s$hurtos[49:60])
  expect_equal(p$S_hat, totales_moviles(s$hurtos)[60])
})

test_that("la recta sobre totales reproduce una tendencia lineal exacta", {
  # y_t = t da M_t = 12 t - 66, lineal en t: la recta acierta el total exacto
  s <- tsibble::tsibble(mes = tsibble::yearmonth("2011-01") + 0:59, hurtos = 1:60, index = mes)
  p <- pronosticar_recta_totales(s, n_w = 36)
  expect_null(p$y_hat)
  expect_equal(p$S_hat, sum(61:72))
  expect_error(pronosticar_recta_totales(s[1:40, ]), "n_w \\+ 11")
})

test_that("los escaladores coinciden con su definición", {
  y <- serie_simulada(120)$hurtos
  expect_equal(escalador_mensual(y, 96), mean(abs(diff(y[1:96], lag = 12))))
  M <- totales_moviles(y[1:96])
  expect_equal(escalador_total(y, 96), mean(abs(diff(M[12:96], lag = 12))))
})

test_that("el origen móvil usa los mismos 73 orígenes y 12 horizontes en todos los métodos", {
  s <- serie_simulada(180)
  oraculo <- function(ent) {
    t0 <- nrow(ent)
    y_hat <- s$hurtos[t0 + 1:12]
    list(y_hat = y_hat, S_hat = sum(y_hat))
  }
  v <- validacion_origen_movil(s, list(oraculo = oraculo, naive = pronosticar_naive_estacional,
                                       recta = pronosticar_recta_totales))
  expect_equal(nrow(v$totales), 3 * 73)
  expect_equal(range(v$totales$t0), c(96, 168))
  expect_equal(nrow(v$horizontes), 3 * 73 * 12)
  expect_true(all(v$horizontes$e[v$horizontes$metodo == "oraculo"] == 0))
  r <- resumen_validacion(v)
  expect_equal(r$total$mase_total[r$total$metodo == "oraculo"], 0)
  expect_false("recta" %in% r$horizontes$metodo)   # la recta no pronostica por mes
  expect_error(validacion_origen_movil(s, list(oraculo), n0 = 96), "nombre")
  expect_error(validacion_origen_movil(s, list(o = oraculo), n0 = 96, N = 80), "no alcanza")
})

test_that("Diebold-Mariano con HLN coincide con forecast::dm.test", {
  set.seed(9)
  e1 <- rnorm(73); e2 <- rnorm(73, sd = 1.3)
  for (h in c(1, 4)) {
    propia <- prueba_dm(abs(e1), abs(e2), h = h)
    ref <- forecast::dm.test(e1, e2, alternative = "less", h = h, power = 1)
    expect_equal(propia$varianza, "rectangular")
    expect_equal(propia$dm_hln, unname(ref$statistic), tolerance = 1e-10)
    expect_equal(propia$valor_p, unname(ref$p.value), tolerance = 1e-10)
  }
})

test_that("si la varianza rectangular no es positiva se usan pesos de Bartlett", {
  delta <- rep(c(1, -1), 40) + seq(0, 0.01, length.out = 80)
  expect_lte(varianza_hac(delta, 11, "rectangular"), 0)
  r <- prueba_dm(delta, rep(0, 80), h = 12)
  expect_equal(r$varianza, "Bartlett")
  expect_true(is.finite(r$dm_hln))
})

test_that("el criterio exige menor MASE y rechazo de DM frente a cada referente", {
  s <- serie_simulada(180)
  casi_oraculo <- function(ent) {
    t0 <- nrow(ent)
    y_hat <- s$hurtos[t0 + 1:12] + 1
    list(y_hat = y_hat, S_hat = sum(y_hat))
  }
  v <- validacion_origen_movil(s, list(bueno = casi_oraculo, naive = pronosticar_naive_estacional,
                                       recta = pronosticar_recta_totales))
  r <- criterio_respuesta(v, "bueno", c("naive", "recta"))
  expect_equal(nrow(r$tabla), 2)
  expect_true(r$respuesta)
  expect_false(criterio_respuesta(v, "naive", c("bueno", "recta"))$respuesta)
})

test_that("Clark-West rechaza cuando el modelo grande agrega información real", {
  set.seed(10)
  x <- rnorm(200); y <- 0.8 * x + rnorm(200)
  y_hat1 <- rep(0, 200); y_hat2 <- 0.8 * x
  r <- prueba_cw(y - y_hat1, y - y_hat2, y_hat1, y_hat2, h = 1)
  expect_true(r$rechaza)
  # modelos idénticos salvo ruido sin información: no debe rechazar
  y_hat3 <- rnorm(200, sd = 0.05)
  expect_false(prueba_cw(y - y_hat1, y - y_hat3, y_hat1, y_hat3, h = 1)$rechaza)
})

test_that("SARIMA y ETS devuelven 12 pronósticos positivos y el SARIMA aplica la regla de intervenciones", {
  s <- serie_simulada(100)
  p_ets <- pronosticar_ets(s)
  expect_length(p_ets$y_hat, 12)
  expect_true(all(p_ets$y_hat > 0))
  expect_equal(p_ets$S_hat, sum(p_ets$y_hat))
  # el atípico de 2020-04 cae fuera del entrenamiento (termina en 2019-04) y se ignora
  p_sar <- pronosticar_sarima(s, ao = c("2012-09", "2020-04"))
  expect_length(p_sar$y_hat, 12)
  expect_true(all(is.finite(p_sar$y_hat) & p_sar$y_hat > 0))
  # lambda como función del entrenamiento
  p_g <- pronosticar_sarima(s, lambda = function(y) 0.5)
  expect_true(all(is.finite(p_g$y_hat)))
})

test_that("la ventana fija entrena siempre con n0 meses y conserva los escaladores", {
  s <- serie_simulada(150)
  largo <- function(ent) list(y_hat = rep(nrow(ent), 12), S_hat = 12 * nrow(ent))
  v_fija <- validacion_origen_movil(s, list(largo = largo), n0 = 96, ventana = "fija")
  v_crec <- validacion_origen_movil(s, list(largo = largo), n0 = 96)
  expect_true(all(v_fija$totales$S_hat == 12 * 96))
  expect_equal(v_crec$totales$S_hat, 12 * v_crec$totales$t0)
  expect_equal(v_fija$totales$q_S, v_crec$totales$q_S)
  expect_equal(v_fija$ventana, "fija")
})

test_that("se excluyen los orígenes de enero de 2019 a noviembre de 2020", {
  s <- serie_simulada(180)
  v <- validacion_origen_movil(s, list(naive = pronosticar_naive_estacional))
  v2 <- excluir_origenes(v, 2020)
  quitados <- setdiff(v$totales$mes_origen, v2$totales$mes_origen)
  expect_equal(length(quitados), 23)
  expect_equal(range(quitados), tsibble::yearmonth(c("2019-01", "2020-11")))
  expect_equal(nrow(v2$horizontes), 12 * (73 - 23))
})

test_that("los intervalos simulados están ordenados y la cobertura cuenta bien", {
  s <- serie_simulada(110)
  p <- pronosticar_sarima(s, intervalos = TRUE, R = 300)
  iv <- p$intervalos
  expect_setequal(unique(iv$tipo), c("gaussiano", "bootstrap"))
  expect_equal(nrow(iv), 2 * 2 * 13)
  expect_true(all(iv$inf < iv$sup))
  # el intervalo del 95 % contiene al del 80 %
  a <- dplyr::filter(iv, nivel == 80); b <- dplyr::filter(iv, nivel == 95)
  expect_true(all(b$inf <= a$inf & a$sup <= b$sup))
  # el total queda dentro del intervalo del total, no del de un mes
  tot <- dplyr::filter(iv, objetivo == "total")
  expect_true(all(tot$inf > 5 * max(p$y_hat)))
  expect_length(pronosticar_naive_estacional(s, intervalos = TRUE, R = 200)$intervalos$inf, 52)
  # cobertura con intervalos fijos conocidos
  fijo <- function(ent) {
    t0 <- nrow(ent)
    y <- s$hurtos[t0 + 1:12]
    iv <- tibble::tibble(tipo = "gaussiano", nivel = 95, objetivo = c(rep("mes", 12), "total"),
                         h = c(1:12, NA), inf = c(y - c(1, rep(-1, 11)), -Inf), sup = c(y + 1, Inf))
    list(y_hat = y, S_hat = sum(y), intervalos = iv)
  }
  v <- validacion_origen_movil(s, list(fijo = fijo), n0 = 96, N = 2)
  cb <- cobertura(v, por_horizonte = TRUE)
  expect_equal(cb$cobertura[cb$objetivo == "mes" & cb$h == 1], 1)
  expect_equal(cb$cobertura[cb$objetivo == "mes" & cb$h == 2], 0)
  expect_equal(cb$cobertura[cb$objetivo == "total"], 1)
  expect_equal(cobertura(v)$cobertura[cobertura(v)$objetivo == "mes"], 1 / 12)
})

test_that("el criterio (b) exige el rechazo de DM solo frente a los referentes indicados", {
  s <- serie_simulada(180)
  casi <- function(ent) {
    t0 <- nrow(ent)
    y_hat <- s$hurtos[t0 + 1:12] + 1
    list(y_hat = y_hat, S_hat = sum(y_hat))
  }
  # un rival apenas peor y ruidoso: mayor MASE, pero DM no rechaza
  set.seed(4)
  ruido <- rnorm(180, 0.03, 0.4)
  rival <- function(ent) {
    t0 <- nrow(ent)
    y_hat <- s$hurtos[t0 + 1:12] + 1 + ruido[t0]
    list(y_hat = y_hat, S_hat = sum(y_hat))
  }
  v <- validacion_origen_movil(s, list(bueno = casi, rival = rival,
                                       recta = pronosticar_recta_totales))
  a <- criterio_respuesta(v, "bueno", c("rival", "recta"))
  b <- criterio_respuesta(v, "bueno", c("rival", "recta"), referentes_dm = "recta")
  expect_true(all(a$tabla$menor_mase))
  expect_false(a$respuesta)
  expect_true(b$respuesta)
  expect_error(criterio_respuesta(v, "bueno", "recta", referentes_dm = "otro"))
})

test_that("DM por horizonte da una prueba por referente y horizonte", {
  s <- serie_simulada(180)
  v <- validacion_origen_movil(s, list(naive = pronosticar_naive_estacional,
                                       recta = pronosticar_recta_totales,
                                       ruido = function(ent) {
                                         y_hat <- s$hurtos[nrow(ent) + 1:12] + rnorm(12, 0, 5)
                                         list(y_hat = y_hat, S_hat = sum(y_hat))
                                       }))
  d <- dm_horizontes(v, "ruido", c("naive", "recta"))
  expect_equal(nrow(d), 12)              # la recta no tiene pronóstico mensual
  expect_equal(d$h, 1:12)
  expect_true(all(d$valor_p < 0.05))
})

test_that("SARIMA con covariable pronostica la covariable y la usa", {
  s <- serie_simulada(110)
  set.seed(3)
  s$x <- cumsum(rnorm(110))
  s$hurtos <- round(s$hurtos * exp(0.05 * s$x))
  p <- pronosticar_sarima(s, covariable = "x")
  expect_length(p$y_hat, 12)
  expect_true(all(is.finite(p$y_hat)))
  expect_false(isTRUE(all.equal(p$y_hat, pronosticar_sarima(s)$y_hat)))
})

test_that("el SARIMA descarta las intervenciones anteriores a la ventana de entrenamiento", {
  s <- serie_simulada(130)
  ventana <- s[31:126, ]          # empieza en julio de 2013: los atípicos de 2012 quedan fuera
  p <- pronosticar_sarima(ventana, ao = c("2012-09", "2012-11"), ls = c("2013-07"))
  expect_true(all(is.finite(p$y_hat)))
})
