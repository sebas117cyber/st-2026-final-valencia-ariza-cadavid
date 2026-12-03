# 02-limpieza.R ----------------------------------------------------------------
# Construye la serie mensual de hurtos de automóviles denunciados en Medellín a
# partir de los registros crudos. Lo que produce va a datos/procesados/ y nunca
# se edita a mano.
# ------------------------------------------------------------------------------

#' Lee un CSV de registros con nombres de columna normalizados
#'
#' Acepta tanto la exportación del portal (MUNICIPIO, FECHA HECHO, ...) como la
#' respuesta de la API (municipio, fecha_hecho, ...).
#'
#' @param ruta Ruta del CSV de registros.
#' @return tibble con municipio, tipo_de_hurto, fecha_hecho (Date) y cantidad.
leer_registros_hurto <- function(ruta) {
  registros <- readr::read_csv(ruta, col_types = readr::cols(.default = "c"),
                               locale = readr::locale(encoding = "UTF-8"))
  names(registros) <- gsub("\\s+", "_", tolower(names(registros)))
  registros |>
    dplyr::transmute(
      municipio,
      tipo_de_hurto,
      fecha_hecho = as.Date(fecha_hecho, format = "%d/%m/%Y"),
      cantidad    = as.integer(cantidad)
    )
}

#' Serie mensual de hurtos para un municipio y un tipo de hurto
#'
#' Cuenta los hurtos por mes de la fecha del hecho, rellena con cero los meses
#' sin registros y recorta al periodo pedido.
#'
#' @param registros Salida de leer_registros_hurto().
#' @param municipio Nombre exacto del municipio en la fuente.
#' @param tipo Texto que identifica el tipo de hurto ("AUTOMOTORES" o "MOTOCICLETAS").
#' @param desde,hasta Primer y último mes, en formato "AAAA-MM".
#' @return tsibble mensual con columnas mes (yearmonth) y hurtos.
construir_serie_mensual <- function(registros, municipio = "Medellín (CT)",
                                    tipo = "AUTOMOTORES",
                                    desde = "2011-01", hasta = "2025-12") {
  meses <- seq(as.Date(tsibble::yearmonth(desde)), as.Date(tsibble::yearmonth(hasta)),
               by = "month")
  conteos <- registros |>
    dplyr::filter(.data$municipio == .env$municipio,
                  grepl(tipo, tipo_de_hurto, fixed = TRUE)) |>
    dplyr::count(mes = tsibble::yearmonth(fecha_hecho), wt = cantidad, name = "hurtos")
  tibble::tibble(mes = tsibble::yearmonth(meses)) |>
    dplyr::left_join(conteos, by = "mes") |>
    dplyr::mutate(hurtos = dplyr::coalesce(hurtos, 0L)) |>
    tsibble::as_tsibble(index = mes)
}

#' Municipios del Valle de Aburrá, escritos como en la fuente
municipios_valle_aburra <- c("Medellín (CT)", "Bello", "Itagui", "Envigado", "Sabaneta",
                             "La Estrella", "Caldas", "Copacabana", "Girardota", "Barbosa")

#' Participación de cada municipio en los hurtos del departamento
#'
#' Justifica la elección de la serie: cuánto de los hurtos de Antioquia ocurre
#' en cada municipio durante el periodo de la muestra.
#'
#' @inheritParams construir_serie_mensual
#' @return tibble ordenado de mayor a menor con municipio, hurtos, proporcion
#'   (sobre el total del departamento) y valle_aburra (lógico).
participacion_municipios <- function(registros, tipo = "AUTOMOTORES",
                                     desde = "2011-01", hasta = "2025-12") {
  mes <- tsibble::yearmonth(registros$fecha_hecho)
  registros |>
    dplyr::filter(grepl(tipo, tipo_de_hurto, fixed = TRUE),
                  mes >= tsibble::yearmonth(desde), mes <= tsibble::yearmonth(hasta)) |>
    dplyr::count(municipio, wt = cantidad, name = "hurtos") |>
    dplyr::mutate(proporcion = hurtos / sum(hurtos),
                  valle_aburra = municipio %in% municipios_valle_aburra) |>
    dplyr::arrange(dplyr::desc(hurtos))
}

#' Escribe la serie procesada en datos/procesados/
#'
#' @param serie tsibble de construir_serie_mensual().
#' @param ruta Ruta del CSV de salida.
guardar_serie <- function(serie, ruta = here::here("datos", "procesados",
                                                   "hurtos_autos_medellin_mensual.csv")) {
  dir.create(dirname(ruta), recursive = TRUE, showWarnings = FALSE)
  serie |>
    tibble::as_tibble() |>
    dplyr::mutate(mes = format(as.Date(mes), "%Y-%m")) |>
    readr::write_csv(ruta)
  invisible(ruta)
}

#' Lee la serie procesada como tsibble mensual
#'
#' @param ruta Ruta del CSV escrito por guardar_serie().
leer_serie_procesada <- function(ruta = here::here("datos", "procesados",
                                                   "hurtos_autos_medellin_mensual.csv")) {
  readr::read_csv(ruta, col_types = "ci") |>
    dplyr::mutate(mes = tsibble::yearmonth(mes)) |>
    tsibble::as_tsibble(index = mes)
}

#' Tasa de desocupación de una ciudad por trimestre móvil, desde el anexo de la GEIH
#'
#' Cada columna de la hoja es un trimestre móvil; la primera es enero a marzo
#' de 2007. El valor se asigna al último mes del trimestre: el de marzo de 2007
#' es la tasa de enero a marzo de 2007.
#'
#' @param ruta Ruta del anexo (xlsx) del DANE.
#' @param ciudad Rótulo de la ciudad en la primera columna de la hoja.
#' @param hoja Hoja con las 23 ciudades por trimestre móvil.
#' @return tsibble mensual con `mes` y `desempleo` (en porcentaje).
leer_desempleo_geih <- function(ruta, ciudad = "Medellín A.M.",
                                hoja = "Total 23 ciudades A.M. Trim") {
  d <- readxl::read_excel(ruta, sheet = hoja, col_names = FALSE, .name_repair = "minimal")
  rotulos <- trimws(d[[1]])
  inicio <- which(rotulos == ciudad)
  if (length(inicio) != 1) stop("No se encontró una única fila con la ciudad '", ciudad, "'.", call. = FALSE)
  fila_td <- inicio + which(startsWith(rotulos[-seq_len(inicio)], "Tasa de Desocupación"))[1]
  periodos <- unlist(d[inicio + 3, -1])
  if (!identical(unname(periodos[1]), "Ene - Mar")) {
    stop("La primera columna de datos no es el trimestre enero a marzo.", call. = FALSE)
  }
  td <- suppressWarnings(as.numeric(unlist(d[fila_td, -1])))
  td <- td[!is.na(periodos)]
  tsibble::tsibble(mes = tsibble::yearmonth("2007-03") + seq_along(td) - 1,
                   desempleo = td, index = mes)
}

#' Une la serie de hurtos con la covariable
#'
#' @param serie tsibble de hurtos.
#' @param covariable tsibble con `mes` y la covariable.
#' @return La serie de hurtos con la columna de la covariable; error si falta algún mes.
unir_covariable <- function(serie, covariable) {
  unida <- dplyr::left_join(serie, tibble::as_tibble(covariable), by = "mes")
  faltan <- unida$mes[!stats::complete.cases(tibble::as_tibble(unida))]
  if (length(faltan)) stop("La covariable no cubre ", length(faltan), " meses de la serie.", call. = FALSE)
  unida
}
