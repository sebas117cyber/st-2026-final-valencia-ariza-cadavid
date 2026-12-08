# ejecutar-todo.R --------------------------------------------------------------
# Script maestro: reconstruye desde los datos crudos todo lo que usa el informe.
# Ejecutar desde la raíz del proyecto, después de renv::restore().
#
#   Rscript ejecutar-todo.R              usa la copia versionada de los registros
#   Rscript ejecutar-todo.R --descargar  descarga antes una copia nueva y la compara
#   Rscript ejecutar-todo.R --validar    vuelve a correr la validación (unos 17 min)
#
# La validación de origen móvil se guarda en datos/procesados/validacion.rds, y
# la sensibilidad con d = 0 en sensibilidad_d0.rds (unos 2 min); cada una solo se
# recalcula si su archivo no existe o si se pasa --validar.
# ------------------------------------------------------------------------------

set.seed(20261118)
for (f in c("01-descarga.R", "02-limpieza.R", "03-modelos.R", "05-referentes.R",
           "06-validacion.R", "07-correr-validacion.R")) {
  source(here::here("R", f), encoding = "UTF-8")
}

ruta_registros <- here::here("datos", "crudos", "hurtos_antioquia_registros_20260930.csv")

# 1. Descarga (opcional) ---------------------------------------------------------
if ("--descargar" %in% commandArgs(trailingOnly = TRUE)) {
  ruta_nueva <- descargar_registros_hurto()
  diferencias <- comparar_descargas(ruta_nueva, ruta_registros)
  message("Meses de Medellín que cambiaron frente a la copia versionada: ", nrow(diferencias))
}

# 2. Serie mensual de Medellín, enero de 2011 a diciembre de 2025 ---------------
registros <- leer_registros_hurto(ruta_registros)
serie <- construir_serie_mensual(registros)
stopifnot(nrow(serie) == 180, sum(serie$hurtos) == 17466)
guardar_serie(serie)

# Participación de cada municipio, que justifica pronosticar la serie de Medellín
participacion_municipios(registros) |>
  readr::write_csv(here::here("datos", "procesados", "participacion_municipios_autos.csv"))

# Tasa de desempleo de Medellín A.M. (GEIH, trimestre móvil), covariable del SARIMA
desempleo <- leer_desempleo_geih(here::here("datos", "crudos", "anex-GEIH-oct2026.xlsx"))
stopifnot(min(desempleo$mes) <= tsibble::yearmonth("2011-01"),
          max(desempleo$mes) >= tsibble::yearmonth("2025-12"))
desempleo |>
  tibble::as_tibble() |>
  dplyr::mutate(mes = format(as.Date(mes), "%Y-%m")) |>
  readr::write_csv(here::here("datos", "procesados", "desempleo_medellin_am.csv"))

# 3. Pruebas de las funciones propias --------------------------------------------
testthat::test_dir(here::here("tests", "testthat"), stop_on_failure = TRUE)

# 4. Validación de origen móvil (OE4) -------------------------------------------
ruta_validacion <- here::here("datos", "procesados", "validacion.rds")
if ("--validar" %in% commandArgs(trailingOnly = TRUE) || !file.exists(ruta_validacion)) {
  validacion <- correr_validacion(unir_covariable(serie, desempleo))
  saveRDS(validacion, ruta_validacion)
  message("Validación: ", round(validacion$minutos, 1), " minutos.")
}
ruta_d0 <- here::here("datos", "procesados", "sensibilidad_d0.rds")
if ("--validar" %in% commandArgs(trailingOnly = TRUE) || !file.exists(ruta_d0)) {
  set.seed(20261207)
  saveRDS(correr_sensibilidad_d0(serie), ruta_d0)
}

# 5. Informe: HTML y PDF con la fecha de corte por defecto, y PDF con dos cortes --
qmd <- shQuote(here::here("informe", "trabajo-final.qmd"))
estado <- system2("quarto", c("render", qmd))
if (estado != 0) stop("Quarto no pudo renderizar el informe.")
dir.create(here::here("informe", "renderizados"), showWarnings = FALSE)
for (corte in c("2024-12", "2025-12")) {
  salida <- paste0("trabajo-final-corte-", corte, ".pdf")
  estado <- system2("quarto", c("render", qmd, "--to", "pdf", "-P", paste0("fecha_corte:", corte),
                                "--output", salida))
  if (estado != 0) stop("Quarto no pudo renderizar el informe con corte ", corte, ".")
  # Con --output, Quarto escribe el PDF en la raíz del proyecto
  file.rename(here::here(salida), here::here("informe", "renderizados", salida))
}

message("Listo: ", nrow(serie), " meses, ", sum(serie$hurtos), " hurtos; informe en informe/.")
