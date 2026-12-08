# Pronóstico del hurto mensual de automóviles en Medellín

Trabajo final de Series de tiempo univariadas (3009297), UNAL Medellín, 2026-II.
Equipo: Julián Esteban Ariza Caro, Andres Felipe Cadavid Sanguino y Sebastián Valencia Botero.

## Requisitos

- R 4.6 o superior.
- Quarto 1.5 o superior, con una distribución de LaTeX (TinyTeX o MiKTeX) para el PDF.

## Instalación

```r
# En la raíz del repositorio (abrir st-2026-final-valencia-ariza.Rproj)
install.packages("renv")   # si no está instalado
renv::restore()            # instala las versiones exactas de renv.lock
```

Si `quarto` no está en el PATH de R, defina `QUARTO_R` o renderice a mano con
`quarto render informe/trabajo-final.qmd`. Para otra fecha de corte:
`quarto render informe/trabajo-final.qmd -P fecha_corte:2024-12`. El informe ya
renderizado con los cortes de diciembre de 2024 y diciembre de 2025 está en
`informe/renderizados/`.

## Ejecución

```sh
Rscript ejecutar-todo.R              # serie procesada, pruebas, validación (si falta) e informe
Rscript ejecutar-todo.R --descargar  # además baja una copia nueva y la compara
Rscript ejecutar-todo.R --validar    # vuelve a correr la validación de origen móvil
```

La validación (73 orígenes, cinco métodos, ventanas creciente y fija, 1000
trayectorias por intervalo) tarda unos 17 minutos y se guarda en
`datos/procesados/validacion.rds`; la sensibilidad con d = 0 tarda unos 2
minutos y se guarda en `datos/procesados/sensibilidad_d0.rds`. El informe lee
esos archivos. El script termina renderizando el informe con la fecha de corte
por defecto y los PDF con los dos cortes.

## Aplicación

```r
shiny::runApp("app")
```

Recibe la fecha de corte y el horizonte y devuelve el factor de tendencia
recomendado (naive estacional) y el del SARIMA, con sus intervalos, una lectura
en texto, el pronóstico mensual y su gráfico. El manual está en
[`app/README.md`](app/README.md).

## Estructura

```
├── README.md
├── renv.lock               entorno declarado
├── ejecutar-todo.R         script maestro
├── app/
│   ├── app.R               aplicación Shiny para el área actuarial (OE5)
│   └── README.md           manual de la aplicación
├── datos/
│   ├── crudos/             registros de datos.gov.co, anexo GEIH del DANE y polígonos de GADM, sin tocar
│   └── procesados/         series que produce el código, nunca editadas a mano
├── R/
│   ├── 01-descarga.R       descarga desde la API de datos.gov.co
│   ├── 02-limpieza.R       registros → serie mensual; lectura del desempleo
│   ├── 03-modelos.R        intervenciones, rejilla SARIMA y regla de selección
│   ├── 04-diagnostico.R    raíz unitaria y diagnóstico de residuos
│   ├── 05-referentes.R     pronosticadores: SARIMA, Holt-Winters (ETS), naive estacional, recta sobre totales
│   ├── 06-validacion.R     origen móvil, MASE, cobertura, Diebold-Mariano (HLN) y Clark-West
│   ├── 07-correr-validacion.R  pronosticadores del diseño, validación y sensibilidad con d = 0
│   ├── 08-entrega.R        pronóstico que se entrega (naive estacional y SARIMA), común al informe y la app
│   └── util-*.R            funciones de los talleres del curso
├── tests/testthat/         pruebas de las funciones propias
├── exploratorio/           análisis exploratorio por municipio
└── informe/
    ├── trabajo-final.qmd   informe en Quarto, parametrizado por fecha de corte y horizonte
    ├── renderizados/       PDF con los cortes de diciembre de 2024 y diciembre de 2025
    ├── referencias.bib
    └── apa.csl
```

## Datos

Policía Nacional de Colombia, *Reporte hurto de motocicletas y automotores en el
departamento de Antioquia*, datos abiertos, conjunto
[`96zn-kpak`](https://www.datos.gov.co/Seguridad-y-Defensa/Reporte-Hurto-de-motocicletas-y-automotores-en-el-/96zn-kpak).
La copia versionada es del 30 de septiembre de 2026 y tiene 144 040 registros.
La serie del trabajo son los hurtos de automóviles en Medellín de enero de 2011 a
diciembre de 2025: 180 meses y 17 466 hurtos.

Covariable: DANE, Gran Encuesta Integrada de Hogares, anexo de mercado laboral
de octubre de 2026 (`anex-GEIH-oct2026.xlsx`, publicado el 30 de noviembre de
2026), hoja *Total 23 ciudades A.M. Trim*: tasa de desocupación de Medellín A.M.
por trimestre móvil desde enero–marzo de 2007.

Mapa: GADM 4.1, límites municipales de Colombia (`gadm41_COL_2.json.zip`,
descargado el 7 de diciembre de 2026 de <https://gadm.org>), usado solo para la
figura de participación de los municipios de Antioquia.
