# Manual de la aplicación

La aplicación entrega al área actuarial el factor de tendencia del hurto de
automóviles en Medellín para la renovación anual de la tarifa, sin necesidad de
correr el código del informe. Usa la misma función que la sección de pronóstico
del informe (`pronostico_entrega()` en `R/08-entrega.R`), así que con la misma
fecha de corte los dos dan el mismo resultado, salvo la variación de los
intervalos simulados (el informe usa 5 000 trayectorias y la aplicación 2 000).

## Cómo abrirla

Desde la raíz del repositorio, después de `renv::restore()`:

```r
shiny::runApp("app")
```

En RStudio también se puede abrir `app/app.R` y pulsar **Run App**. La
aplicación lee la serie de `datos/procesados/hurtos_autos_medellin_mensual.csv`;
si falta, se reconstruye con `Rscript ejecutar-todo.R`.

## Entradas

- **Fecha de corte**: último mes observado. El modelo se reestima con los meses
  de enero de 2011 hasta esa fecha. La primera fecha posible es diciembre de
  2018, porque el SARIMA necesita al menos 96 meses.
- **Horizonte**: cuántos meses muestra el pronóstico mensual (1 a 12). No
  cambia el total ni el factor, que siempre son de los doce meses siguientes,
  el periodo de vigencia de la tarifa.
- **Calcular**: estima y simula con las entradas elegidas. Tarda unos segundos.
  Al abrir, la aplicación calcula con la fecha de corte más reciente.

## Salidas

- **Factor recomendado (naive estacional)**: vale 1. El total de los doce meses
  siguientes se pronostica igual al de los doce meses hasta el corte. Debajo
  aparece su intervalo al 95 %. Es el factor que se aplica a la frecuencia de
  la cartera, porque en la validación de origen móvil fue tan preciso en el
  total como el SARIMA y más preciso que la tendencia lineal que hoy se usa.
- **Factor del SARIMA (complemento)**: total pronosticado por el SARIMA
  dividido entre el total de los doce meses hasta el corte, con su intervalo
  al 95 %.
- **Lectura**: resume las dos cifras y dice si el intervalo del SARIMA contiene
  el 1. Si lo contiene, el SARIMA no distingue el próximo año del anterior, que
  es lo mismo que supone el naive estacional, y no hay razón para apartarse del
  factor 1.
- **Gráfico**: los cuatro años anteriores al corte, el pronóstico mensual del
  SARIMA y sus intervalos al 80 y 95 %. La línea punteada es el promedio
  mensual de los doce meses hasta el corte, es decir, lo que implica el factor 1.
- **Tablas**: el pronóstico mensual del SARIMA con sus intervalos y el total de
  los doce meses siguientes con los dos métodos.

## Qué no hace

Los intervalos son por bootstrap de los residuos, que fueron los de mejor
cobertura en la validación, y no incluyen la incertidumbre de los parámetros.
La especificación del SARIMA es la elegida con el entrenamiento de 2011 a 2018
y no se vuelve a seleccionar en cada corte. La serie llega hasta diciembre de
2025, el último mes que la fuente tiene consolidado; los meses de 2026 se
agregarán cuando la Policía los consolide, con una copia nueva de los registros
(`descargar_registros_hurto()` en `R/01-descarga.R`).
