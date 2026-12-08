# app/app.R ---------------------------------------------------------------------
# Aplicación del objetivo 5: el área actuarial elige la fecha de corte y el
# horizonte y recibe el factor de tendencia recomendado (naive estacional) y el
# pronóstico mensual del SARIMA con sus intervalos, con la misma función que el
# informe (R/08-entrega.R). Ejecutar desde la raíz del proyecto:
#   shiny::runApp("app")
# ------------------------------------------------------------------------------

library(shiny)
library(bslib)
library(ggplot2)

for (f in c("02-limpieza.R", "03-modelos.R", "05-referentes.R", "08-entrega.R")) {
  source(here::here("R", f), encoding = "UTF-8")
}

serie <- leer_serie_procesada()
# El SARIMA necesita al menos 96 meses: la primera fecha de corte es diciembre de 2018
cortes <- rev(format(as.Date(serie$mes[96:nrow(serie)]), "%Y-%m"))
fmt <- function(x, d = 0) format(round(x, d), big.mark = " ", decimal.mark = ",", nsmall = d)

ui <- page_sidebar(
  title = "Factor de tendencia del hurto de automóviles en Medellín",
  sidebar = sidebar(
    selectInput("corte", "Fecha de corte (último mes observado)", choices = cortes),
    sliderInput("horizonte", "Horizonte del pronóstico mensual (meses)", min = 1, max = 12, value = 12),
    actionButton("calcular", "Calcular", class = "btn-primary"),
    helpText("El total y el factor de tendencia son siempre de los doce meses siguientes al corte,",
             "que es el periodo de vigencia de la tarifa. Intervalos por bootstrap de residuos",
             "con 2 000 trayectorias; tarda unos segundos.")
  ),
  layout_columns(
    value_box(title = "Factor recomendado (naive estacional)", value = textOutput("factor_naive"),
              p(textOutput("iv_naive", inline = TRUE))),
    value_box(title = "Factor del SARIMA (complemento)", value = textOutput("factor_sarima"),
              p(textOutput("iv_sarima", inline = TRUE))),
    col_widths = c(6, 6)
  ),
  card(card_header("Lectura"), textOutput("lectura")),
  card(card_header("Hurtos mensuales y pronóstico del SARIMA"), plotOutput("grafico", height = "320px")),
  layout_columns(
    card(card_header("Pronóstico mensual del SARIMA"), tableOutput("tabla_mensual")),
    card(card_header("Total de los doce meses siguientes"), tableOutput("tabla_total")),
    col_widths = c(7, 5)
  )
)

server <- function(input, output, session) {
  entrega <- eventReactive(input$calcular, {
    withProgress(message = "Estimando y simulando", {
      set.seed(20261203)
      pronostico_entrega(serie, input$corte, input$horizonte, tipo = "bootstrap", R = 2000)
    })
  }, ignoreNULL = FALSE)

  totales <- reactive(split(entrega()$totales, entrega()$totales$metodo))

  output$factor_naive <- renderText(fmt(totales()$naive_estacional$factor, 3))
  output$iv_naive <- renderText(with(totales()$naive_estacional,
    paste0("Intervalo al 95 %: ", fmt(factor_inf_95, 2), " a ", fmt(factor_sup_95, 2))))
  output$factor_sarima <- renderText(fmt(totales()$sarima$factor, 3))
  output$iv_sarima <- renderText(with(totales()$sarima,
    paste0("Intervalo al 95 %: ", fmt(factor_inf_95, 2), " a ", fmt(factor_sup_95, 2))))
  output$lectura <- renderText(lectura_entrega(entrega()))

  output$grafico <- renderPlot({
    p <- entrega()
    m <- p$mensual
    historia <- tibble::as_tibble(p$observado)
    historia <- historia[historia$mes > p$corte - 48, ]
    ggplot() +
      geom_ribbon(data = m, aes(as.Date(mes), ymin = inf_95, ymax = sup_95), fill = "steelblue", alpha = 0.2) +
      geom_ribbon(data = m, aes(as.Date(mes), ymin = inf_80, ymax = sup_80), fill = "steelblue", alpha = 0.35) +
      geom_line(data = historia, aes(as.Date(mes), hurtos), colour = "grey30") +
      geom_line(data = m, aes(as.Date(mes), pronostico), colour = "steelblue4") +
      geom_hline(yintercept = p$M / 12, linetype = "dotted", colour = "grey30") +
      labs(x = NULL, y = "Hurtos por mes",
           caption = "Bandas: intervalos al 80 y 95 % del SARIMA. Punteada: promedio mensual de los doce meses hasta el corte (factor 1).") +
      theme_minimal(base_size = 13)
  })

  output$tabla_mensual <- renderTable({
    m <- entrega()$mensual
    data.frame(Mes = format(as.Date(m$mes), "%Y-%m"), `Pronóstico` = fmt(m$pronostico),
               `80 %` = paste(fmt(m$inf_80), "a", fmt(m$sup_80)),
               `95 %` = paste(fmt(m$inf_95), "a", fmt(m$sup_95)), check.names = FALSE)
  })

  output$tabla_total <- renderTable({
    t <- entrega()$totales
    data.frame(`Método` = ifelse(t$metodo == "naive_estacional", "Naive estacional (recomendado)", "SARIMA"),
               Total = fmt(t$total), `95 %` = paste(fmt(t$inf_95), "a", fmt(t$sup_95)),
               check.names = FALSE)
  }, caption = "Hurtos en los doce meses siguientes al corte")
}

shinyApp(ui, server)
