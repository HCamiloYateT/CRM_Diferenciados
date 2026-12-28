# Visualización de hechos de Diferenciados ----

OperacionUI <- function(id) {
  ns <- shiny::NS(id)
  tipo <- unname(.operacion_vistas[id])
  contenido <- switch(tipo,
    Trazabilidad = .TrazabilidadUI(ns("trazabilidad")),
    Mapa = tagList(racafeForms::racafeInputSelect(ns("medida"), "Medida",
                                                  c("Pedidos" = "pedidos", "Clientes" = "clientes", "Sacos" = "sacos"),
                                                  empty = FALSE, search = FALSE, uppercase = FALSE),
                   if (requireNamespace("plotly", quietly = TRUE)) plotly::plotlyOutput(ns("mapa"), height = "520px"),
                   uiOutput(ns("banderas")), .tabla_ui(ns("tabla"))),
    Cohortes = tagList(racafeForms::racafeInputDateRange(ns("periodo"), "Período de primera compra",
      start = .HoyProductos() - 365, end = .HoyProductos()), uiOutput(ns("cohorte_estado")),
                       bs4Dash::tabsetPanel(tabPanel("Clientes nuevos", .tabla_ui(ns("nuevos"))),
                                            tabPanel("Retención, ventas y frecuencia", .tabla_ui(ns("retencion"))))))
  div(class = "crm-vista", h1(.vistas[[id]]$titulo), contenido)
}

# Servidor de las vistas operacionales.
OperacionServer <- function(id, publicaciones, operativo, filtros, pedido_solicitado = NULL) {
  moduleServer(id, function(input, output, session) {
    tipo <- unname(.operacion_vistas[id])
    if (tipo == "Trazabilidad") .TrazabilidadServer("trazabilidad", publicaciones, operativo, pedido_solicitado)
    if (tipo == "Mapa") {
      destinos <- reactive({
        datos <- .destinos_operacion(operativo()$lineas_pedido, operativo()$pedidos)
        if (is.null(datos)) return(NULL)
        paises <- publicaciones()$operacional$tablas$paises
        if (!is.null(paises)) datos <- merge(datos, paises, by = "iso2", all.x = TRUE, sort = FALSE)
        if (!"nombre" %in% names(datos)) datos$nombre <- datos$iso2
        datos$nombre[is.na(datos$nombre)] <- datos$iso2[is.na(datos$nombre)]
        datos
      })
      .tabla_server("tabla", destinos, output)
      output$banderas <- renderUI({
        d <- destinos()
        if (is.null(d) || !nrow(d)) return(.nota("Se requiere un corte con destinos ISO homologados.", "muted"))
        div(class = "crm-controles-registro", lapply(seq_len(nrow(d)), function(i) {
          div(.bandera_pais(d$iso2[i]), tags$span(d$nombre[i] %||% d$iso2[i]))
        }))
      })
      if (requireNamespace("plotly", quietly = TRUE)) output$mapa <- plotly::renderPlotly({
        d <- destinos()
        shiny::validate(shiny::need(!is.null(d) && nrow(d), "Sin destinos homologados para los filtros."))
        d$iso3 <- unname(.iso3_operacion[d$iso2])
        d <- d[!is.na(d$iso3), ]
        shiny::validate(shiny::need(nrow(d), "Sin correspondencias para trazar el mapa."))
        d$medida <- d[[input$medida]]
        medida <- switch(input$medida, pedidos = "Pedidos", clientes = "Clientes", sacos = "Sacos")
        d$dimension <- htmltools::htmlEscape(d$nombre)
        p <- plotly::plot_ly(d, type = "choropleth", locations = ~iso3, locationmode = "ISO-3", z = ~medida,
                             text = ~dimension, colorscale = "Reds",
                             hovertemplate = .plotly_hover_crm("%{text}", medida, "%{z:,.0f}"))
        plotly::config(p, displayModeBar = FALSE)
      })
    }
    if (tipo == "Cohortes") {
      historico <- reactive({
        seleccion <- filtros()
        seleccion$periodo <- NULL
        .filtrar_operacional(publicaciones(), seleccion)
      })
      primeros <- reactive({
        d <- .tabla_fuente(publicaciones(), "primer_pedido_cliente")
        rango <- input$periodo
        req(length(rango) == 2L, !anyNA(rango), rango[1L] <= rango[2L])
        if (is.null(d)) return(NULL)
        elegibles <- historico()$clientes
        d[which(d$PerCod %in% elegibles$PerCod & d$fecha_creacion >= rango[1L] &
                  d$fecha_creacion <= rango[2L]), , drop = FALSE]
      })
      .tabla_server("nuevos", reactive(.etiquetar_clientes(primeros(), operativo()$clientes)), output)
      .tabla_server("retencion", reactive(.cohortes_operacion(primeros(), historico()$pedidos)), output)
      output$cohorte_estado <- renderUI({
        d <- primeros()
        if (is.null(d)) return(.nota("Pendiente de cobertura de primeras compras.", "muted"))
        .nota(paste(nrow(d), "clientes nuevos por fecha de primer pedido observado.",
                    "Retención observada en los meses con pedidos."))
      })
    }
  })
}
