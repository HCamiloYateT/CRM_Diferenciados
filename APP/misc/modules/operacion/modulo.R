# Cohortes de clientes ----

CohortesUI <- function(id) {
  ns <- shiny::NS(id)
  div(class = "crm-vista", h1(.vistas[[id]]$titulo),
      racafeForms::racafeInputDateRange(ns("periodo"), "Período de primera compra", start = .HoyProductos() - 365,
                                        end = .HoyProductos()),
      uiOutput(ns("cohorte_estado")),
      bs4Dash::tabsetPanel(tabPanel("Clientes nuevos", .tabla_ui(ns("nuevos"))),
                           tabPanel("Retención, ventas y frecuencia", .tabla_ui(ns("retencion")))))
}

# Servidor de cohortes: clientes nuevos del período y su comportamiento posterior.
CohortesServer <- function(id, publicaciones, operativo, filtros) {
  moduleServer(id, function(input, output, session) {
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
  })
}
