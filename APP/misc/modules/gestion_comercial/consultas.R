# Consultas individuales sobre el universo filtrado ----

.ConsultasComercialesUI <- function(id) {
  ns <- NS(id)
  div(class = "crm-vista", h1("Consultas individuales"),
    bs4Dash::tabsetPanel(id = ns("tipo"),
      tabPanel("Pedido", .TrazabilidadUI(ns("pedido"))),
      tabPanel("Cliente", .selector_clientes(ns("cliente"), "Cliente"),
               uiOutput(ns("ficha_cliente")), .tabla_ui(ns("pedidos_cliente"))),
      tabPanel("Producto", .selector_clientes(ns("producto"), "Producto", placeholder = "Buscar por procod o nombre"),
               uiOutput(ns("ficha_producto")), .tabla_ui(ns("lineas_producto")))))
}

.ConsultasComercialesServer <- function(id, publicaciones, operativo, segmentos, pedido_solicitado = NULL) {
  moduleServer(id, function(input, output, session) {
    .TrazabilidadServer("pedido", publicaciones, operativo, pedido_solicitado)
    if (is.function(pedido_solicitado)) observeEvent(pedido_solicitado(), {
      shiny::updateTabsetPanel(session, "tipo", selected = "Pedido")
    })
    observeEvent(operativo()$clientes, {
      .actualizar_selector_clientes(session, "cliente", operativo()$clientes, input$cliente)
    }, ignoreNULL = FALSE)
    productos <- reactive({
      d <- operativo()
      req(!is.null(d$lineas_pedido), !is.null(d$pedidos))
      lineas <- d$lineas_pedido
      lineas$compania <- d$pedidos$CiaCod[match(lineas$pedido_id, d$pedidos$pedido_id)]
      lineas$procod <- .prod_codigo(lineas)
      lineas$producto <- .prod_nombre_codigo(lineas)
      lineas$producto_id <- .prod_id(lineas$compania, lineas$procod)
      lineas
    })
    observeEvent(productos(), {
      d <- productos()
      d <- d[!is.na(d$producto_id), , drop = FALSE]
      catalogo <- split(d, d$producto_id)
      opciones <- vapply(catalogo, function(x) {
        descripcion <- paste(sort(unique(stats::na.omit(x$producto))), collapse = " / ")
        paste(x$procod[1L], descripcion, paste("Compañía", x$compania[1L]), sep = " · ")
      }, character(1))
      opciones <- stats::setNames(names(opciones), opciones)
      updateSelectizeInput(session, "producto", choices = opciones,
                           selected = intersect(input$producto, opciones), server = TRUE)
    })
    pedidos_cliente <- reactive({
      req(nzchar(input$cliente %||% ""))
      d <- operativo()$pedidos
      if (is.null(d)) return(NULL)
      d[which(d$PerCod == input$cliente), , drop = FALSE]
    })
    output$ficha_cliente <- renderUI({
      pedidos <- pedidos_cliente()
      clientes <- operativo()$clientes
      cliente <- clientes[which(clientes$PerCod == input$cliente), , drop = FALSE]
      req(nrow(cliente) == 1L)
      resumen <- .clientes_vista(cliente, pedidos, .margenes_filtrados(publicaciones(), pedidos))
      clasificacion <- segmentos()$tabla
      clasificacion <- clasificacion[which(clasificacion$PerCod == input$cliente), , drop = FALSE]
      tagList(tags$h5(resumen$Cliente), .traza_vancouver_completa(resumen),
              if (nrow(clasificacion)) .traza_vancouver_completa(clasificacion),
              .nota(.comercial_potencial))
    })
    .tabla_server("pedidos_cliente", reactive({
      d <- pedidos_cliente()
      if (is.null(d)) return(NULL)
      d[intersect(c("CiaCod", "PdcCod", "fecha_creacion", "estado_original", "sacos", "valor", "moneda"), names(d))]
    }), output)
    lineas_producto <- reactive({
      req(nzchar(input$producto %||% ""))
      d <- productos()
      d[which(d$producto_id == input$producto), , drop = FALSE]
    })
    output$ficha_producto <- renderUI({
      d <- lineas_producto()
      req(nrow(d))
      nombres <- unique(stats::na.omit(d$producto))
      tags$div(tags$h5(paste(c(d$procod[1L], nombres), collapse = " · ")),
        tags$p(paste("Compañía", d$compania[1L])),
        .traza_vancouver_completa(data.frame(
          Pedidos = .prod_contar(d$pedido_id), Líneas = nrow(d), `Sacos pedidos` = .dp_suma(d$sacos))))
    })
    .tabla_server("lineas_producto", reactive({
      d <- lineas_producto()
      d$pedido <- operativo()$pedidos$PdcCod[match(d$pedido_id, operativo()$pedidos$pedido_id)]
      d[intersect(c("pedido", "PdcLin", "MrcNom", "MCNom", "PaisDtn", "sacos"), names(d))]
    }), output)
  })
}
