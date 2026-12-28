# Consultas individuales sobre el universo filtrado ----

.ConsultasComercialesUI <- function(id, vista) {
  ns <- NS(id)
  contenido <- switch(vista,
    consulta_pedido = .TrazabilidadUI(ns("pedido")),
    consulta_cliente = tagList(.selector_clientes(ns("cliente"), "Cliente"),
                               uiOutput(ns("ficha_cliente")), .tabla_ui(ns("pedidos_cliente"))),
    consulta_producto = tagList(
      racafeForms::racafeInputSelect(ns("dimension"), "Consultar por",
                                     c("Nombre comercial" = "MCNom", "Marca" = "MrcNom"),
                                     empty = FALSE, search = FALSE, uppercase = FALSE),
      .selector_clientes(ns("producto"), "Marca o nombre comercial", placeholder = "Buscar por nombre"),
                                uiOutput(ns("ficha_producto")), .tabla_ui(ns("lineas_producto"))),
    consulta_pais = tagList(.selector_clientes(ns("pais"), "País de destino",
                                               placeholder = "Buscar por código o nombre del país"),
                            uiOutput(ns("ficha_pais")), .tabla_ui(ns("lineas_pais"))))
  div(class = "crm-vista", h1(.vistas[[vista]]$titulo), contenido)
}

# Servidor de las consultas individuales de cliente, pedido, marca o nombre comercial y país.
.ConsultasComercialesServer <- function(id, publicaciones, operativo, segmentos, pedido_solicitado = NULL) {
  moduleServer(id, function(input, output, session) {
    .TrazabilidadServer("pedido", publicaciones, operativo, pedido_solicitado)
    observeEvent(operativo()$clientes, {
      .actualizar_selector_clientes(session, "cliente", operativo()$clientes, input$cliente)
    }, ignoreNULL = FALSE)
    elementos <- reactive({
      req(input$dimension, operativo()$lineas_pedido)
      .prod_texto(operativo()$lineas_pedido, input$dimension)
    })
    observeEvent(elementos(), {
      opciones <- sort(unique(stats::na.omit(elementos())))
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
      tagList(.titulo_dato(resumen$Cliente), .traza_vancouver_completa(resumen),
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
      operativo()$lineas_pedido[which(elementos() == input$producto), , drop = FALSE]
    })
    output$ficha_producto <- renderUI({
      d <- lineas_producto()
      req(nrow(d))
      tags$div(.titulo_dato(input$producto),
               .traza_vancouver_completa(data.frame(
                 Pedidos = .prod_contar(d$pedido_id), Líneas = nrow(d), `Sacos pedidos` = .dp_suma(d$sacos),
                 check.names = FALSE)))
    })
    .tabla_server("lineas_producto", reactive({
      d <- lineas_producto()
      d$pedido <- operativo()$pedidos$PdcCod[match(d$pedido_id, operativo()$pedidos$pedido_id)]
      d[intersect(c("pedido", "PdcLin", "MrcNom", "MCNom", "PaisDtn", "sacos"), names(d))]
    }), output)
    paises <- reactive({
      d <- operativo()$lineas_pedido
      if (is.null(d)) return(character())
      codigos <- .prod_texto(d, "PaiCodDtn")
      nombres <- .prod_texto(d, "PaisDtn")
      opciones <- vapply(split(nombres, codigos), function(x) {
        paste(sort(unique(stats::na.omit(x))), collapse = " / ")
      }, character(1))
      stats::setNames(names(opciones), .cliente_etiqueta(names(opciones), opciones))
    })
    observeEvent(paises(), {
      opciones <- paises()
      updateSelectizeInput(session, "pais", choices = opciones, selected = intersect(input$pais, opciones),
                           server = TRUE)
    }, ignoreNULL = FALSE)
    lineas_pais <- reactive({
      req(nzchar(input$pais %||% ""))
      d <- operativo()$lineas_pedido
      if (is.null(d)) return(NULL)
      d[which(d$PaiCodDtn == input$pais), , drop = FALSE]
    })
    output$ficha_pais <- renderUI({
      d <- lineas_pais()
      req(nrow(d))
      p <- operativo()$pedidos
      clientes <- p$PerCod[match(d$pedido_id, p$pedido_id)]
      tagList(.titulo_dato(names(paises())[match(input$pais, paises())]),
              .traza_vancouver_completa(data.frame(Pedidos = .prod_contar(d$pedido_id),
                Clientes = .prod_contar(clientes), Líneas = nrow(d), `Sacos pedidos` = .dp_suma(d$sacos))))
    })
    .tabla_server("lineas_pais", reactive({
      d <- lineas_pais()
      if (is.null(d)) return(NULL)
      p <- operativo()$pedidos
      i <- match(d$pedido_id, p$pedido_id)
      d$Pedido <- p$PdcCod[i]
      d$Compañía <- p$CiaCod[i]
      d[intersect(c("Compañía", "Pedido", "PdcLin", "MrcNom", "MCNom", "sacos"), names(d))]
    }), output)
  })
}
