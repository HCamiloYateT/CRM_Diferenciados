# Consultas individuales sobre el universo filtrado ----

.ConsultasComercialesUI <- function(id, vista) {
  ns <- NS(id)
  div(class = "crm-vista", h1(.vistas[[vista]]$titulo), switch(vista,
    consulta_pedido = .TrazabilidadUI(ns("pedido")),
    consulta_cliente = tagList(.selector_clientes(ns("cliente"), "Cliente"), uiOutput(ns("resumen_cliente")),
                               uiOutput(ns("ficha_cliente")))))
}

# Servidor de las consultas por pedido y por cliente.
.ConsultasComercialesServer <- function(id, publicaciones, operativo, filtros, abrir_accion) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    .TrazabilidadServer("pedido", publicaciones, operativo)
    observeEvent(operativo()$clientes, {
      .actualizar_selector_clientes(session, "cliente", operativo()$clientes, input$cliente)
    }, ignoreNULL = FALSE)
    segmentos <- reactive(.comercial_segmentos(publicaciones())$tabla)
    # Resumen y acciones del cliente ----
    output$resumen_cliente <- renderUI({
      clientes <- .vista_datos(publicaciones(), operativo(), "clientes_comerciales", filtros())
      cliente <- clientes[which(clientes$PerCod == input$cliente), , drop = FALSE]
      req(nrow(cliente) == 1L)
      pedidos <- operativo()$pedidos
      resumen <- .clientes_vista(cliente, pedidos, .margenes_filtrados(publicaciones(), pedidos))
      clasificacion <- segmentos()
      clasificacion <- clasificacion[which(clasificacion$PerCod == input$cliente), , drop = FALSE]
      tagList(div(class = "d-flex flex-wrap align-items-center justify-content-between",
                  .titulo_dato(resumen$Cliente),
                  div(class = "crm-controles-registro", .boton(ns("seguimiento"), "Próxima acción", "calendar-check"),
                      .boton(ns("oportunidad"), "Oportunidad", "bullseye"), .boton(ns("muestra"), "Muestra", "flask"),
                      .boton(ns("contacto"), "Contacto", "address-book"))),
              .traza_vancouver_completa(resumen, 0L),
              if (nrow(clasificacion)) .traza_vancouver_completa(clasificacion, 0L), .nota(.comercial_potencial))
    })
    observeEvent(input$seguimiento, abrir_accion("tarea", cliente = input$cliente))
    observeEvent(input$oportunidad, abrir_accion("oportunidad", cliente = input$cliente))
    observeEvent(input$muestra, abrir_accion("muestra", cliente = input$cliente))
    observeEvent(input$contacto, abrir_accion("contacto", cliente = input$cliente))
    # Historial por pestañas ----
    datos_ficha <- function(i) {
      nombre <- unname(.ficha[i])
      datos <- .vista_datos(publicaciones(), operativo(), nombre, filtros())
      # Reúne los contactos creados aquí con el directorio de la entidad en Prospección.
      if (nombre == "contactos") {
        tablas <- publicaciones()$crm$tablas
        empresas <- .gestion_filas(tablas, "empresas")
        entidad <- empresas$empresa_id[which(empresas$PerCod == input$cliente)]
        directorio <- .prosp_directorio(tablas, entidad, input$cliente)
        directorio$PerCod <- rep(input$cliente, nrow(directorio))
        return(directorio[names(directorio) != "contacto_id"])
      }
      if (nombre == "oportunidades" && !is.null(datos)) {
        datos <- .oportunidades_publicadas(publicaciones())$datos
        datos$CumplSacos <- vapply(datos$CumplSacos, .presupuesto_formato, character(1), "percent")
        datos <- datos[c("PerCod", "Elemento", "Tipo", "Estado", "Registro", "Limite", "Sacos",
                         "SacosPedidos", "CumplSacos")]
      }
      if (nombre == "tareas" && !is.null(datos)) {
        estado <- if (names(.ficha)[i] == "Actividades") "REALIZADA" else "PENDIENTE"
        datos <- .gestion_agenda(datos[which(datos$estado == estado), , drop = FALSE])
      }
      datos
    }
    output$ficha_cliente <- renderUI({
      req(nzchar(input$cliente %||% ""))
      do.call(bs4Dash::tabsetPanel, lapply(seq_along(.ficha), function(i) {
        fuente <- datos_ficha(i)
        salida <- if (is.null(fuente)) {
          .nota(.estado_fuente(publicaciones(), unname(.ficha[i])), "muted")
        } else if (!"PerCod" %in% names(fuente)) {
          .nota("Pendiente de vínculo verificable con el código de cliente.", "muted")
        } else if (!any(fuente$PerCod == input$cliente, na.rm = TRUE)) {
          .nota("Sin registros para el cliente seleccionado.", "empty")
        } else .tabla_ui(ns(paste0("ficha_", i)))
        tabPanel(names(.ficha)[i], div(class = "crm-panel", salida))
      }))
    })
    for (i in seq_along(.ficha)) local({
      indice <- i
      .tabla_server(paste0("ficha_", indice), reactive({
        fuente <- datos_ficha(indice)
        if (is.null(fuente) || !"PerCod" %in% names(fuente)) return(NULL)
        # El cliente ya encabeza la consulta: repetir su código en cada fila no aporta.
        fuente[which(fuente$PerCod == input$cliente), setdiff(names(fuente), "PerCod"), drop = FALSE]
      }), output)
    })
  })
}
