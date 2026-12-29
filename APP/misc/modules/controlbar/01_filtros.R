# Filtros globales ----

FiltrosUI <- function(id) {
  ns <- NS(id)
  racafeForms::racafeForm(
    racafeForms::racafeFormGroup(
      racafeForms::racafeFormRow(
        racafeForms::racafeInputDate(ns("creacion_desde"), "Creación desde"),
        racafeForms::racafeInputDate(ns("creacion_hasta"), "Creación hasta"),
        responsive = "fixed"
      ),
      racafeForms::racafeInputSwitch(ns("creacion_todas"), "Todas", value = TRUE)
    ),
    racafeForms::racafeFormGroup(
      uiOutput(ns("rango_embarque")),
      racafeForms::racafeInputSwitch(ns("embarque_todos"), "Todos", value = TRUE)
    ),
    racafeForms::racafeFormGroup(
      racafeForms::racafeFormRow(
        uiOutput(ns("creador_pedido")),
        uiOutput(ns("asesor_cliente")),
        responsive = "fixed"
      ),
      racafeForms::racafeFormRow(
        racafeForms::racafeInputSelect(ns("filtro_region"), "Región", names(.prosp_regiones), multiple = TRUE,
                                       empty_label = "Todas", uppercase = FALSE),
        racafeForms::racafeInputSelect(ns("filtro_comprador"), "Tipo de comprador", .prosp_compradores,
                                       multiple = TRUE, empty_label = "Todos", uppercase = FALSE),
        responsive = "fixed"
      ),
      racafeForms::racafeFormRow(
        racafeForms::racafeInputSelect(ns("filtro_foco"), "Foco", .prosp_focos, multiple = TRUE, empty_label = "Todos",
                                       uppercase = FALSE),
        racafeForms::racafeInputSelect(ns("filtro_producto"), "Marca o nombre", c("Pendiente" = ""), disabled = TRUE),
        responsive = "fixed"
      )
    ),
    racafeForms::racafeFormFooter(
      racafeForms::racafeButton(ns("aplicar_filtros"), "Aplicar filtros", icon = "check", variant = "primary")
    ),
    size = "compact", variant = "plain"
  )
}

# Servidor de los filtros globales: opciones disponibles y aplicación. `perfiles` es la base completa de clientes, de
# la que salen su asesor, región, tipo de comprador y foco.
Filtros <- function(id, publicaciones, perfiles) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    filtros <- reactiveVal(list(percod = ""))
    observeEvent(input$aplicar_filtros, {
      periodo <- .dp_fecha(as.character(c(input$creacion_desde, input$creacion_hasta)))
      limitar_creacion <- identical(input$creacion_todas, FALSE)
      if (limitar_creacion && (length(periodo) != 2L || anyNA(periodo) || periodo[1L] > periodo[2L])) {
        return(racafeForms::racafeNotify(session, "Seleccione un intervalo válido de creación.", type = "warning"))
      }
      embarque <- NULL
      if (identical(input$embarque_todos, FALSE)) {
        fechas <- .dp_fecha(as.character(c(input$embarque_desde, input$embarque_hasta)))
        limites <- as.Date(format(fechas, "%Y-%m-01"))
        if (length(limites) != 2L || anyNA(limites) || limites[1L] > limites[2L]) {
          return(racafeForms::racafeNotify(session, "Seleccione un rango válido de meses de embarque.",
                                           type = "warning"))
        }
        embarque <- format(seq(limites[1L], limites[2L], by = "month"), "%Y-%m")
      }
      filtros(list(periodo = if (limitar_creacion) periodo, embarque = embarque,
                   creador = input$filtro_creador, asesor = input$filtro_asesor, region = input$filtro_region,
                   comprador = input$filtro_comprador, foco = input$filtro_foco, percod = ""))
    })

    output$rango_embarque <- renderUI({
      pedidos <- .tabla_fuente(publicaciones(), "pedidos")
      meses <- sort(unique(na.omit(pedidos$periodo_cabecera)))
      minimo <- if (length(meses)) as.Date(paste0(meses[1L], "-01"))
      maximo <- if (length(meses)) as.Date(paste0(tail(meses, 1L), "-01"))
      desde <- isolate(input$embarque_desde) %||% minimo %||% .HoyProductos()
      hasta <- isolate(input$embarque_hasta) %||% maximo %||% .HoyProductos()
      racafeForms::racafeFormRow(
        racafeForms::racafeInputMonth(ns("embarque_desde"), "Embarque desde", value = desde, min = minimo,
                                      max = maximo),
        racafeForms::racafeInputMonth(ns("embarque_hasta"), "Embarque hasta", value = hasta, min = minimo,
                                      max = maximo),
        responsive = "fixed"
      )
    })
    creadores <- reactive({
      pedidos <- .tabla_fuente(publicaciones(), "pedidos")
      claves <- unique(.asesor_usuario(pedidos$PdcUsu))
      activos <- .asesores_catalogo(publicaciones()$crm$tablas, solo_activos = TRUE)$usuario
      claves[!is.na(claves) & nzchar(claves) & claves %in% activos]
    })
    output$creador_pedido <- renderUI({
      catalogo <- .asesores_catalogo(publicaciones()$crm$tablas, incluir_retirados = TRUE)
      claves <- creadores()
      nombres <- .asesor_nombre(claves, catalogo)
      opciones <- stats::setNames(claves, nombres)
      opciones <- opciones[order(names(opciones), opciones)]
      racafeForms::racafeInputSelect(ns("filtro_creador"), "Usuario que creó el pedido", opciones, multiple = TRUE,
                                     selected = intersect(isolate(input$filtro_creador), claves),
                                     empty_label = "Todos", uppercase = FALSE)
    })
    asesores <- reactive({
      activos <- .asesores_catalogo(publicaciones()$crm$tablas, solo_activos = TRUE)$usuario
      intersect(c(.asesor_provisional, perfiles()$responsable), activos)
    })
    output$asesor_cliente <- renderUI({
      catalogo <- .asesores_catalogo(publicaciones()$crm$tablas)
      nombre <- .asesor_nombre(asesores(), catalogo)
      opciones <- stats::setNames(asesores(), nombre)
      racafeForms::racafeInputSelect(ns("filtro_asesor"), "Asesor", opciones, multiple = TRUE,
                                     selected = intersect(isolate(input$filtro_asesor), asesores()),
                                     empty_label = "Todos", uppercase = FALSE)
    })

    reactive({
      actual <- filtros()
      actual$creador <- intersect(actual$creador, creadores())
      actual$asesor <- intersect(actual$asesor, asesores())
      # El texto vacío no es un código: si nadie cumple, el filtro deja la lista en cero y no a todos.
      if (any(lengths(actual[.prosp_filtros]))) actual$cliente <- c("", .prosp_filtrar(perfiles(), actual)$PerCod)
      actual
    })
  })
}
