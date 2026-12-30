# Filtros globales ----

# Los filtros van de quién compra a qué compra y cuándo. Las fechas solo aparecen al dejar de incluirlas todas.
FiltrosUI <- function(id) {
  ns <- NS(id)
  elegir <- function(campo, etiqueta, opciones = NULL, vacio = "Todos") {
    racafeForms::racafeInputSelect(ns(paste0("filtro_", campo)), etiqueta, opciones, multiple = TRUE,
                                   empty_label = vacio, uppercase = FALSE)
  }
  fila <- function(...) racafeForms::racafeFormRow(..., responsive = "fixed")
  racafeForms::racafeForm(
    racafeForms::racafeFormGroup(
      title = "Cliente",
      fila(elegir("region", "Región", names(.prosp_regiones), "Todas"), elegir("ubicacion", "País")),
      fila(elegir("comprador", "Tipo de comprador", .prosp_compradores), elegir("foco", "Foco", .prosp_focos)),
      elegir("asesor", "Asesor")
    ),
    racafeForms::racafeFormGroup(
      title = "Producto",
      fila(elegir("marca", "Marca", vacio = "Todas"), elegir("nombre", "Nombre comercial"))
    ),
    racafeForms::racafeFormGroup(
      title = "Pedido",
      elegir("creador", "Usuario que creó el pedido"),
      racafeForms::racafeInputSwitch(ns("creacion_todas"), "Todas las fechas de creación", value = TRUE),
      conditionalPanel(
        "!input.creacion_todas", ns = ns,
        fila(racafeForms::racafeInputDate(ns("creacion_desde"), "Creación desde",
                                          value = as.Date(format(.HoyProductos(), "%Y-01-01"))),
             racafeForms::racafeInputDate(ns("creacion_hasta"), "Creación hasta", value = .HoyProductos()))
      ),
      racafeForms::racafeInputSwitch(ns("embarque_todos"), "Todos los meses de embarque", value = TRUE),
      conditionalPanel("!input.embarque_todos", ns = ns, uiOutput(ns("rango_embarque")))
    ),
    racafeForms::racafeFormFooter(
      racafeForms::racafeButton(ns("limpiar_filtros"), "Limpiar", icon = "rotate-left", variant = "secondary"),
      racafeForms::racafeButton(ns("aplicar_filtros"), "Aplicar filtros", icon = "check", variant = "primary")
    ),
    size = "compact", variant = "plain"
  )
}

# Servidor de los filtros globales: opciones disponibles y aplicación. `perfiles` es la base completa de clientes, de
# la que salen su región, país, tipo de comprador, foco y asesor.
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
                   ubicacion = input$filtro_ubicacion, comprador = input$filtro_comprador, foco = input$filtro_foco,
                   marca = input$filtro_marca, nombre = input$filtro_nombre, percod = ""))
    })
    observeEvent(input$limpiar_filtros, {
      for (campo in c("region", "ubicacion", "comprador", "foco", "asesor", "marca", "nombre", "creador")) {
        racafeForms::racafeUpdateSelect(session, paste0("filtro_", campo), selected = character())
      }
      for (campo in c("creacion_todas", "embarque_todos")) {
        racafeForms::racafeUpdateSwitch(session, campo, value = TRUE)
      }
      filtros(list(percod = ""))
    })
    # Las opciones salen de los datos y lo elegido se conserva si existe.
    ofrecer <- function(campo, opciones) {
      entrada <- paste0("filtro_", campo)
      racafeForms::racafeUpdateSelect(session, entrada, choices = opciones,
                                      selected = intersect(isolate(input[[entrada]]), opciones))
    }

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
    observe({
      nombres <- .asesor_nombre(creadores(), .asesores_catalogo(publicaciones()$crm$tablas, incluir_retirados = TRUE))
      opciones <- stats::setNames(creadores(), nombres)
      ofrecer("creador", opciones[order(names(opciones), opciones)])
    })
    asesores <- reactive({
      activos <- .asesores_catalogo(publicaciones()$crm$tablas, solo_activos = TRUE)$usuario
      intersect(c(.asesor_provisional, perfiles()$responsable), activos)
    })
    observe({
      nombres <- .asesor_nombre(asesores(), .asesores_catalogo(publicaciones()$crm$tablas))
      ofrecer("asesor", stats::setNames(asesores(), nombres))
    })
    # Cada país pertenece a una región: al elegir regiones solo quedan sus países.
    observe({
      d <- perfiles()
      if (length(input$filtro_region)) d <- d[d$region %in% input$filtro_region, , drop = FALSE]
      ofrecer("ubicacion", sort(unique(stats::na.omit(d$pais))))
    })
    observe({
      lineas <- .tabla_fuente(publicaciones(), "lineas_pedido")
      ofrecer("marca", .comercial_vendidos(lineas, "MrcNom"))
      ofrecer("nombre", .comercial_vendidos(lineas, "MCNom"))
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
