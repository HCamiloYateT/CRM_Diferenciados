# Prospección: tablero y vista de cada etapa ----

# Etapas que reúne cada vista.
.prosp_vistas <- list(contactos = "CONTACTO", prospectos = "PROSPECTO", leads = "LEAD",
                      clientes = c("CLIENTE_NUEVO", "CLIENTE_ACTIVO"), clientes_recuperar = "A_RECUPERAR",
                      descartados = "DESCARTADO")
# Título de cada columna del tablero; el nombre es la etapa a la que se arrastra la tarjeta.
.prosp_columnas <- c(CONTACTO = "Contacto", PROSPECTO = "Prospecto", LEAD = "Lead", CLIENTE_ACTIVO = "Cliente",
                     A_RECUPERAR = "Por recuperar", DESCARTADO = "Descartado")
.prosp_dimensiones <- c("Origen" = "origen", "País" = "pais", "Tipo de comprador" = "comprador",
                        "Responsable" = "Responsable")

.prosp_encabezado <- function(ns, titulo, nuevo = FALSE) {
  tagList(div(class = "d-flex flex-wrap align-items-center justify-content-between", h1(class = "mb-0", titulo),
              if (nuevo) .boton(ns("nuevo"), "Nuevo contacto", "plus")), .prosp_fuente_ui(ns))
}

.prosp_selector <- function(ns, id, etiqueta, opciones, ...) {
  racafeForms::racafeInputSelect(id, etiqueta, opciones, uppercase = FALSE, search = FALSE, ns = ns, ...)
}

# Tablero ----

# Interfaz del tablero: filtros y una columna por etapa; clientes nuevos y activos comparten la suya.
ProspeccionKanbanUI <- function(id) {
  ns <- NS(id)
  columnas <- lapply(names(.prosp_columnas), function(etapa) {
    colapsar <- tags$button(type = "button", class = "kb-collapse-toggle", `data-kb-toggle` = "true",
                            title = paste("Colapsar", .prosp_columnas[[etapa]]), `aria-expanded` = "true",
                            icon("chevron-down"))
    columna <- racafeModulos::ColumnaKanbanUI(
      .prosp_columnas[[etapa]], cuerpo = uiOutput(ns(paste0("tarjetas_", etapa)), class = "kb-cards"), cantidad = 0,
      color = .colores_etapa_crm[[etapa]], header_filled = FALSE,
      acciones = tagList(uiOutput(ns(paste0("alerta_", etapa)), inline = TRUE), colapsar))
    columna <- htmltools::tagQuery(columna)$find(".kpb-col-count")$empty()$
      append(textOutput(ns(paste0("cantidad_", etapa)), inline = TRUE))$allTags()
    div(class = "kpb-slot", style = "min-width:250px;", `data-kb-stage` = etapa, columna)
  })
  tablero <- tagAppendAttributes(racafeModulos::TableroKanbanUI(columnas, ns = ns), class = "rm-task-board-shared")
  div(class = "crm-vista crm-tareas-form", .prosp_encabezado(ns, "Kanban", nuevo = TRUE),
      racafeForms::racafeForm(variant = "plain", racafeForms::racafeFormRow(columns = 4L, responsive = "fixed",
        racafeForms::racafeInputText("buscar", "Buscar", placeholder = "Empresa, código o persona", ns = ns),
        uiOutput(ns("filtro_responsable")),
        .prosp_selector(ns, "comprador", "Tipo de comprador", .prosp_compradores, multiple = TRUE,
                        empty_label = "Todos"),
        .prosp_selector(ns, "origen", "Origen", c(.prosp_origenes, .prosp_carga$origen), multiple = TRUE,
                        empty_label = "Todos"))),
      .titulo_seccion("Etapas", metodologia = .prosp_metodologia,
                      descripcion = "Arrastre una tarjeta o use su menú para cambiarla de etapa."),
      tablero)
}

# Datos de la tarjeta que ayudan a decidir la siguiente acción en cada etapa.
.prosp_tarjeta <- function(fila, ns, simulado) {
  dato <- function(etiqueta, valor) racafeForms::racafeInfoItem(etiqueta, valor, empty = "Sin dato")
  numero <- function(campo, tipo = "entero") .presupuesto_formato(fila[[campo]], tipo)
  cliente <- fila$etapa %in% .prosp_clientes
  contexto <- if (cliente) paste("Último pedido:", .formato_fecha_crm(fila$ultimo)) else
    if (fila$etapa == "DESCARTADO") paste0(fila$motivo, " · desde ", .etapas_crm[fila$previa]) else
    paste(stats::na.omit(c(fila$pais, fila$comprador, fila$origen)), collapse = " · ")
  cuerpo <- if (cliente) {
    tagList(dato("Código", fila$PerCod), dato("País", fila$pais), dato("Sacos, 12 meses", numero("sacos_anio")),
            dato("Pedidos", numero("pedidos")), dato("Ventana", paste(numero("ventana"), "días")))
  } else {
    tagList(dato("Contacto", fila$contacto), dato("Potencial", paste(numero("sacos"), "sacos al año")),
            dato("Margen", paste(numero("margen", "unit"), "US¢/lb")),
            dato("En etapa", .formato_fecha_crm(fila$ingreso)))
  }
  acciones <- .prosp_disponibles(fila, simulado)
  menu <- racafeModulos::MenuAccionesUI(fila$empresa_id,
    stats::setNames(vapply(.prosp_acciones[acciones], `[[`, character(1), "titulo"), acciones), ns = ns,
    config = lapply(.prosp_acciones, function(x) list(icono = x$icono, color = "#495057")))
  tarjeta <- racafeModulos::TarjetaKanbanUI(fila$empresa,
    responsables = tagList(racafeForms::racafeStatusBadge(fila$Responsable, size = "xs"),
                           if (fila$etapa == "CLIENTE_NUEVO") racafeForms::racafeStatusBadge("Nuevo", "info", "xs")),
    contexto = contexto,
    cuerpo = cuerpo, menu = menu, color = .colores_etapa_crm[[fila$etapa]], codigo = fila$empresa_id,
    origen = fila$etapa, destinos = .prosp_destinos(fila$etapa, fila$previa))
  if (!.prosp_con_alerta(fila$etapa)) return(tarjeta)
  nivel <- c("ok", "warning", "critical")[findInterval(fila$dias, .prosp_alertas) + 1L]
  htmltools::tagAppendChild(tarjeta, tags$span(class = paste0("kpb-sla mt-1 kpb-sla-", nivel),
                                               icon("clock"), paste(fila$dias, "días sin gestión")))
}

.prosp_con_alerta <- function(etapa) etapa %in% c(.prosp_previas, "A_RECUPERAR")

# Servidor del tablero: tarjetas, conteos, alertas y cambio de etapa.
ProspeccionKanban <- function(id, prosp, acciones) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    sin_gestion <- reactiveVal(character())
    .prosp_fuente_server(input, output, session, prosp)
    output$filtro_responsable <- renderUI({
      opciones <- sort(unique(prosp$base()$Responsable))
      .prosp_selector(ns, "responsable", "Responsable", opciones, multiple = TRUE, empty_label = "Todos",
                      selected = intersect(isolate(input$responsable), opciones))
    })
    buscar <- debounce(reactive(tolower(trimws(input$buscar %||% ""))), 250)
    visibles <- reactive({
      d <- prosp$base()
      if (length(input$responsable)) d <- d[d$Responsable %in% input$responsable, , drop = FALSE]
      if (length(input$comprador)) d <- d[d$comprador %in% input$comprador, , drop = FALSE]
      if (length(input$origen)) d <- d[d$origen %in% input$origen, , drop = FALSE]
      if (nzchar(buscar())) {
        d <- d[grepl(buscar(), tolower(paste(d$empresa, d$PerCod, d$contacto)), fixed = TRUE), , drop = FALSE]
      }
      d
    })
    for (vista in .prosp_vistas) local({
      etapas <- vista
      etapa <- utils::tail(etapas, 1L)
      limite <- reactiveVal(50L)
      # Primero lo que lleva más tiempo sin gestión; en las demás etapas, lo más reciente.
      filas <- reactive({
        d <- visibles()
        d <- d[d$etapa %in% etapas, , drop = FALSE]
        if (etapa %in% sin_gestion()) d <- d[d$dias >= .prosp_alertas[1L], , drop = FALSE]
        orden <- if (.prosp_con_alerta(etapa)) -d$dias else
          -as.numeric(if (etapa == "DESCARTADO") d$ingreso else d$ultimo)
        d[order(orden), , drop = FALSE]
      })
      output[[paste0("cantidad_", etapa)]] <- renderText(nrow(filas()))
      output[[paste0("tarjetas_", etapa)]] <- renderUI({
        d <- filas()
        if (!nrow(d)) return(.nota("Sin registros en esta etapa.", "empty"))
        simulado <- isolate(prosp$simulado())
        tarjetas <- lapply(seq_len(min(nrow(d), limite())), function(i) {
          .prosp_tarjeta(as.list(d[i, , drop = FALSE]), ns, simulado)
        })
        tagList(tarjetas, if (nrow(d) > limite()) .boton(ns(paste0("mas_", etapa)), "Mostrar 50 más", "plus"))
      })
      observeEvent(input[[paste0("mas_", etapa)]], limite(limite() + 50L))
      if (.prosp_con_alerta(etapa)) {
        output[[paste0("alerta_", etapa)]] <- renderUI({
          activa <- etapa %in% sin_gestion()
          titulo <- paste("Ver solo los de", .prosp_alertas[1L], "días o más sin gestión")
          tagAppendAttributes(racafeForms::racafeButton(paste0("filtrar_", etapa), NULL, icon = "clock", size = "xxs",
                                                        title = titulo, ns = ns,
                                                        variant = if (activa) "primary" else "secondary"),
                              `aria-label` = titulo, `aria-pressed` = tolower(as.character(activa)))
        })
        observeEvent(input[[paste0("filtrar_", etapa)]], {
          activas <- sin_gestion()
          sin_gestion(if (etapa %in% activas) setdiff(activas, etapa) else c(activas, etapa))
        })
      }
    })
    observeEvent(input$nuevo, acciones$nuevo())
    observeEvent(input$AccionSeleccionada, acciones$abrir(input$AccionSeleccionada$accion,
                                                          input$AccionSeleccionada$codigo))
    # Arrastrar solo abre el formulario: la tarjeta se mueve cuando el cambio queda guardado.
    observeEvent(input$MoverTarjeta, {
      x <- input$MoverTarjeta
      accion <- if (x$hacia == "DESCARTADO") "descartar" else if (x$desde == "DESCARTADO") "reactivar" else "promover"
      acciones$abrir(accion, x$codigo, x$hacia)
    })
  })
}

# Barras horizontales con las diez categorías principales.
.prosp_barras <- function(valores, etiqueta, formato = "entero") {
  validate(need(length(valores) > 0, "Sin registros para graficar."))
  valores <- utils::head(valores, 10L)
  textos <- vapply(valores, .presupuesto_formato, character(1), formato)
  nombres <- htmltools::htmlEscape(names(valores))
  margen <- list(l = 24 + 8 * max(nchar(strtrim(nombres, 28L))), r = 48)
  p <- plotly::plot_ly(x = as.numeric(valores), y = nombres, type = "bar", orientation = "h", height = 300,
                       marker = list(color = .presupuesto_colores_grafica[["real"]]), text = textos,
                       textposition = "outside", cliponaxis = FALSE,
                       hovertemplate = .plotly_hover_crm("%{y}", etiqueta, "%{text}"))
  .presupuesto_plot(p, list(hovermode = "closest", bargap = 0.35, margin = margen,
    xaxis = list(title = "", showticklabels = FALSE, rangemode = "tozero"),
    yaxis = list(title = "", automargin = TRUE, categoryorder = "array", categoryarray = rev(nombres),
                 tickmode = "array", tickvals = nombres, ticktext = strtrim(names(valores), 28L))))
}
