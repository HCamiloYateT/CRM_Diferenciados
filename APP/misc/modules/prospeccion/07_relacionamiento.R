# Prospección: bitácora de relacionamiento y recordatorios ----

.prosp_eventos_iconos <- c(REGISTRO = "user-plus", ETAPA = "arrow-right", Comentario = "comment", Llamada = "phone",
                           Visita = "location-dot", `Reunión` = "users", Correo = "envelope", Feria = "store",
                           Otro = "comments", WhatsApp = "comment-dots")

.prosp_linea_tiempo <- function(id, items, vacio, ...) {
  racafeShiny::racafeTimeline(id, items = items, title = NULL, showHeader = FALSE, variant = "compact",
                              maxHeight = 300, bordered = FALSE, emptyText = vacio, ...)
}

# Bitácora: gestiones y cambios de etapa, del más reciente al más antiguo.
.prosp_bitacora <- function(id, eventos, catalogo) {
  .prosp_linea_tiempo(id, vacio = "Sin gestiones registradas aún.", items = lapply(seq_len(nrow(eventos)), function(i) {
    e <- as.list(eventos[i, , drop = FALSE])
    gestion <- e$tipo == "GESTION"
    titulo <- if (gestion) e$motivo else if (e$tipo == "ETAPA") paste("Pasó a", .etapas_crm[e$hacia]) else "Registro"
    detalle <- if (gestion) e$detalle else paste(stats::na.omit(c(e$motivo, e$detalle)), collapse = " · ")
    icono <- .prosp_eventos_iconos[if (gestion) e$motivo else e$tipo]
    racafeShiny::racafeTimelineItem(paste0("evento_", i), titulo, e$fecha,
      description = if (!is.na(.gestion_texto(detalle))) detalle, collapsible = FALSE, separator = FALSE,
      marker = icon(if (is.na(icono)) "comments" else icono[[1L]]), user = .asesor_nombre(e$usuario, catalogo))
  }))
}

# Recordatorios de la entidad: primero los pendientes, por fecha.
.prosp_recordatorios_ui <- function(ns, d, catalogo, cumplir) {
  estados <- c(PENDIENTE = "Pendiente", REALIZADA = "Cumplido", CANCELADA = "Cancelado", ARCHIVADO = "Archivado")
  items <- lapply(seq_len(nrow(d)), function(i) {
    x <- as.list(d[i, , drop = FALSE])
    pendiente <- x$estado == "PENDIENTE"
    vencido <- pendiente && x$fecha < Sys.time()
    racafeShiny::racafeTimelineItem(x$tarea_id, x$canal, x$fecha, description = x$resultado,
      marker = icon(.prosp_eventos_iconos[[x$canal]]), collapsible = FALSE, separator = FALSE,
      user = .asesor_nombre(x$responsable, catalogo), status = if (vencido) "Vencido" else estados[[x$estado]],
      statusColor = if (vencido) "danger" else if (pendiente) "warning" else
        if (x$estado == "REALIZADA") "success" else "secondary",
      footer = if (x$estado == "REALIZADA") {
        paste("Cumplido el", format(x$actualizada, "%d/%m/%Y %H:%M", tz = "America/Bogota"))
      },
      # Un solo evento para todos los botones: lleva el código de la tarea.
      actions = if (pendiente && cumplir) {
        tagAppendAttributes(
          racafeForms::racafeButton(paste0("cumplir_", x$tarea_id), "Marcar cumplido", icon = "check", size = "xxs",
                                    variant = "ghost", ns = ns),
          onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'})", ns("cumplir"), x$tarea_id))
      })
  })
  .prosp_linea_tiempo(ns("linea_recordatorios"), items, "Sin recordatorios programados.", order = "none")
}

# Ventana de relacionamiento: a la izquierda se registra y a la derecha queda la bitácora.
.RelacionamientoUI <- function(ns, asesores, propio, personas, persona = NULL) {
  requerido <- racafeCore::Obligatorio
  area <- function(...) racafeForms::racafeInputTextArea(..., rows = 4, ns = ns)
  boton <- function(id, etiqueta, icono) {
    racafeForms::racafeFormFooter(racafeForms::racafeButton(id, etiqueta, icon = icono, size = "xs", ns = ns),
                                  align = "right")
  }
  columnas <- function(titulo, formulario, titulo_lista, lista) {
    fluidRow(
      column(12, class = "col-lg-6", .subtitulo(titulo, tags$h3),
             racafeForms::racafeForm(size = "compact", variant = "plain", formulario)),
      column(12, class = "col-lg-6", .subtitulo(titulo_lista, tags$h3), uiOutput(ns(lista))))
  }
  con_quien <- function(id) {
    .prosp_selector(ns, id, "Persona", personas, selected = persona, empty_label = "Sin persona específica")
  }
  manana <- as.POSIXct(paste(.HoyProductos() + 1L, "09:00"), tz = "America/Bogota")
  tagList(
    .titulo_seccion("Relacionamiento"),
    columnas("Nueva gestión", tagList(
      racafeForms::racafeFormRow(responsive = "fixed", con_quien("persona"),
        .prosp_selector(ns, "medio", requerido("Tipo de gestión"), .prosp_medios, empty_label = "Seleccione…")),
      area("detalle", requerido("Comentario"), placeholder = "Describa la gestión realizada"),
      boton("guardar", "Guardar gestión", "check")), "Bitácora", "bitacora"),
    .titulo_seccion("Recordatorios", descripcion = paste("Cada uno crea una tarea para el asesor en Notas y tareas;",
                                                         "se puede cumplir desde aquí o desde allá.")),
    columnas("Programar recordatorio", tagList(
      racafeForms::racafeFormRow(responsive = "fixed",
        racafeForms::racafeInputSelect("asesor", requerido("Asesor"), asesores, selected = intersect(propio, asesores),
                                       empty_label = "Seleccione…", uppercase = FALSE, ns = ns),
        .prosp_selector(ns, "canal", requerido("Canal"), .prosp_canales, empty_label = "Seleccione…")),
      racafeForms::racafeFormRow(responsive = "fixed", con_quien("persona_recordatorio"),
        racafeForms::racafeInputDateTime("fecha", requerido("Fecha y hora"), value = manana, min = Sys.time(),
                                         ns = ns)),
      area("mensaje", requerido("Mensaje"), placeholder = "Qué se debe hacer y con quién"),
      boton("programar", "Programar", "calendar-plus")), "Recordatorios programados", "recordatorios"))
}

# Servidor de relacionamiento. Devuelve la función que abre la ventana de una entidad.
.Relacionamiento <- function(id, prosp, publicaciones) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    entidad <- reactiveVal(NULL)
    catalogo <- reactive(.asesores_catalogo(publicaciones()$crm$tablas))
    # Cumplir una tarea exige lo mismo que en Notas y tareas.
    puede_cumplir <- reactive({
      prosp$simulado() || (!prosp$identidad$local && .crm_es_admin(prosp$identidad$usuario, prosp$identidad$grupos))
    })
    output$bitacora <- renderUI({
      d <- prosp$eventos()
      .prosp_bitacora(ns("linea_bitacora"), d[d$empresa_id %in% req(entidad())$empresa_id, , drop = FALSE], catalogo())
    })
    output$recordatorios <- renderUI({
      d <- .prosp_recordatorios(prosp$fuente()$tablas, req(entidad())$empresa_id)
      .prosp_recordatorios_ui(ns, d, catalogo(), puede_cumplir())
    })
    escribir <- function(funcion, motivo) {
      if (prosp$sin_permiso()) return(FALSE)
      tryCatch({
        prosp$escribir(funcion, motivo, entidad()$empresa_id)
        racafeForms::racafeNotify(session, motivo, type = "success")
        TRUE
      }, error = function(e) {
        racafeForms::racafeNotify(session, "No se pudo guardar", conditionMessage(e), type = "error")
        FALSE
      })
    }
    observeEvent(input$guardar, {
      e <- req(entidad())
      campos <- list(medio = input$medio, detalle = input$detalle, persona = input$persona)
      guardado <- escribir(function(t, operacional, corte, usuario) {
        .prosp_gestionar(t, operacional, corte, e$empresa_id, e$etapa, campos, usuario)
      }, "Gestión registrada")
      if (guardado) updateTextAreaInput(session, "detalle", value = "")
    })
    observeEvent(input$programar, {
      e <- req(entidad())
      campos <- list(asesor = input$asesor, canal = input$canal, fecha = input$fecha, mensaje = input$mensaje,
                     persona = input$persona_recordatorio)
      tarea <- basename(tempfile("tarea-"))
      guardado <- escribir(function(t, operacional, corte, usuario) {
        .prosp_recordar(t, operacional, corte, e$empresa_id, campos, usuario, tarea)
      }, "Recordatorio programado")
      if (!guardado) return(invisible(NULL))
      updateTextAreaInput(session, "mensaje", value = "")
      if (prosp$simulado()) return(invisible(NULL))
      .correo_notificar(session, tarea, list(tipo = "SEGUIMIENTO", asunto = paste(campos$canal, "·", e$empresa),
        resultado = paste0(format(campos$fecha, "%H:%M", tz = "America/Bogota"), " · ", campos$mensaje),
        seguimiento = .prosp_dia(campos$fecha), prioridad = "MEDIA", responsable = campos$asesor),
        prosp$identidad$usuario, catalogo(), e$empresa)
    })
    observeEvent(input$cumplir, {
      req(puede_cumplir())
      id <- req(entidad())$empresa_id
      tarea <- input$cumplir
      escribir(function(t, operacional, corte, usuario) .prosp_cumplir(t, id, tarea), "Recordatorio cumplido")
    })
    function(fila, persona = NULL) {
      if (prosp$sin_permiso()) return(invisible(NULL))
      entidad(fila)
      activos <- .asesores_catalogo(publicaciones()$crm$tablas, solo_activos = TRUE)
      personas <- .prosp_directorio(prosp$fuente()$tablas, fila$empresa_id, fila$PerCod)
      showModal(racafeForms::racafeModalDetail(
        title = paste(c(stats::na.omit(fila$PerCod), fila$empresa), collapse = " - "), size = "ventana",
        .prosp_etapa_vigente(fila), .RelacionamientoUI(ns, stats::setNames(activos$usuario, activos$nombre),
                                                       .asesor_usuario(prosp$identidad$usuario %||% ""),
                                                       stats::setNames(personas$contacto_id, personas$nombre), persona),
        footer = racafeForms::racafeModalFooter(modalButton("Cerrar"))))
    }
  })
}
