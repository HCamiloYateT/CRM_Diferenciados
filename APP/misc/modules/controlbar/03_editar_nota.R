# Edición del formulario de notas y tareas ----

.comentarios_nota_ui <- function(datos, id) {
  d <- datos[datos$tarea_id %in% id, , drop = FALSE]
  if (!nrow(d)) return(NULL)
  d <- d[order(d$fecha), , drop = FALSE]
  if (.disponible_api("racafeModulos", "TimelineUI")) {
    eventos <- data.frame(Fecha = as.Date(d$fecha, tz = "America/Bogota"), Evento = d$autor,
                          Descripcion = d$comentario, Usuario = substring(.formato_fecha_crm(d$fecha), 12L))
    return(racafeModulos::TimelineUI(eventos, max_height = 180, agrupar = TRUE))
  }
  tags$ul(class = "list-unstyled", lapply(seq_len(nrow(d)), function(i) {
    tags$li(tags$strong(d$autor[i]), " · ", .formato_fecha_crm(d$fecha[i]), tags$p(d$comentario[i]))
  }))
}

# Guarda actividades y comentario; se detiene si otra sesión cambió la lista.
.guardar_edicion_nota <- function(raiz, id, comentario, actividades, originales, identidad) {
  usuario <- identidad$usuario
  if (!.crm_usuario_autenticado(usuario)) stop("La sesión no tiene usuario.", call. = FALSE)
  .gestion_actualizar(raiz, function(tablas) {
    registros <- .tablero_notas_datos(tablas, usuario, identidad$grupos, identidad$local)
    fila <- registros[registros$tarea_id %in% id, , drop = FALSE]
    if (nrow(fila) != 1L) stop("El registro ya no está disponible.", call. = FALSE)
    if (fila$Tipo == "list" && !is.null(actividades)) {
      d <- tablas$tarea_actividades
      propias <- d$tarea_id %in% id
      fechas <- tablas$tarea_actividad_cumplimiento
      detalle <- tablas$tarea_actividad_detalle
      if (!identical(.actividades_nota_lista(d, id, fechas, detalle), originales)) {
        stop("La lista cambió en otra sesión. Vuelva a abrir el registro.", call. = FALSE)
      }
      nuevas <- d[FALSE, , drop = FALSE]
      if (nrow(actividades)) {
        nuevas <- data.frame(tarea_id = id, PerCod = fila$PerCod, orden = seq_len(nrow(actividades)),
                             actividad = actividades$texto, cumplida = actividades$cumplida)
      }
      registradas <- which(actividades$cumplida & !is.na(actividades$fecha_cumplida))
      tablas$tarea_actividades <- rbind(d[!propias, , drop = FALSE], nuevas)
      tablas$tarea_actividad_cumplimiento <- rbind(fechas[!fechas$tarea_id %in% id, , drop = FALSE],
        data.frame(tarea_id = rep(id, length(registradas)), orden = registradas,
                   fecha = actividades$fecha_cumplida[registradas]))
      documentadas <- which(actividades$cumplida & (!is.na(actividades$autor) | !is.na(actividades$nota)))
      tablas$tarea_actividad_detalle <- rbind(detalle[!detalle$tarea_id %in% id, , drop = FALSE],
        data.frame(tarea_id = rep(id, length(documentadas)), orden = documentadas,
                   autor = actividades$autor[documentadas], nota = actividades$nota[documentadas]))
    }
    if (!is.na(comentario)) {
      tablas$tarea_comentarios <- rbind(tablas$tarea_comentarios,
        data.frame(comentario_id = basename(tempfile("comentario-")), tarea_id = id, autor = usuario,
                   fecha = Sys.time(), comentario = comentario))
    }
    tablas$tareas$actualizada[tablas$tareas$tarea_id %in% id] <- Sys.time()
    tablas
  }, usuario, "Editar comentarios y actividades", id)
}

# Servidor de edición de una nota o tarea existente.
.EditarNotas <- function(id, publicaciones, raiz, identidad, refrescar) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    registro <- reactiveVal(NULL)
    filas <- reactiveVal(data.frame(id = integer(), texto = character(), cumplida = logical(),
                                    fecha_cumplida = as.POSIXct(character()), autor = character(), nota = character()))
    secuencia <- 0L
    estados <- reactiveValues()
    observadores <- list()
    leer <- function() {
      d <- filas()
      for (i in seq_len(nrow(d))) {
        clave <- d$id[i]
        d$texto[i] <- input[[paste0("actividad_", clave)]] %||% d$texto[i]
        estado <- estados[[as.character(clave)]]
        d$cumplida[i] <- estado$cumplida
        d$fecha_cumplida[i] <- estado$fecha
        d$autor[i] <- estado$autor
        d$nota[i] <- if (estado$cumplida) .gestion_texto(input[[paste0("nota_", clave)]] %||% d$nota[i]) else NA
      }
      d
    }
    limpiar_fila <- function(indice) {
      clave <- as.character(indice)
      for (observador in observadores[[clave]]) observador$destroy()
      observadores[[clave]] <<- NULL
      estados[[clave]] <- NULL
      output[[paste0("estado_actividad_", indice)]] <- NULL
      output[[paste0("fecha_actividad_", indice)]] <- NULL
      output[[paste0("nota_actividad_", indice)]] <- NULL
    }
    observar_fila <- function(indice, cumplida = FALSE, fecha = as.POSIXct(NA_character_),
                              autor = NA_character_) {
      force(indice)
      clave <- as.character(indice)
      boton <- paste0("cumplida_", indice)
      estados[[clave]] <- list(cumplida = cumplida, fecha = fecha, autor = autor)
      output[[paste0("estado_actividad_", indice)]] <- renderUI({
        .boton_estado_actividad(ns, boton, isTRUE(estados[[clave]]$cumplida))
      })
      output[[paste0("fecha_actividad_", indice)]] <- renderUI({
        estado <- estados[[clave]]
        if (!isTRUE(estado$cumplida)) return(NULL)
        fecha <- .formato_fecha_crm(estado$fecha)
        tags$small(class = "d-block text-muted text-nowrap", role = "status",
                   if (is.na(fecha)) "Fecha de cumplimiento sin registrar" else paste("Cumplida el", fecha),
                   if (!is.na(estado$autor)) {
                     d <- .asesores_catalogo(publicaciones()$crm$tablas)
                     paste("·", .asesor_nombre(estado$autor, d))
                   })
      })
      output[[paste0("nota_actividad_", indice)]] <- renderUI({
        if (!isTRUE(estados[[clave]]$cumplida)) return(NULL)
        d <- isolate(filas())
        nota <- d$nota[match(indice, d$id)]
        racafeForms::racafeInputText(paste0("nota_", indice), label = NULL,
                                     placeholder = "Nota de la actividad", value = if (is.na(nota)) "" else nota,
                                     ns = ns)
      })
      observadores[[clave]] <<- list(
        observeEvent(input[[boton]], {
          activa <- !isTRUE(estados[[clave]]$cumplida)
          estados[[clave]] <- list(cumplida = activa, fecha = if (activa) Sys.time() else as.POSIXct(NA_character_),
                                   autor = if (activa) identidad$usuario else NA_character_)
        }),
        observeEvent(input[[paste0("quitar_", indice)]], {
          d <- leer()
          filas(d[d$id != indice, , drop = FALSE])
          limpiar_fila(indice)
        })
      )
    }
    cerrar <- function() {
      for (indice in filas()$id) limpiar_fila(indice)
      filas(filas()[FALSE, , drop = FALSE])
      registro(NULL)
      removeModal()
    }
    output$actividades <- renderUI({
      d <- filas()
      lapply(seq_len(nrow(d)), function(i) {
        fecha <- uiOutput(ns(paste0("fecha_actividad_", d$id[i])), inline = TRUE, class = "flex-shrink-0 ml-2")
        tagList(.actividad_nota_ui(ns, d$id[i], i, d$texto[i], fecha),
                uiOutput(ns(paste0("nota_actividad_", d$id[i]))))
      })
    })
    observeEvent(input$agregar, {
      secuencia <<- secuencia + 1L
      filas(rbind(leer(), data.frame(id = secuencia, texto = "", cumplida = FALSE,
                                     fecha_cumplida = as.POSIXct(NA_character_),
                                     autor = NA_character_, nota = NA_character_)))
      observar_fila(secuencia)
    })
    observeEvent(input$cancelar, cerrar())
    observeEvent(input$guardar, {
      ctx <- registro()
      req(!is.null(ctx))
      comentario <- .gestion_texto(input$comentario)
      d <- if (ctx$tarea) leer()
      if (!is.null(d) && any(!nzchar(trimws(d$texto)))) {
        return(racafeForms::racafeNotify(session, "Complete o quite las actividades vacías", type = "warning"))
      }
      if (!is.null(d)) d$texto <- trimws(d$texto)
      tryCatch({
        .guardar_edicion_nota(raiz, ctx$id, comentario, d, ctx$originales, identidad)
        cerrar()
        refrescar()
        racafeForms::racafeNotify(session, "Registro actualizado", type = "success")
      }, error = function(e) {
        racafeForms::racafeNotify(session, "No se pudo actualizar", conditionMessage(e), type = "error")
      })
    })
    function(fila) {
      tablas <- publicaciones()$crm$tablas
      originales <- .actividades_nota_lista(.gestion_filas(tablas, "tarea_actividades"), fila$tarea_id,
                                            .gestion_filas(tablas, "tarea_actividad_cumplimiento"),
                                            .gestion_filas(tablas, "tarea_actividad_detalle"))
      comentarios <- .gestion_filas(tablas, "tarea_comentarios")
      comentarios$autor <- .asesor_nombre(comentarios$autor, .asesores_catalogo(tablas))
      for (indice in filas()$id) limpiar_fila(indice)
      ids <- secuencia + seq_along(originales$textos)
      secuencia <<- secuencia + length(ids)
      filas(data.frame(id = ids, texto = originales$textos, cumplida = originales$cumplidas,
                       fecha_cumplida = originales$fechas, autor = originales$autores, nota = originales$notas))
      for (i in seq_along(ids)) {
        observar_fila(ids[i], originales$cumplidas[i], originales$fechas[i], originales$autores[i])
      }
      tarea <- fila$Tipo == "list"
      registro(list(id = fila$tarea_id, tarea = tarea, originales = originales))
      showModal(racafeForms::racafeModalDetail(
        title = if (tarea) "Editar tarea" else "Editar nota", size = "subventana3",
        racafeForms::racafeForm(
          racafeForms::racafeInfoItem("Título", fila$asunto),
          racafeForms::racafeFormRow(
            racafeForms::racafeInfoItem("Creado por", fila$Creador),
            racafeForms::racafeInfoItem("Fecha de creación", format(fila$Creada, "%d/%m/%y"),
                                        empty = "Fecha sin registrar"),
            racafeForms::racafeInfoItem("Asignado a", fila$NombreResponsable),
            columns = 3L, responsive = "auto"
          ),
          racafeForms::racafeInfoItem("Descripción", fila$resultado),
          racafeForms::racafeInfoItem("Cronología de comentarios", .comentarios_nota_ui(comentarios, fila$tarea_id),
                                      empty = "Sin comentarios"),
          racafeForms::racafeInputTextArea("comentario", "Añadir comentario", rows = 3, ns = ns),
          if (tarea) div(class = "nota-actividades-contenedor",
                         div(class = "nota-actividades-header",
                             racafeForms::racafeButton("agregar", "Añadir", icon = "plus", size = "xxs", ns = ns)),
                         uiOutput(ns("actividades"))),
          variant = "plain"
        ),
        footer = racafeForms::racafeModalFooter(
          racafeForms::racafeButtonCancel("cancelar", ns = ns),
          racafeForms::racafeButton("guardar", "Guardar", icon = "check", variant = "primary", size = "xs", ns = ns)
        )
      ))
    }
  })
}
