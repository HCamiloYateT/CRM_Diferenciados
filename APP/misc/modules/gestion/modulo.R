# Agenda, oportunidades, ofertas, muestras y contactos ----

.gestion_vistas <- c(contactos = "contacto", actividades = "tarea",
                     negociaciones = "oferta", muestras = "muestra",
                     solicitudes = "muestra", envios = "muestra", evaluaciones = "muestra", seguimiento = "muestra",
                     indicadores = "muestra")

.gestion_tablas <- c(contacto = "contactos", tarea = "tareas", oportunidad = "oportunidades",
                     oferta = "ofertas", muestra = "muestras")

GestionUI <- function(id, titulo) {
  ns <- shiny::NS(id)
  div(class = "crm-vista", h1(titulo),
      div(class = "crm-indicadores-filtros",
          .selector_clientes(ns("cliente"), "Filtrar cliente"),
          .boton(ns("nuevo"), "Registrar", "plus"), .boton(ns("editar"), "Actualizar registro", "pen"),
          if (unname(.gestion_vistas[id]) == "muestra") {
            .boton(ns("proxima"), "Próxima acción", "calendar-check")
          }),
      uiOutput(ns("seleccion")), uiOutput(ns("estado")),
      .tabla_ui(ns("tabla")))
}

.gestion_agenda <- function(tareas, hoy = .HoyProductos()) {
  tareas$vencida <- tareas$estado == "PENDIENTE" & !is.na(tareas$seguimiento) & tareas$seguimiento < hoy
  tareas[order(tareas$estado != "PENDIENTE", tareas$seguimiento, -as.numeric(tareas$fecha), na.last = TRUE), ,
         drop = FALSE]
}

# Servidor de las vistas de gestión: filtro por cliente, tabla y acciones del registro.
GestionServer <- function(id, publicaciones, operativo, abrir) {
  shiny::moduleServer(id, function(input, output, session) {
    tipo <- unname(.gestion_vistas[id])
    tabla <- unname(.gestion_tablas[tipo])
    datos <- shiny::reactive({
      t <- publicaciones()$crm$tablas
      d <- .gestion_filas(t, tabla)
      clientes <- operativo()$clientes
      if (!is.null(clientes)) d <- d[d$PerCod %in% clientes$PerCod, , drop = FALSE]
      if (nzchar(input$cliente %||% "")) d <- d[d$PerCod == input$cliente, , drop = FALSE]
      if (tipo == "tarea") {
        d <- .gestion_agenda(d)
        prioridades <- t$tarea_prioridad
        d$prioridad <- prioridades$prioridad[match(d$tarea_id, prioridades$tarea_id)]
        if (is.null(d$prioridad)) d$prioridad <- rep(NA_character_, nrow(d))
        d$prioridad[is.na(d$prioridad)] <- "MEDIA"
        if (id == "actividades") d <- d[d$estado == "REALIZADA", , drop = FALSE]
      }
      if (id == "solicitudes") d <- d[d$estado %in% c("SOLICITADA", "EN_PREPARACION"), , drop = FALSE]
      if (id == "envios") d <- d[d$estado %in% c("ENVIADA", "PENDIENTE_RESPUESTA"), , drop = FALSE]
      if (id == "evaluaciones") d <- d[d$estado %in% c("APROBADA", "RECHAZADA"), , drop = FALSE]
      if (id == "seguimiento") d <- d[d$estado == "APROBADA" & is.na(d$pedido_id), , drop = FALSE]
      d
    })
    observeEvent(operativo()$clientes, {
      .actualizar_selector_clientes(session, "cliente", operativo()$clientes, input$cliente)
    }, ignoreNULL = FALSE)
    llave <- .gestion_contratos()[[tabla]]$clave
    output$seleccion <- renderUI({
      d <- datos()
      if (!nrow(d)) return(NULL)
      etiqueta <- intersect(c("asunto", "producto", "nombre"), names(d))[1L]
      d <- .etiquetar_clientes(d, operativo()$clientes)
      rotulo <- paste(d[[etiqueta]], d[[llave]], sep = " · ")
      asociados <- !is.na(d$PerCod)
      rotulo[asociados] <- paste(d$PerCod[asociados], rotulo[asociados], sep = " · ")
      opciones <- stats::setNames(d[[llave]], rotulo)
      racafeForms::racafeInputSelect("registro", "Registro", opciones, selected = isolate(input$registro),
                                     empty_label = "Seleccione…", uppercase = FALSE, ns = session$ns)
    })
    output$estado <- renderUI({
      if (inherits(publicaciones()$crm, "error")) return(.nota("No se pudo leer la gestión comercial.", "error"))
      if (id == "seguimiento") return(.nota("Muestras aprobadas sin pedido vinculado."))
      if (!nrow(datos())) return(.nota("Sin registros para los filtros activos.", "empty"))
      NULL
    })
    .tabla_server("tabla", reactive({
      d <- .etiquetar_clientes(datos(), operativo()$clientes)
      if ("responsable" %in% names(d)) {
        d$responsable <- .asesor_nombre(d$responsable, .asesores_catalogo(publicaciones()$crm$tablas))
      }
      d
    }), output)
    observeEvent(input$nuevo, abrir(tipo, cliente = input$cliente, vista = id))
    observeEvent(input$proxima, {
      d <- datos()
      fila <- d[which(d[[llave]] == input$registro), , drop = FALSE]
      if (nrow(fila) != 1L) return(racafeForms::racafeNotify(session, "Seleccione un registro", type = "warning"))
      abrir("tarea", cliente = fila$PerCod, vinculos = list(muestra_id = input$registro))
    })
    observeEvent(input$editar, {
      if (!nzchar(input$registro %||% "")) {
        return(racafeForms::racafeNotify(session, "Seleccione un registro para actualizar", type = "warning"))
      }
      req(input$registro %in% datos()[[llave]])
      abrir(tipo, origen = input$registro, vista = id)
    })
  })
}

# Formulario compartido por los accesos de gestión ----

.GestionCapturaServer <- function(publicaciones, raiz, al_guardar) {
  session <- shiny::getDefaultReactiveDomain()
  input <- session$input
  contexto <- shiny::reactiveVal(NULL)
  cliente_elegido <- function() input$gestion_cliente %||% ""
  opciones <- function(tabla, clave, etiqueta, cliente) {
    tabla <- tabla[which(tabla$PerCod == cliente), , drop = FALSE]
    stats::setNames(tabla[[clave]], paste(tabla[[clave]], tabla[[etiqueta]], sep = " · "))
  }
  # Se invoca también desde onFlushed, que no tiene contexto reactivo.
  actualizar_vinculos <- function(cliente, valores = list()) {
    t <- isolate(publicaciones())$crm$tablas
    pedidos <- isolate(publicaciones())$operacional$tablas$pedidos
    cargar <- function(id, choices, seleccionado) {
      updateSelectizeInput(session, id, choices = c("Sin vínculo" = "", choices),
                           selected = if (is.na(seleccionado %||% NA_character_)) "" else seleccionado, server = TRUE)
    }
    cargar("gestion_oportunidad_id", opciones(.gestion_oportunidades(t), "oportunidad_id", "asunto", cliente),
           valores$oportunidad_id)
    cargar("gestion_muestra_id", opciones(.gestion_filas(t, "muestras"), "muestra_id", "producto", cliente),
           valores$muestra_id)
    if (!is.null(pedidos)) {
      cargar("gestion_pedido_id", opciones(pedidos, "pedido_id", "PdcCod", cliente), valores$pedido_id)
    }
  }
  observeEvent(input$gestion_cliente, {
    ctx <- contexto()
    if (!is.null(ctx)) {
      valores <- if (identical(cliente_elegido(), ctx$cliente)) ctx$valores else list()
      actualizar_vinculos(cliente_elegido(), valores)
    }
  })
  observeEvent(input$gestion_guardar, {
    ctx <- contexto()
    req(!is.null(ctx))
    campos <- c("estado", "pedido_id", "motivo", "oportunidad_id", "muestra_id", "tipo", "asunto", "producto",
                "sacos", "embarque", "valor", "unidad", "condiciones", "fecha", "calidad", "resultado",
                "seguimiento", "correo", "telefono", "prioridad", "margen_usc_lb", "frecuencia_dias", "cantidad",
                "dimension", "marca", "nombre")
    valores <- stats::setNames(lapply(campos, function(x) input[[paste0("gestion_", x)]]), campos)
    # Shiny conserva los campos de un formulario ya cerrado: solo cuentan los vínculos de este tipo de registro.
    propios <- switch(ctx$tipo, muestra = "pedido_id", oferta = "oportunidad_id",
                      tarea = c("oportunidad_id", "muestra_id"))
    valores[setdiff(c("pedido_id", "oportunidad_id", "muestra_id"), propios)] <- NULL
    if (ctx$tipo == "oportunidad") {
      valores$estado <- if (ctx$descarte) "NO_PROSPERO" else "ABIERTA"
      valores$producto <- valores[[valores$dimension %||% "nombre"]]
    }
    if (ctx$descarte && !is.na(.gestion_texto(valores$motivo)) && !is.na(.gestion_texto(input$gestion_comentario))) {
      valores$motivo <- paste(valores$motivo, trimws(input$gestion_comentario), sep = " | ")
    }
    valores$PerCod <- if (ctx$nota) ctx$cliente else .gestion_texto(cliente_elegido())
    if (!is.null(ctx$origen) && !identical(valores$PerCod, ctx$cliente)) {
      return(racafeForms::racafeNotify(session, "El código de cliente no puede cambiar", type = "error"))
    }
    tryCatch({
      t <- publicaciones()$operacional$tablas
      identidad <- .crm_identidad_notas(session)
      .gestion_guardar(raiz, ctx$tipo, valores, ctx$origen, identidad$usuario, t$clientes, t$pedidos, ctx$esperado,
                       grupos = identidad$grupos, sesion_local = identidad$local)
      contexto(NULL)
      removeModal()
      al_guardar()
      racafeForms::racafeNotify(session, "Gestión guardada", type = "success")
    }, error = function(e) {
      racafeForms::racafeNotify(session, "No se pudo guardar el registro", conditionMessage(e), type = "error")
    })
  })

  function(tipo, origen = NULL, cliente = NULL, vista = NULL, vinculos = list()) {
    clientes <- .tabla_fuente(publicaciones(), "clientes")
    valores <- vinculos
    esperado <- NULL
    if (!is.null(origen)) {
      t <- publicaciones()$crm$tablas
      nombre <- unname(.gestion_tablas[tipo])
      tabla <- .gestion_filas(t, nombre)
      llave <- .gestion_contratos()[[nombre]]$clave
      fila <- tabla[which(tabla[[llave]] == origen), , drop = FALSE]
      req(nrow(fila) == 1L)
      cliente <- fila$PerCod
      valores <- as.list(fila)
      if (tipo == "tarea") {
        prioridad <- t$tarea_prioridad
        valores$prioridad <- prioridad$prioridad[match(origen, prioridad$tarea_id)]
        if (identical(valores$prioridad, "ALTA")) valores$prioridad <- "IMPORTANTE"
      }
      if (tipo == "contacto") {
        valores$asunto <- fila$nombre
        valores$calidad <- fila$preferencia_calidad
      }
      detalle <- .gestion_filas(t, "oportunidad_detalle")
      detalle <- detalle[detalle$oportunidad_id == origen, , drop = FALSE]
      if (tipo == "oportunidad") {
        datos <- .gestion_oportunidades(t)
        valores <- as.list(datos[datos$oportunidad_id == origen, , drop = FALSE])
        valores$producto <- .oportunidad_elemento(valores, publicaciones()$operacional$tablas)
        # Un registro antiguo por código de producto debe elegir marca o nombre comercial.
        if (!valores$dimension %in% .oportunidad_elementos) valores$dimension <- NA else
          valores[[valores$dimension]] <- valores$producto
      }
      objetivo <- .gestion_filas(t, "oportunidad_objetivo")
      objetivo <- objetivo[objetivo$oportunidad_id == origen, , drop = FALSE]
      meta <- .gestion_filas(t, "oportunidad_meta")
      meta <- meta[meta$oportunidad_id == origen, , drop = FALSE]
      esperado <- list(fila = fila, detalle = detalle, objetivo = objetivo, meta = meta)
    }
    descarte <- identical(vista, "descarte")
    nota <- tipo == "tarea" && (identical(vista, "notas") || identical(valores$tipo, "NOTA"))
    personal <- nota || (tipo == "tarea" && identical(valores$tipo, "SEGUIMIENTO") && is.na(.gestion_texto(cliente)))
    identidad <- .crm_identidad_notas(session)
    cuenta <- identidad$usuario
    propia <- personal && .crm_usuario_autenticado(cuenta) &&
      (is.null(origen) || (is.na(.gestion_texto(cliente)) && toupper(valores$responsable) %in% toupper(cuenta)))
    if (!propia && (identidad$local || !.gestion_autorizada(cuenta, identidad$grupos))) {
      detalle <- if (identidad$local) {
        paste0("La cuenta de RStudio «", Sys.info()[["effective_user"]], "» no es administradora del CRM.")
      }
      return(racafeForms::racafeNotify(session, "La captura requiere una cuenta autorizada", detalle, type = "warning"))
    }
    if (!personal && (is.null(clientes) || !nrow(clientes))) {
      racafeForms::racafeNotify(session, "Publique un corte con clientes para registrar gestión", type = "warning")
      return(invisible(NULL))
    }
    campo <- function(nombre) {
      valor <- valores[[nombre]]
      if (is.null(valor) || is.na(valor)) "" else valor
    }
    texto <- function(id, label) racafeForms::racafeInputText(paste0("gestion_", id), label, value = campo(id))
    numero <- function(id, label) {
      valor <- campo(id)
      numericInput(paste0("gestion_", id), label, value = if (identical(valor, "")) NA_real_ else valor)
    }
    fecha <- function(id, label, inicial = NULL, origen = id) {
      id <- paste0("gestion_", id)
      valor <- campo(origen)
      if (identical(valor, "")) valor <- inicial
      racafeForms::racafeInputText(id, label, value = as.character(valor %||% ""), placeholder = "AAAA-MM-DD")
    }
    elegir <- function(id, label, choices, inicial = choices[[1L]]) {
      valor <- campo(id)
      racafeForms::racafeInputSelect(paste0("gestion_", id), label, choices,
                                     selected = if (identical(valor, "")) inicial else valor,
                                     empty = FALSE, search = FALSE, uppercase = FALSE)
    }
    vinculo <- function(id, label) {
      tagAppendAttributes(selectizeInput(paste0("gestion_", id), label, choices = NULL), class = "crm-pedido-selector")
    }
    # Sugiere las marcas y nombres comerciales ya vendidos y admite uno nuevo.
    vendidos <- function(columna) {
      lineas <- .tabla_fuente(publicaciones(), "lineas_pedido")
      if (!is.null(lineas)) sort(unique(stats::na.omit(.prod_texto(lineas, columna))))
    }
    # Una opción repetida deja el selector vacío: el valor guardado solo se agrega si falta.
    elemento <- function(id, label, opciones) {
      opciones <- c(as.list(unique(c("", setdiff(campo(id), unlist(opciones))))), opciones)
      lista <- selectizeInput(paste0("gestion_", id), label, opciones, selected = campo(id),
                              options = list(create = TRUE, placeholder = "Elija o escriba"))
      tagAppendAttributes(lista, class = "crm-pedido-selector")
    }
    comercial <- function() {
      nombres <- vendidos("MCNom")
      elemento("producto", "Marca o nombre comercial",
               list(`Nombre comercial` = as.list(nombres), Marca = as.list(setdiff(vendidos("MrcNom"), nombres))))
    }
    hoy <- .HoyProductos()
    controles <- switch(tipo,
      contacto = tagList(texto("asunto", "Nombre del contacto"), texto("correo", "Correo"),
                         texto("telefono", "Teléfono"), texto("calidad", "Preferencia de calidad")),
      oportunidad = tagList(texto("asunto", "Asunto"),
        elegir("dimension", "Medir por", .oportunidad_elementos),
        conditionalPanel("input.gestion_dimension == 'nombre'",
                         elemento("nombre", "Nombre comercial", as.list(vendidos("MCNom")))),
        conditionalPanel("input.gestion_dimension == 'marca'",
                         elemento("marca", "Marca", as.list(vendidos("MrcNom")))),
        elegir("unidad", "Unidad de medida", .oportunidad_unidad_opciones), numero("cantidad", "Volumen esperado"),
        numero("margen_usc_lb", "Margen esperado (US¢/lb)"), numero("frecuencia_dias", "Frecuencia (días)"),
        fecha("embarque", "Fecha límite para cumplir", origen = "embarque_estimado")),
      oferta = tagList(vinculo("oportunidad_id", "Oportunidad"), comercial(),
        numero("sacos", "Sacos ofrecidos"), numero("valor", "Precio o diferencial"), texto("unidad", "Moneda y unidad"),
        texto("condiciones", "Condiciones comerciales"), fecha("fecha", "Fecha de oferta", hoy),
        fecha("embarque", "Embarque estimado", origen = "embarque_estimado")),
      muestra = tagList(comercial(), texto("calidad", "Calidad"),
                        fecha("fecha", "Fecha de solicitud", hoy), texto("resultado", "Respuesta o resultado"),
                        vinculo("pedido_id", "Pedido vinculado")),
      tarea = tagList(texto("asunto", "Asunto"),
        if (personal) elegir("tipo", "Tipo", if (nota) "NOTA" else "SEGUIMIENTO") else
          elegir("tipo", "Tipo", c("LLAMADA", "REUNION", "COMPROMISO", "SEGUIMIENTO", "NOTA")),
        elegir("prioridad", "Prioridad", names(.colores_prioridad_crm), "MEDIA"),
        fecha("fecha", "Fecha de actividad", hoy), fecha("seguimiento", "Próximo seguimiento"),
        texto("resultado", "Resultado"), vinculo("oportunidad_id", "Oportunidad"), vinculo("muestra_id", "Muestra")))
    estado <- if (tipo != "oportunidad") .gestion_estados[[tipo]]
    cliente <- if (nota && is.null(origen)) NA_character_ else .gestion_texto(cliente)
    contexto(list(tipo = tipo, origen = origen, cliente = cliente, nota = personal, valores = valores,
                  esperado = esperado, descarte = descarte))
    campos <- tagList(if (!personal) .selector_clientes("gestion_cliente", "Cliente"), controles,
                      if (length(estado)) elegir("estado", "Estado", estado,
                                                 if (isTRUE(vista %in% c("actividades", "notas"))) "REALIZADA" else
                                                   estado[[1L]]))
    # El descarte solo pide la razón; los demás campos van ocultos para conservar su valor al guardar.
    cuerpo <- if (descarte) {
      tagList(tags$strong(campo("asunto")), div(hidden = NA, campos), div(class = "crm-form-grid mt-2",
        racafeForms::racafeInputSelect("gestion_motivo", "Razón del descarte", .gestion_razones_descarte,
                                       empty_label = "Seleccione…", uppercase = FALSE),
        racafeForms::racafeInputText("gestion_comentario", "Comentario adicional")))
    } else div(class = "crm-form-grid", campos,
               if (tipo != "oportunidad") racafeForms::racafeInputText("gestion_motivo", "Motivo del registro"))
    showModal(racafeForms::racafeModalDetail(
      title = if (descarte) "Descartar oportunidad" else if (is.null(origen)) "Registrar gestión" else
        "Actualizar gestión", size = "subventana3",
      racafeForms::racafeForm(cuerpo, variant = "plain"),
      footer = racafeForms::racafeModalFooter(
        modalButton("Cancelar"),
        racafeForms::racafeButton("gestion_guardar", "Confirmar registro", icon = "check")
      )
    ))
    session$onFlushed(function() {
      if (!personal) {
        .actualizar_selector_clientes(session, "gestion_cliente", clientes, cliente)
        actualizar_vinculos(cliente, valores)
      }
    }, once = TRUE)
  }
}
