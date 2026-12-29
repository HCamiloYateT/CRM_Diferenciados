# Prospección: captura y acciones sobre los registros ----

.prosp_acciones <- list(
  ver = list(titulo = "Ver detalle", icono = "eye"), editar = list(titulo = "Editar", icono = "pen"),
  gestion = list(titulo = "Relacionamiento", icono = "comments"),
  promover = list(titulo = "Promover", icono = "arrow-up"), descartar = list(titulo = "Descartar", icono = "ban"),
  reactivar = list(titulo = "Reactivar", icono = "rotate-left"),
  oportunidad = list(titulo = "Nueva oportunidad", icono = "bullseye"),
  consultar = list(titulo = "Consulta por cliente", icono = "address-card"))

# Acciones disponibles según la etapa; las que usan otras vistas requieren un cliente real.
.prosp_disponibles <- function(fila, simulado) {
  acciones <- switch(fila$etapa, CONTACTO = , PROSPECTO = c("gestion", "promover", "descartar"),
                     LEAD = , A_RECUPERAR = c("gestion", "descartar"), DESCARTADO = "reactivar", "gestion")
  c("ver", "editar", acciones, if (!simulado && !is.na(fila$PerCod)) c("oportunidad", "consultar"))
}

# Menú de acciones de una tarjeta o de una fila.
.prosp_menu <- function(id, acciones, ns) {
  racafeModulos::MenuAccionesUI(id, stats::setNames(vapply(.prosp_acciones[acciones], `[[`, character(1), "titulo"),
                                                    acciones), ns = ns,
    config = lapply(.prosp_acciones, function(x) list(icono = x$icono, color = "#495057")))
}

# Menú de cada fila. Construirlo es lento: se arma uno por conjunto de acciones y se cambia el código.
.prosp_menus <- function(d, simulado, ns) {
  disponibles <- lapply(seq_len(nrow(d)), function(i) .prosp_disponibles(as.list(d[i, , drop = FALSE]), simulado))
  clave <- vapply(disponibles, paste, character(1), collapse = "|")
  modelos <- lapply(disponibles[!duplicated(clave)], function(x) {
    menu <- .prosp_menu("CODIGOFILA", x, ns)
    menu$children[[1L]] <- tagAppendAttributes(menu$children[[1L]], class = "pr-action-trigger")
    menu$children[[2L]] <- tagAppendAttributes(menu$children[[2L]], class = "pr-action-panel")
    as.character(menu)
  })
  names(modelos) <- unique(clave)
  codigos <- htmltools::htmlEscape(d$empresa_id, attribute = TRUE)
  mapply(function(modelo, codigo) gsub("CODIGOFILA", codigo, modelo, fixed = TRUE), modelos[clave], codigos,
         USE.NAMES = FALSE)
}

# Datos compartidos por las vistas: reales o simulados, con una sola función para escribir en cualquiera de los dos.
.ProspeccionDatos <- function(publicaciones, operativo, filtros, raiz, refrescar) {
  session <- shiny::getDefaultReactiveDomain()
  identidad <- .crm_identidad_notas(session)
  eleccion <- reactiveVal(NULL)
  simulacion <- reactiveVal(NULL)
  # Es la misma durante el día y toma varios segundos: se calcula una vez para todas las sesiones.
  inicial <- bindCache(reactive(.prosp_simular()), .HoyProductos())
  reales <- reactive({
    pub <- publicaciones()
    list(tablas = pub$crm$tablas, operacional = pub$operacional$tablas[c("clientes", "pedidos", "paises_syscafe")],
         corte = .presupuesto_corte(pub))
  })
  # Mientras no haya registros se abre con la simulación, para que las vistas no salgan vacías.
  simulado <- reactive(eleccion() %||% !nrow(.gestion_filas(publicaciones()$crm$tablas, "empresas")))
  fuente <- reactive({
    if (!simulado()) return(reales())
    c(simulacion() %||% inicial(), list(corte = .HoyProductos()))
  })
  # Todos los clientes y registros reales, sin filtros: los filtros globales salen de aquí.
  perfiles <- reactive(.prosp_base(reales()$tablas, reales()$operacional, reales()$corte))
  preparar <- function(base, clientes = NULL) {
    if (!is.null(clientes)) base <- base[is.na(base$PerCod) | base$PerCod %in% clientes$PerCod, , drop = FALSE]
    base <- .prosp_filtrar(base, filtros())
    base$Responsable <- .asesor_nombre(base$responsable, .asesores_catalogo(publicaciones()$crm$tablas))
    base
  }
  base_real <- reactive(preparar(perfiles(), operativo()$clientes))
  list(
    simulado = simulado, fuente = fuente, identidad = identidad, base_real = base_real,
    perfiles = perfiles,
    alternar = function() eleccion(!simulado()),
    base = reactive({
      if (!simulado()) return(base_real())
      preparar(.prosp_base(fuente()$tablas, fuente()$operacional, fuente()$corte))
    }),
    lineas = reactive(publicaciones()$operacional$tablas$lineas_pedido),
    eventos = reactive(.gestion_filas(fuente()$tablas, "empresa_eventos")),
    sin_permiso = function() !simulado() && .gestion_sin_permiso(session, identidad),
    # La función recibe las tablas, los datos operacionales, el corte y el usuario.
    escribir = function(funcion, motivo, referencia) {
      d <- fuente()
      if (simulado()) {
        .preloader(session, "guardar")
        simulacion(list(tablas = funcion(d$tablas, d$operacional, d$corte, identidad$usuario %||% "SIMULACIÓN"),
                        operacional = d$operacional))
        return(invisible(NULL))
      }
      if (identidad$local || !.gestion_autorizada(identidad$usuario, identidad$grupos)) {
        stop("La cuenta no tiene permiso para registrar gestión.", call. = FALSE)
      }
      .gestion_actualizar(raiz, function(t) funcion(t, d$operacional, d$corte, identidad$usuario),
                          identidad$usuario, motivo, referencia)
      refrescar()
    })
}

# Aviso y botón para cambiar entre datos simulados y reales; los comparten todas las vistas.
.prosp_fuente_ui <- function(ns) uiOutput(ns("aviso_simulacion"))
.prosp_fuente_server <- function(input, output, session, prosp) {
  output$aviso_simulacion <- renderUI({
    simulado <- prosp$simulado()
    div(class = "d-flex flex-wrap align-items-center justify-content-between mb-2",
        if (simulado) {
          tags$small(class = "text-danger font-weight-bold", icon("flask"),
                     " Datos simulados: los cambios solo duran esta sesión y no se guardan.")
        } else tags$small(class = "text-muted", "Pedidos hasta el corte del ",
                          .formato_fecha_crm(prosp$fuente()$corte)),
        .boton(session$ns("alternar"), if (simulado) "Ver datos reales" else "Ver datos simulados",
               if (simulado) "database" else "flask"))
  })
  observeEvent(input$alternar, prosp$alternar())
}

# Captura de contactos ----

.contacto_botones <- function(ns) {
  tagList(racafeForms::racafeButtonCancel("cancelar", "Cancelar", size = "xs", ns = ns),
          racafeForms::racafeButton("guardar", "Guardar contacto", icon = "check", size = "xs", ns = ns))
}

.contacto_criterios <- function(ns, requerido = identity, valores = list()) {
  numero <- function(id, etiqueta, formato) {
    racafeForms::racafeInputNumeric(id, requerido(etiqueta), value = valores[[id]] %||% NA, format = formato, ns = ns)
  }
  racafeForms::racafeFormRow(numero("sacos", "Volumen potencial (sacos al año)", "integer"),
                             numero("margen", "Margen esperado (US¢/lb)", "currency"), responsive = "fixed")
}

.contacto_comprador <- function(ns, etiqueta = "Tipo de comprador", valor = NULL) {
  racafeForms::racafeInputSelect("comprador", etiqueta, .prosp_compradores, selected = valor, search = FALSE,
                                 empty_label = "Sin definir", uppercase = FALSE, ns = ns)
}

# Formulario de un contacto: fijo en la barra lateral o dentro de un modal.
CapturaContactoUI <- function(id, en_modal = FALSE) {
  ns <- NS(id)
  requerido <- racafeCore::Obligatorio
  texto <- function(...) racafeForms::racafeInputText(..., ns = ns)
  fila <- function(...) racafeForms::racafeFormRow(..., responsive = "fixed")
  # Al editar, estos datos están en las pestañas Directorio, Segmentación y Potencial.
  captura <- tagList(
    fila(.selector_comercial(ns("pais"), requerido("País"), crear = FALSE), .contacto_comprador(ns)),
    texto("contacto", requerido("Persona de contacto")),
    fila(texto("correo", "Correo", type = "email"), texto("telefono", "Teléfono", type = "tel")),
    .contacto_criterios(ns))
  formulario <- racafeForms::racafeForm(size = "compact", variant = "plain",
    if (!en_modal) .subtitulo("Nuevo contacto"), uiOutput(ns("aviso")),
    texto("empresa", requerido("Empresa")),
    # Envuelto como el responsable, que llega del servidor: así los dos campos conservan el mismo margen y se alinean.
    fila(div(racafeForms::racafeInputSelect("origen", requerido("Origen"), .prosp_origenes, search = FALSE,
                                            empty_label = "Seleccione…", uppercase = FALSE, ns = ns)),
         uiOutput(ns("asignacion"))),
    if (en_modal) conditionalPanel("!output.editando", ns = ns, captura) else captura,
    .selector_clientes(ns("referido"), "Cliente de referencia"),
    # Solo al editar: el código de cliente existe cuando el sistema central ya creó la cuenta.
    if (en_modal) conditionalPanel("output.editando", ns = ns,
      .selector_clientes(ns("PerCod"), "Cliente en el sistema central"),
      tags$small(class = "text-muted", "Al vincularlo, su primer pedido vigente lo convierte en cliente."),
      racafeForms::racafeFormFooter(racafeForms::racafeButton("actualizar", "Guardar identificación", icon = "check",
                                                              size = "xs", ns = ns), align = "right")),
    if (!en_modal) racafeForms::racafeFormFooter(.contacto_botones(ns), align = "right"))
  if (en_modal) return(formulario)
  racafeForms::racafePanel(title = NULL, formulario, padding = "compact", bordered = FALSE)
}

# Servidor de captura. En modal devuelve las funciones que abren un contacto nuevo y cargan un registro.
CapturaContacto <- function(id, prosp, publicaciones, en_modal = FALSE) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    edicion <- reactiveVal(NULL)
    output$editando <- reactive(!is.null(edicion()))
    outputOptions(output, "editando", suspendWhenHidden = FALSE)
    output$aviso <- renderUI(if (prosp$simulado()) .nota("Se guarda solo en la simulación.", "warning"))
    output$asignacion <- renderUI({
      catalogo <- .asesores_catalogo(publicaciones()$crm$tablas, solo_activos = TRUE)
      # En el formulario fijo, un cambio de datos no debe borrar el responsable ya elegido.
      actual <- edicion()$responsable %||% (if (!en_modal) isolate(input$responsable)) %||%
        .asesor_usuario(prosp$identidad$usuario %||% "")
      racafeForms::racafeInputSelect("responsable", racafeCore::Obligatorio("Responsable"),
                                     stats::setNames(catalogo$usuario, catalogo$nombre),
                                     selected = intersect(actual, catalogo$usuario), empty_label = "Seleccione…",
                                     uppercase = FALSE, ns = ns)
    })
    # Las listas solo cambian con la fuente: guardar gestión no debe reiniciarlas.
    listas <- reactiveVal(NULL)
    observe(listas(prosp$fuente()$operacional[c("clientes", "paises_syscafe")]))
    cargar_listas <- function(valores) {
      .actualizar_selector_comercial(session, "pais", sort(names(.prosp_paises(listas()$paises_syscafe))), valores$pais)
      .actualizar_selector_clientes(session, "referido", listas()$clientes, valores$referido)
      if (en_modal) .actualizar_selector_clientes(session, "PerCod", listas()$clientes, valores$PerCod)
    }
    observeEvent(listas(), cargar_listas(list(pais = input$pais, referido = input$referido, PerCod = input$PerCod)))
    cargar <- function(valores = list()) {
      valor <- function(campo, vacio = "") {
        x <- valores[[campo]]
        if (is.null(x) || is.na(x)) vacio else x
      }
      for (campo in c("empresa", "contacto", "correo", "telefono")) {
        updateTextInput(session, campo, value = valor(campo))
      }
      for (campo in c("origen", "comprador")) racafeForms::racafeUpdateSelect(session, campo, selected = valor(campo))
      for (campo in c("sacos", "margen")) racafeForms::racafeUpdateNumeric(session, campo, value = NA)
      cargar_listas(valores)
    }
    observeEvent(input$cancelar, if (en_modal) removeModal() else cargar())
    leer <- function(id) {
      d <- .gestion_filas(prosp$fuente()$tablas, "empresas")
      registro <- as.list(d[which(d$empresa_id == id), , drop = FALSE])
      req(length(registro$empresa_id) == 1L)
      registro
    }
    guardar <- function() {
      if (prosp$sin_permiso()) return(invisible(NULL))
      campos <- c("empresa", "pais", "origen", "contacto", "comprador", "correo", "telefono", "sacos", "margen",
                  "responsable", "referido", "PerCod")
      valores <- stats::setNames(lapply(campos, function(x) input[[x]]), campos)
      registro <- edicion()
      tryCatch({
        prosp$escribir(function(t, operacional, corte, usuario) {
          .prosp_guardar(t, operacional, valores, registro$empresa_id, registro$actualizada, usuario)
        }, if (is.null(registro)) "Registro del contacto" else "Edición del registro",
        registro$empresa_id %||% trimws(valores$empresa))
        # La edición sigue abierta: toma la versión guardada para poder corregirla de nuevo.
        if (!is.null(registro)) edicion(leer(registro$empresa_id)) else if (en_modal) removeModal() else cargar()
        racafeForms::racafeNotify(session, if (is.null(registro)) "Contacto guardado" else "Registro actualizado",
                                  type = "success")
      }, error = function(e) {
        racafeForms::racafeNotify(session, "No se pudo guardar", conditionMessage(e), type = "error")
      })
    }
    observeEvent(input$guardar, guardar())
    observeEvent(input$actualizar, guardar())
    # Los campos se cargan cuando el modal ya está en la página.
    preparar <- function(registro) {
      edicion(registro)
      session$onFlushed(function() isolate(cargar(as.list(registro))), once = TRUE)
      CapturaContactoUI(ns(NULL), en_modal = TRUE)
    }
    list(editar = function(id) preparar(leer(id)), nuevo = function() {
      if (prosp$sin_permiso()) return(invisible(NULL))
      showModal(racafeForms::racafeModalDetail(title = "Nuevo contacto", size = "subventana3", preparar(NULL),
                                               footer = racafeForms::racafeModalFooter(.contacto_botones(ns))))
    })
  })
}

# Acciones ----

# Datos del registro que se muestran en su detalle.
.prosp_ficha <- function(fila, clientes) {
  numero <- function(campo, tipo = "entero") .presupuesto_formato(fila[[campo]], tipo)
  cliente <- fila$etapa %in% .prosp_clientes
  referido <- if (!is.na(fila$referido)) {
    .cliente_etiqueta(fila$referido, clientes$PerRazSoc[match(fila$referido, clientes$PerCod)])
  }
  c(Etapa = .etapas_crm[[fila$etapa]], `En la etapa desde` = .formato_fecha_crm(fila$ingreso),
    `Código de cliente` = fila$PerCod,
    País = paste0(if (is.na(fila$pais)) "Sin registrar" else fila$pais, " (",
                  if (is.na(fila$iso2)) "falta el código ISO" else fila$iso2, ")"),
    Región = fila$region, `Tipo de comprador` = fila$comprador, Foco = fila$foco, Origen = fila$origen,
    `Etapas anteriores` = if (fila$origen %in% .prosp_carga$origen) "Sin información",
    `Persona de contacto` = fila$contacto, Correo = fila$correo, Teléfono = fila$telefono,
    `Volumen potencial (sacos al año)` = numero("sacos"), `Margen esperado (US¢/lb)` = numero("margen", "unit"),
    `Cliente de referencia` = referido, Responsable = fila$Responsable,
    if (fila$etapa == "DESCARTADO") c(`Etapa previa` = .etapas_crm[fila$previa][[1L]],
                                      `Motivo del descarte` = fila$motivo, Detalle = fila$detalle),
    if (cliente) c(`Primer pedido` = .formato_fecha_crm(fila$primer), `Último pedido` = .formato_fecha_crm(fila$ultimo),
                   Pedidos = numero("pedidos"), `Sacos, 12 meses` = numero("sacos_anio"),
                   `Ciclo de compra (días)` = numero("ciclo"), `Ventana de actividad (días)` = numero("ventana")))
}

# Ficha de la entidad: identidad arriba y sus datos en columnas. Los cambia el botón Editar.
.prosp_ficha_ui <- function(fila, ficha) {
  ficha <- ficha[!names(ficha) %in% c("Etapa", "Foco", "País", "Región", "Persona de contacto", "Correo", "Teléfono")]
  tagList(
    .prosp_cabecera(fila$empresa, paste(stats::na.omit(c(fila$pais, fila$region)), collapse = " · "),
                    racafeForms::racafeStatusBadge(.etapas_crm[[fila$etapa]]),
                    if (!is.na(fila$foco)) racafeForms::racafeStatusBadge(fila$foco, "info"),
                    if (is.na(fila$iso2)) racafeForms::racafeStatusBadge("Falta el código ISO del país", "warning")),
    do.call(racafeForms::racafeInfoGrid, c(unname(Map(racafeForms::racafeInfoItem, names(ficha), ficha)),
                                           list(columns = 3L))))
}

# Historial del registro, del evento más reciente al más antiguo.
.prosp_historia <- function(eventos, id, catalogo) {
  d <- eventos[eventos$empresa_id == id, , drop = FALSE]
  d <- d[order(d$fecha, decreasing = TRUE), , drop = FALSE]
  cambio <- d$tipo == "ETAPA"
  evento <- ifelse(d$tipo == "REGISTRO", "Registro", ifelse(cambio, paste("Pasó a", .etapas_crm[d$hacia]), "Gestión"))
  detalle <- mapply(function(...) paste(stats::na.omit(c(...)), collapse = " · "), d$motivo, d$detalle)
  data.frame(Fecha = .formato_fecha_crm(d$fecha), Evento = evento, Detalle = as.character(unname(detalle)),
             Usuario = .asesor_nombre(d$usuario, catalogo))
}

.prosp_etapa_vigente <- function(fila) {
  tags$p(class = "text-muted mb-2", "Etapa vigente: ",
         racafeForms::racafeStatusBadge(.etapas_crm[[fila$etapa]], size = "xs"))
}

# Abre el detalle y las acciones de un registro desde el tablero o desde la vista de su etapa.
ProspeccionAcciones <- function(id, prosp, publicaciones, oportunidad, consultar) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    contexto <- reactiveVal(NULL)
    capturar <- CapturaContacto("captura", prosp, publicaciones, en_modal = TRUE)
    directorio <- .Directorio("directorio", prosp, publicaciones, function(fila, persona) {
      removeModal()
      relacionar(fila, persona)
    })
    segmentacion <- .EdicionEntidad("segmentacion", prosp, "Segmentación", .SegmentacionUI, .prosp_segmento,
                                    .prosp_segmentar)
    potencial <- .EdicionEntidad("potencial", prosp, "Potencial", .PotencialUI, .prosp_potencial,
                                 .prosp_potencial_guardar)
    relacionar <- .Relacionamiento("relacionamiento", prosp, publicaciones)
    tomar <- function(id) {
      d <- prosp$base()
      fila <- as.list(d[which(d$empresa_id == id), , drop = FALSE])
      req(length(fila$empresa_id) == 1L)
      fila
    }
    boton <- function(id, etiqueta, icono, ...) racafeForms::racafeButton(ns(id), etiqueta, icon = icono, ...)
    area <- function(id, etiqueta, ayuda = NULL) {
      racafeForms::racafeInputTextArea(id, etiqueta, rows = 3, placeholder = ayuda, ns = ns)
    }
    requerido <- racafeCore::Obligatorio
    elegir <- function(id, etiqueta, opciones, ...) {
      racafeForms::racafeInputSelect(id, requerido(etiqueta), opciones, search = FALSE, uppercase = FALSE, ns = ns, ...)
    }

    ver <- function(fila) {
      contexto(fila)
      ficha <- .prosp_ficha(fila, prosp$fuente()$operacional$clientes)
      ficha <- ficha[!is.na(ficha) & ficha != "—"]
      historia <- .prosp_historia(prosp$eventos(), fila$empresa_id, .asesores_catalogo(publicaciones()$crm$tablas))
      acciones <- setdiff(.prosp_disponibles(fila, prosp$simulado()), "ver")
      # La tarjeta de una persona reemplaza a la ficha de la entidad.
      en_lista <- function(...) conditionalPanel("output.vista === 'lista'", ns = NS(ns("directorio")), ...)
      showModal(racafeForms::racafeModalDetail(title = "Detalle de la entidad", size = "subventana1", easy_close = TRUE,
        en_lista(.prosp_ficha_ui(fila, ficha)), directorio(fila), en_lista(.titulo_seccion("Historial"),
          if (nrow(historia)) .traza_vancouver_completa(historia) else
            .nota("Cliente con pedidos, sin historia de prospección registrada.", "muted")),
        footer = racafeForms::racafeModalFooter(
          en_lista(div(class = "d-flex flex-wrap", style = "gap:6px;", lapply(acciones, function(x) {
            boton(paste0("ir_", x), .prosp_acciones[[x]]$titulo, .prosp_acciones[[x]]$icono, variant = "ghost")
          }))), modalButton("Cerrar"))))
    }

    # Edición por pestañas. La identidad de un cliente viene del sistema central y la de un descartado no se corrige.
    editar <- function(fila) {
      if (prosp$sin_permiso()) return(invisible(NULL))
      identificable <- fila$etapa %in% .prosp_previas
      showModal(racafeForms::racafeModalDetail(title = paste("Editar ·", fila$empresa), size = "subventana1",
        .prosp_etapa_vigente(fila),
        racafeForms::racafeTabs(engine = "bs4dash",
          if (identificable) tabPanel("Identificación", capturar$editar(fila$empresa_id)),
          tabPanel("Directorio", directorio(fila)), tabPanel("Segmentación", segmentacion(fila)),
          tabPanel("Potencial", potencial(fila))),
        footer = racafeForms::racafeModalFooter(modalButton("Cerrar"))))
    }

    # Formulario de un cambio de etapa.
    formulario <- function(fila, accion, hacia = NULL) {
      if (prosp$sin_permiso()) return(invisible(NULL))
      contexto(c(fila, list(accion = accion)))
      destinos <- setdiff(.prosp_destinos(fila$etapa, fila$previa), "DESCARTADO")
      cuerpo <- switch(accion,
        descartar = tagList(elegir("motivo", "Motivo del descarte", .prosp_motivos, empty_label = "Seleccione…"),
                            area("detalle", "Detalle", "Obligatorio si el motivo es «Otro»")),
        reactivar = tagList(tags$p("Vuelve a la etapa: ", tags$strong(.etapas_crm[[destinos]])),
                            area("detalle", requerido("Razón de la reactivación"))),
        promover = tagList(
          elegir("hacia", "Nueva etapa", stats::setNames(destinos, .etapas_crm[destinos]),
                 selected = hacia %||% destinos[1L], empty = FALSE),
          conditionalPanel("input.hacia === 'PROSPECTO'", ns = ns,
                           .nota("Un prospecto cumple volumen y margen: los tres datos son obligatorios.")),
          .contacto_comprador(ns, valor = if (!is.na(fila$comprador)) fila$comprador),
          .contacto_criterios(ns, valores = fila),
          conditionalPanel("input.hacia === 'LEAD'", ns = ns,
                           area("detalle", requerido("Interés y plan comercial"),
                                "Qué acordaron las dos partes y qué sigue"))))
      showModal(racafeForms::racafeModalDetail(
        title = paste(.prosp_acciones[[accion]]$titulo, "·", fila$empresa), size = "subventana3",
        racafeForms::racafeForm(cuerpo, size = "compact", variant = "plain"),
        footer = racafeForms::racafeModalFooter(modalButton("Cancelar"), boton("confirmar", "Guardar", "check"))))
    }

    observeEvent(input$confirmar, {
      ctx <- contexto()
      req(ctx$accion)
      campos <- c("motivo", "detalle", "comprador", "sacos", "margen")
      campos <- stats::setNames(lapply(campos, function(x) input[[x]]), campos)
      hacia <- switch(ctx$accion, descartar = "DESCARTADO", promover = input$hacia,
                      reactivar = .prosp_destinos(ctx$etapa, ctx$previa))
      tryCatch({
        prosp$escribir(function(t, operacional, corte, usuario) {
          .prosp_mover(t, operacional, corte, ctx$empresa_id, ctx$etapa, hacia, campos, usuario)
        }, .prosp_acciones[[ctx$accion]]$titulo, ctx$empresa_id)
        contexto(NULL)
        removeModal()
        racafeForms::racafeNotify(session, paste(ctx$empresa, "pasó a", .etapas_crm[[hacia]]), type = "success")
      }, error = function(e) {
        racafeForms::racafeNotify(session, "No se pudo guardar", conditionMessage(e), type = "error")
      })
    })

    abrir <- function(accion, id, hacia = NULL) {
      fila <- tomar(id)
      if (!accion %in% .prosp_disponibles(fila, prosp$simulado())) {
        return(racafeForms::racafeNotify(session, "El registro cambió de etapa", type = "warning"))
      }
      switch(accion, ver = ver(fila), editar = editar(fila), gestion = relacionar(fila),
             oportunidad = oportunidad(cliente = fila$PerCod),
             consultar = consultar(fila$PerCod), formulario(fila, accion, hacia))
    }
    for (nombre in setdiff(names(.prosp_acciones), "ver")) local({
      accion <- nombre
      observeEvent(input[[paste0("ir_", accion)]], {
        id <- contexto()$empresa_id
        removeModal()
        abrir(accion, id)
      })
    })
    list(nuevo = capturar$nuevo, abrir = abrir)
  })
}
