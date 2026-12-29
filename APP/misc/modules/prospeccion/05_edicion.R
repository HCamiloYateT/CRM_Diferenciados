# Prospección: directorio, segmentación y potencial de una entidad ----

.prosp_directorio_etiquetas <- c(nombre = "Nombre", cargo = "Cargo", telefono = "Teléfono", correo = "Correo",
                                 red = "Redes sociales o enlaces")

.prosp_valor <- function(x) if (length(x) != 1L || is.na(x)) "" else x

# Tarjeta ----

# Encabezado de una entidad o de una persona: iniciales, nombre, línea de contexto e insignias.
.prosp_cabecera <- function(nombre, contexto, ...) {
  palabras <- strsplit(trimws(nombre), "\\s+")[[1L]]
  iniciales <- toupper(paste(substr(unique(c(palabras[1L], utils::tail(palabras, 1L))), 1L, 1L), collapse = ""))
  div(class = "d-flex align-items-center mb-3", style = "gap:14px;",
      div(class = "d-flex align-items-center justify-content-center rounded-circle", `aria-hidden` = "true",
          style = paste("flex:0 0 54px;height:54px;background:#48515A;color:#FFFFFF;font-size:1.15rem;",
                        "font-weight:600;"), iniciales),
      div(style = "min-width:0;",
          div(style = "font-size:1.2rem;font-weight:700;color:#212529;", role = "heading", `aria-level` = "2", nombre),
          if (nzchar(contexto)) div(class = "text-muted", contexto),
          div(class = "d-flex flex-wrap mt-1", style = "gap:6px;", ...)))
}

# Redes de una persona: enlace si es una dirección web; si no, el texto como se escribió.
.prosp_redes_ui <- function(redes) {
  redes <- .prosp_separar(redes)
  if (!length(redes)) return(NULL)
  tagList(lapply(redes, function(red) {
    web <- grepl("^(https?://)?([A-Za-z0-9-]+\\.)+[A-Za-z]{2,}(/\\S*)?$", red)
    if (!web) return(div(red))
    url <- if (grepl("^https?://", red)) red else paste0("https://", red)
    div(tags$a(href = url, target = "_blank", rel = "noopener noreferrer",
               if (grepl("linkedin.com", red, fixed = TRUE)) "Perfil de LinkedIn" else red))
  }))
}

.prosp_horario_ui <- function(horario) {
  if (is.na(horario)) return(NULL)
  racafeForms::racafeStatusBadge(if (horario) "En horario laboral" else "Fuera de horario laboral",
                                 if (horario) "success" else "neutral")
}

# Tarjeta de una persona: contacto, rol, últimas gestiones y próximo recordatorio.
.prosp_persona_ui <- function(p, fila, gestiones, proximo, catalogo) {
  dato <- racafeForms::racafeInfoItem
  enlace <- function(valor, esquema) if (!is.na(valor)) tags$a(href = paste0(esquema, valor), valor)
  grupo <- function(titulo, ...) tagList(.titulo_seccion(titulo), racafeForms::racafeInfoGrid(..., columns = 3L))
  zona <- if (!is.na(p$zona)) tagList(paste0(p$zona, " (", format(Sys.time(), "%H:%M", tz = p$zona), " ahora)"),
                                      if (p$zona_pais) tags$small(class = "text-muted", "según el país"))
  tagList(
    .prosp_cabecera(p$nombre, if (is.na(p$cargo)) "Cargo sin registrar" else p$cargo,
                    if (!is.na(p$nivel)) racafeForms::racafeStatusBadge(p$nivel, "info"), .prosp_horario_ui(p$horario)),
    grupo("Datos de contacto", dato("Correo", enlace(p$correo, "mailto:")),
          dato("Teléfono", enlace(p$telefono, "tel:")),
          dato("Zona horaria", zona, "Sin definir"), dato("Idioma", p$idioma),
          dato("Redes sociales o enlaces", .prosp_redes_ui(p$red))),
    grupo("Rol e influencia", dato("Nivel", p$nivel), dato("Cuenta", fila$empresa), dato("País", fila$pais),
          dato("Preferencias de contacto", if (!is.na(p$nota)) tags$em(p$nota)),
          if (!is.na(p$preferencia_calidad)) dato("Preferencia de calidad", p$preferencia_calidad)),
    .titulo_seccion("Últimas actividades"),
    if (nrow(gestiones)) tags$ul(class = "pl-3 mb-2", lapply(seq_len(nrow(gestiones)), function(i) {
      g <- as.list(gestiones[i, , drop = FALSE])
      tags$li(.formato_fecha_crm(.prosp_dia(g$fecha)), " — ", tags$strong(g$motivo), ": ", g$detalle,
              tags$small(class = "text-muted", paste(" ·", .asesor_nombre(g$usuario, catalogo))))
    })) else .nota("Sin actividades registradas con esta persona.", "muted"),
    tags$p(tags$strong("Próximo contacto: "), if (nrow(proximo)) {
      paste0(format(proximo$fecha, "%d/%m/%Y %H:%M", tz = "America/Bogota"), " · ", proximo$canal, ": ",
             proximo$resultado)
    } else "sin programar"))
}

# Directorio ----

# Muestra una sola cosa a la vez: la lista de personas, la tarjeta de una o su formulario.
.DirectorioUI <- function(id) {
  ns <- NS(id)
  texto <- function(...) racafeForms::racafeInputText(..., ns = ns)
  fila <- function(...) racafeForms::racafeFormRow(..., responsive = "fixed")
  panel <- function(vista, ...) conditionalPanel(sprintf("output.vista === '%s'", vista), ns = ns, ...)
  tagList(
    panel("lista",
      .titulo_seccion("Personas", control = .boton(ns("agregar"), "Añadir persona", "plus"),
                      descripcion = "Haga clic en una persona para ver su tarjeta y editarla.", glosario = list(
        .concepto("Decisor", "Aprueba la compra."), .concepto("Influenciador", "Opina y pesa en la decisión."),
        .concepto("Usuario", "Usa el café o hace el pedido, sin decidir la compra."),
        .concepto("Horario laboral", "Lunes a viernes de 8:00 a 17:00 en la hora local de la persona. No tiene en",
                  "cuenta festivos."),
        .concepto("Último contacto", "Última gestión registrada con esa persona en Relacionamiento."))),
      .prosp_tabla_ui(ns("personas"), searchable = FALSE)),
    panel("tarjeta", uiOutput(ns("tarjeta"))),
    panel("formulario",
      racafeForms::racafeForm(size = "compact", variant = "plain", uiOutput(ns("titulo")),
        fila(texto("nombre", racafeCore::Obligatorio("Nombre")), texto("cargo", "Cargo")),
        fila(texto("telefono", "Teléfono", type = "tel"), texto("correo", "Correo", type = "email")),
        fila(.selector_comercial(ns("zona"), "Zona horaria", .prosp_zonas, "", crear = FALSE),
             .selector_comercial(ns("idioma"), "Idioma", .prosp_idiomas, "")),
        # Envuelto para que conserve el mismo margen del campo vecino y queden alineados.
        fila(div(.prosp_selector(ns, "nivel", "Nivel de influencia", .prosp_niveles, empty_label = "Sin definir")),
             .selector_comercial(ns("red"), .prosp_directorio_etiquetas[["red"]], multiple = TRUE,
                                 ayuda = "Escriba una y pulse Enter")),
        racafeForms::racafeInputTextArea("nota", "Preferencias de contacto", rows = 2, ns = ns,
                                         placeholder = "Por ejemplo: prefiere correo, los martes"),
        racafeForms::racafeFormFooter(uiOutput(ns("botones")), align = "right"))))
}

# Servidor del directorio. Devuelve la función que abre una entidad y entrega su interfaz.
.Directorio <- function(id, prosp, publicaciones, relacionar) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    campos <- c(names(.prosp_directorio_etiquetas), .prosp_perfil_campos)
    entidad <- reactiveVal(NULL)
    vista <- reactiveVal("lista")
    # Persona de la tarjeta, y sus datos al abrir el formulario, para no pisar los cambios de otra sesión.
    codigo <- reactiveVal(NULL)
    elegida <- reactiveVal(NULL)
    output$vista <- reactive(vista())
    outputOptions(output, "vista", suspendWhenHidden = FALSE)
    boton <- function(...) racafeForms::racafeButton(..., size = "xs", ns = ns)
    personas <- reactive({
      e <- req(entidad())
      .prosp_personas(prosp$fuente()$tablas, e$empresa_id, e$PerCod, e$iso2)
    })
    texto <- function(funcion) list(cell = function(valor) if (is.na(valor)) "—" else funcion(valor))
    tabla <- .tabla_completa("personas", personas, id_col = "contacto_id", modo_seleccion = "fila", searchable = FALSE,
      columnas = c("nombre", "cargo", "nivel", "idioma", "horario", "ultimo", "dias"), nombre_archivo = "directorio",
      col_labels = c(nombre = "Nombre", cargo = "Cargo", nivel = "Nivel", idioma = "Idioma",
                     horario = "Horario laboral", ultimo = "Último contacto", dias = "Días sin contacto"),
      col_specs = list(horario = texto(function(x) if (x) "En horario" else "Fuera"),
                       ultimo = texto(.formato_fecha_crm), dias = texto(as.character)))
    observeEvent(tabla$seleccion(), {
      codigo(tabla$seleccion()$fila$contacto_id)
      tabla$limpiar()
      vista("tarjeta")
    })
    # Tarjeta ----
    leer <- function() .prosp_persona_leer(prosp$fuente()$tablas, entidad()$empresa_id, codigo())
    # Los contactos creados en Consulta por cliente no están en la tabla de personas.
    editable <- reactive(length(leer()$persona_id) == 1L)
    output$tarjeta <- renderUI({
      e <- req(entidad())
      p <- as.list(personas()[personas()$contacto_id %in% req(codigo()), , drop = FALSE])
      req(length(p$contacto_id) == 1L)
      if (editable()) p$red <- leer()$red
      tablas <- prosp$fuente()$tablas
      tagList(
        div(class = "d-flex flex-wrap justify-content-between mb-2", style = "gap:6px;",
            boton("volver", paste("Volver a", e$empresa), icon = "arrow-left", variant = "ghost"),
            div(if (e$etapa != "DESCARTADO") {
                  boton("relacionar", "Relacionamiento", icon = "comments", variant = "ghost")
                },
                if (editable()) boton("editar", "Editar persona", icon = "pen", variant = "ghost"))),
        if (!editable()) .nota("Se registró en Consulta por cliente y se edita allí."),
        .prosp_persona_ui(p, e, utils::head(.prosp_persona_gestiones(tablas, codigo()), 5L),
                       .prosp_persona_proximo(tablas, e$empresa_id, codigo()),
                       .asesores_catalogo(publicaciones()$crm$tablas)))
    })
    observeEvent(input$volver, vista("lista"))
    observeEvent(input$relacionar, relacionar(entidad(), codigo()))
    # Formulario ----
    cargar <- function(persona = NULL) {
      elegida(persona)
      for (campo in c("nombre", "cargo", "telefono", "correo")) {
        updateTextInput(session, campo, value = .prosp_valor(persona[[campo]]))
      }
      updateTextAreaInput(session, "nota", value = .prosp_valor(persona$nota))
      racafeForms::racafeUpdateSelect(session, "nivel", selected = .prosp_valor(persona$nivel))
      .actualizar_selector_comercial(session, "zona", .prosp_zonas, .prosp_valor(persona$zona))
      .actualizar_selector_comercial(session, "idioma", .prosp_idiomas, .prosp_valor(persona$idioma))
      redes <- .prosp_separar(persona$red %||% NA)
      .actualizar_selector_comercial(session, "red", NULL, if (length(redes)) redes)
      vista("formulario")
    }
    output$titulo <- renderUI({
      persona <- elegida()
      .subtitulo(if (is.null(persona)) "Añadir persona" else
        paste(if (persona$persona_id == persona$empresa_id) "Editar contacto principal:" else "Editar persona:",
              persona$nombre), tags$div)
    })
    output$botones <- renderUI({
      persona <- elegida()
      tagList(if (!is.null(persona) && persona$persona_id != persona$empresa_id) {
        boton("eliminar", "Eliminar", icon = "trash", variant = "ghost")
      }, racafeForms::racafeButtonCancel("cancelar", "Cancelar", size = "xs", ns = ns),
      boton("guardar", "Guardar persona", icon = "check"))
    })
    observeEvent(input$agregar, cargar())
    observeEvent(input$editar, cargar(leer()))
    observeEvent(input$cancelar, vista(if (is.null(elegida())) "lista" else "tarjeta"))
    escribir <- function(valores, motivo) {
      if (prosp$sin_permiso()) return(invisible(NULL))
      id <- entidad()$empresa_id
      esperada <- elegida()
      tryCatch({
        prosp$escribir(function(t, operacional, corte, usuario) {
          .prosp_persona(t, operacional, corte, id, valores, esperada)
        }, motivo, id)
        vista(if (is.null(esperada) || is.null(valores)) "lista" else "tarjeta")
        racafeForms::racafeNotify(session, motivo, type = "success")
      }, error = function(e) {
        racafeForms::racafeNotify(session, "No se pudo guardar", conditionMessage(e), type = "error")
      })
    }
    observeEvent(input$guardar, escribir(stats::setNames(lapply(campos, function(x) input[[x]]), campos),
                                         "Persona guardada"))
    observeEvent(input$eliminar, {
      req(elegida())
      escribir(NULL, "Persona eliminada")
    })
    function(fila) {
      elegida(NULL)
      codigo(NULL)
      vista("lista")
      entidad(fila)
      .DirectorioUI(ns(NULL))
    }
  })
}

# Segmentación y potencial ----

.edicion_guardar <- function(ns, etiqueta) {
  racafeForms::racafeFormFooter(align = "right", racafeForms::racafeButton("guardar", etiqueta, icon = "check",
                                                                          size = "xs", ns = ns))
}

# País, región, tipo y foco. Al cambiar el país se propone su región, que se puede corregir.
.SegmentacionUI <- function(ns, fila, paises) {
  elegir <- function(campo, etiqueta, opciones) {
    .prosp_selector(ns, campo, etiqueta, opciones, empty_label = "Sin definir",
                    selected = if (fila[[campo]] %in% opciones) fila[[campo]])
  }
  renglon <- function(...) racafeForms::racafeFormRow(..., responsive = "fixed")
  racafeForms::racafeForm(size = "compact", variant = "plain",
    .titulo_seccion("Ubicación del cliente", descripcion = paste("No es el destino de la carga. La región sale del",
                                                                 "país y se puede corregir.")),
    if (is.na(fila$iso2)) .nota("Falta el código ISO: elija el país de la lista.", "warning"),
    renglon(.selector_comercial(ns("pais"), racafeCore::Obligatorio("País"), c("", sort(names(paises))),
                                if (fila$pais %in% names(paises)) fila$pais, crear = FALSE),
            elegir("region", "Región", names(.prosp_regiones))),
    .titulo_seccion("Tipo y foco"),
    if (!fila$comprador %in% c(NA, .prosp_compradores)) {
      .nota(paste0("Tipo registrado antes: ", fila$comprador, ". Elija el que corresponde en la lista vigente."),
            "warning")
    },
    renglon(elegir("comprador", "Tipo de comprador", .prosp_compradores), elegir("foco", "Foco", .prosp_focos)),
    .edicion_guardar(ns, "Guardar segmentación"))
}

.PotencialUI <- function(ns, fila, paises) {
  racafeForms::racafeForm(size = "compact", variant = "plain",
    .titulo_seccion("Volumen y margen", descripcion = "Obligatorios desde la etapa Prospecto."),
    .contacto_criterios(ns, valores = fila),
    .nota(paste("Pendiente por definir: el perfil de potencial para clientes de café diferenciado. Mientras tanto solo",
                "se registran el volumen y el margen.")),
    .edicion_guardar(ns, "Guardar potencial"))
}

# Servidor de una pestaña de edición: `leer` da los valores guardados y `guardar` los reemplaza si nadie los cambió.
# Devuelve la función que abre una entidad y entrega su formulario.
.EdicionEntidad <- function(id, prosp, nombre, formulario, leer, guardar) {
  moduleServer(id, function(input, output, session) {
    entidad <- reactiveVal(NULL)
    esperado <- reactiveVal(NULL)
    pais <- reactiveVal(NULL)
    paises <- reactive(.prosp_paises(prosp$fuente()$operacional$paises_syscafe))
    observeEvent(input$pais, {
      # Al abrir el formulario llega el país guardado: ese no debe reemplazar una región corregida a mano.
      if (!nzchar(input$pais) || identical(input$pais, pais())) return(NULL)
      pais(input$pais)
      racafeForms::racafeUpdateSelect(session, "region", selected = .prosp_region(paises()[[input$pais]]))
    })
    observeEvent(input$guardar, {
      if (prosp$sin_permiso()) return(invisible(NULL))
      id <- req(entidad())
      campos <- names(esperado())
      valores <- stats::setNames(lapply(campos, function(x) input[[x]]), campos)
      tryCatch({
        prosp$escribir(function(t, operacional, corte, usuario) {
          guardar(t, operacional, corte, id, valores, esperado())
        }, nombre, id)
        esperado(leer(prosp$fuente()$tablas, id))
        racafeForms::racafeNotify(session, "Cambios guardados", nombre, type = "success")
      }, error = function(e) {
        racafeForms::racafeNotify(session, "No se pudo guardar", conditionMessage(e), type = "error")
      })
    })
    function(fila) {
      entidad(fila$empresa_id)
      esperado(leer(prosp$fuente()$tablas, fila$empresa_id))
      pais(fila$pais)
      formulario(session$ns, fila, isolate(paises()))
    }
  })
}
