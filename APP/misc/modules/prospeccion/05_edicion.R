# Prospección: directorio y potencial de una entidad ----

.prosp_directorio_etiquetas <- c(nombre = "Nombre", cargo = "Cargo", telefono = "Teléfono", correo = "Correo",
                                 red = "Red social o enlace")

.prosp_valor <- function(x) if (length(x) != 1L || is.na(x)) "" else x

# Directorio ----

.DirectorioUI <- function(id) {
  ns <- NS(id)
  texto <- function(...) racafeForms::racafeInputText(..., ns = ns)
  fila <- function(...) racafeForms::racafeFormRow(..., responsive = "fixed")
  tagList(
    .titulo_seccion("Personas de contacto", descripcion = "Haga clic en un nombre para editarlo o eliminarlo."),
    .prosp_tabla_ui(ns("personas"), searchable = FALSE),
    uiOutput(ns("titulo")),
    racafeForms::racafeForm(size = "compact", variant = "plain",
      fila(texto("nombre", racafeCore::Obligatorio("Nombre")), texto("cargo", "Cargo")),
      fila(texto("telefono", "Teléfono", type = "tel"), texto("correo", "Correo", type = "email")),
      texto("red", "Red social o enlace", placeholder = "Por ejemplo, LinkedIn o WhatsApp"),
      racafeForms::racafeFormFooter(uiOutput(ns("botones")), align = "right")))
}

# Servidor del directorio. Devuelve la función que abre una entidad y entrega su formulario.
.Directorio <- function(id, prosp) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    campos <- names(.prosp_directorio_etiquetas)
    entidad <- reactiveVal(NULL)
    elegida <- reactiveVal(NULL)
    cargar <- function(persona = NULL) {
      elegida(persona)
      for (campo in campos) updateTextInput(session, campo, value = .prosp_valor(persona[[campo]]))
    }
    personas <- reactive(.prosp_directorio(prosp$fuente()$tablas, req(entidad())$empresa_id, entidad()$PerCod))
    tabla <- racafeModulos::TablaVancouverServer("personas", personas, id_col = "contacto_id", columnas = campos,
      modo_seleccion = "fila", searchable = FALSE, col_labels = .prosp_directorio_etiquetas, page_size = 10,
      descargable = requireNamespace("writexl", quietly = TRUE), nombre_archivo = "directorio")
    observeEvent(tabla$seleccion(), {
      codigo <- tabla$seleccion()$fila$contacto_id
      tabla$limpiar()
      d <- .gestion_filas(prosp$fuente()$tablas, "empresa_personas")
      persona <- as.list(d[d$persona_id %in% codigo, , drop = FALSE])
      if (length(persona$persona_id)) return(cargar(persona))
      racafeForms::racafeNotify(session, if (codigo == entidad()$empresa_id) "Se edita en Identificación" else
        "Se registró en Consulta por cliente", type = "info")
    })
    output$titulo <- renderUI(.titulo_seccion(if (is.null(elegida())) "Añadir persona" else "Editar persona"))
    output$botones <- renderUI({
      boton <- function(...) racafeForms::racafeButton(..., size = "xs", ns = ns)
      tagList(if (!is.null(elegida())) {
        tagList(boton("eliminar", "Eliminar", icon = "trash", variant = "secondary"),
                racafeForms::racafeButtonCancel("cancelar", "Cancelar", size = "xs", ns = ns))
      }, boton("guardar", "Guardar persona", icon = "check"))
    })
    observeEvent(input$cancelar, cargar())
    escribir <- function(valores, motivo) {
      if (prosp$sin_permiso()) return(invisible(NULL))
      id <- entidad()$empresa_id
      esperada <- elegida()
      tryCatch({
        prosp$escribir(function(t, operacional, corte, usuario) {
          .prosp_persona(t, operacional, corte, id, valores, esperada)
        }, motivo, id)
        cargar()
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
      entidad(fila)
      .DirectorioUI(ns(NULL))
    }
  })
}

# Potencial ----

.prosp_separar <- function(valor) if (is.na(valor)) character() else strsplit(valor, "|", fixed = TRUE)[[1L]]

# Formulario con los valores guardados; `calidades` son las sugerencias de productos ya vendidos.
.PotencialUI <- function(id, valores, calidades) {
  ns <- NS(id)
  elegir <- function(campo, etiqueta, opciones, ...) {
    valor <- valores[[campo]]
    .prosp_selector(ns, campo, etiqueta, opciones, empty_label = "Sin definir",
                    selected = if (is.na(valor)) NULL else .prosp_separar(valor), ...)
  }
  texto <- function(campo, etiqueta) {
    racafeForms::racafeInputText(campo, etiqueta, value = .prosp_valor(valores[[campo]]), ns = ns)
  }
  # El detalle solo se pide cuando la respuesta es afirmativa.
  detalle <- function(campo, etiqueta) {
    conditionalPanel(paste0("input.", campo, " === 'Sí'"), ns = ns,
                     texto(paste0(campo, "_detalle"), racafeCore::Obligatorio(etiqueta)))
  }
  fila <- function(...) racafeForms::racafeFormRow(..., responsive = "fixed")
  elegidas <- .prosp_separar(valores$calidades)
  racafeForms::racafeForm(size = "compact", variant = "plain",
    .titulo_seccion("Volumen y margen", descripcion = "Obligatorios desde la etapa Prospecto."),
    .contacto_criterios(ns, valores = valores),
    .titulo_seccion("Perfil del negocio"),
    fila(columns = 3L, elegir("tostador", "¿Es tostador?", .prosp_si_no),
         elegir("alianza", "¿Tiene alianza con tostadora?", .prosp_si_no),
         elegir("maquila", "¿Maquila?", .prosp_si_no)),
    detalle("alianza", "Tostadora aliada"), detalle("maquila", "Detalle de la maquila"),
    fila(columns = 3L,
         racafeForms::racafeInputNumeric("anios", "Años de operación", value = valores$anios, format = "integer",
                                         ns = ns),
         elegir("tipo_compra", "Tipo de compra", .prosp_tipos_compra),
         elegir("frecuencia", "Frecuencia de compra", .prosp_frecuencias)),
    .titulo_seccion("Preferencias"),
    fila(.selector_comercial(ns("calidades"), "Orígenes o calidades preferidos", union(elegidas, calidades), elegidas,
                             multiple = TRUE),
         elegir("certificaciones", "Certificaciones de interés", .prosp_certificaciones, multiple = TRUE)),
    racafeForms::racafeInputTextArea("observaciones", "Observaciones", rows = 3, ns = ns,
                                     value = .prosp_valor(valores$observaciones)),
    racafeForms::racafeFormFooter(align = "right", racafeForms::racafeButton("guardar", "Guardar potencial",
                                                                            icon = "check", size = "xs", ns = ns)))
}

# Servidor del potencial. Devuelve la función que abre una entidad y entrega su formulario.
.Potencial <- function(id, prosp) {
  moduleServer(id, function(input, output, session) {
    entidad <- reactiveVal(NULL)
    esperado <- reactiveVal(NULL)
    leer <- function() .prosp_potencial(prosp$fuente()$tablas, entidad())
    observeEvent(input$guardar, {
      if (prosp$sin_permiso()) return(invisible(NULL))
      id <- req(entidad())
      campos <- names(esperado())
      valores <- stats::setNames(lapply(campos, function(x) input[[x]]), campos)
      tryCatch({
        prosp$escribir(function(t, operacional, corte, usuario) {
          .prosp_potencial_guardar(t, operacional, corte, id, valores, esperado())
        }, "Potencial de la entidad", id)
        esperado(leer())
        racafeForms::racafeNotify(session, "Potencial guardado", type = "success")
      }, error = function(e) {
        racafeForms::racafeNotify(session, "No se pudo guardar", conditionMessage(e), type = "error")
      })
    })
    function(id) {
      entidad(id)
      esperado(leer())
      vendidos <- .comercial_vendidos(prosp$lineas(), "MCNom")
      .PotencialUI(session$ns(NULL), esperado(), vendidos)
    }
  })
}

# Potencial diligenciado, para el detalle del registro.
.prosp_potencial_ficha <- function(x) {
  con_detalle <- function(respuesta, detalle) paste(stats::na.omit(c(respuesta, detalle)), collapse = ": ")
  varios <- function(valor) paste(.prosp_separar(valor), collapse = ", ")
  ficha <- c(`¿Es tostador?` = x$tostador, `¿Tiene alianza con tostadora?` = con_detalle(x$alianza, x$alianza_detalle),
             `¿Maquila?` = con_detalle(x$maquila, x$maquila_detalle),
             `Años de operación` = .presupuesto_formato(x$anios, "entero"), `Tipo de compra` = x$tipo_compra,
             `Frecuencia de compra` = x$frecuencia, `Orígenes o calidades preferidos` = varios(x$calidades),
             `Certificaciones de interés` = varios(x$certificaciones), Observaciones = x$observaciones)
  ficha[!is.na(ficha) & nzchar(ficha)]
}
