# Prospección: directorio, segmentación y potencial de una entidad ----

.prosp_directorio_etiquetas <- c(nombre = "Nombre", cargo = "Cargo", telefono = "Teléfono", correo = "Correo",
                                 red = "Redes sociales o enlaces")

.prosp_valor <- function(x) if (length(x) != 1L || is.na(x)) "" else x

# Directorio ----

# La persona se crea o se edita en un panel que se abre sobre la tabla, sin otro modal.
.DirectorioUI <- function(id) {
  ns <- NS(id)
  texto <- function(...) racafeForms::racafeInputText(..., ns = ns)
  fila <- function(...) racafeForms::racafeFormRow(..., responsive = "fixed")
  tagList(
    .titulo_seccion("Personas de contacto", control = .boton(ns("agregar"), "Añadir persona", "plus"),
                    descripcion = "Haga clic en una persona para editarla o eliminarla."),
    conditionalPanel("output.abierto", ns = ns, div(class = "bg-light rounded p-3 mb-3",
      racafeForms::racafeForm(size = "compact", variant = "plain", uiOutput(ns("titulo")),
        fila(texto("nombre", racafeCore::Obligatorio("Nombre")), texto("cargo", "Cargo")),
        # Antes del teléfono, para que su lista abierta no tape el botón de guardar.
        .selector_comercial(ns("red"), .prosp_directorio_etiquetas[["red"]], multiple = TRUE,
                            ayuda = "Escriba una y pulse Enter; puede agregar varias"),
        fila(texto("telefono", "Teléfono", type = "tel"), texto("correo", "Correo", type = "email")),
        racafeForms::racafeFormFooter(uiOutput(ns("botones")), align = "right")))),
    .prosp_tabla_ui(ns("personas"), searchable = FALSE))
}

# Servidor del directorio. Devuelve la función que abre una entidad y entrega su formulario.
.Directorio <- function(id, prosp) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    campos <- names(.prosp_directorio_etiquetas)
    entidad <- reactiveVal(NULL)
    abierto <- reactiveVal(FALSE)
    elegida <- reactiveVal(NULL)
    output$abierto <- reactive(abierto())
    outputOptions(output, "abierto", suspendWhenHidden = FALSE)
    cargar <- function(persona = NULL, abrir = TRUE) {
      elegida(persona)
      for (campo in setdiff(campos, "red")) updateTextInput(session, campo, value = .prosp_valor(persona[[campo]]))
      redes <- .prosp_separar(persona$red %||% NA)
      .actualizar_selector_comercial(session, "red", NULL, if (length(redes)) redes)
      abierto(abrir)
    }
    personas <- reactive(.prosp_directorio(prosp$fuente()$tablas, req(entidad())$empresa_id, entidad()$PerCod))
    tabla <- .tabla_completa("personas", personas, id_col = "contacto_id", columnas = campos, modo_seleccion = "fila",
                             searchable = FALSE, col_labels = .prosp_directorio_etiquetas,
                             nombre_archivo = "directorio")
    observeEvent(tabla$seleccion(), {
      codigo <- tabla$seleccion()$fila$contacto_id
      tabla$limpiar()
      persona <- .prosp_persona_leer(prosp$fuente()$tablas, entidad()$empresa_id, codigo)
      if (length(persona$persona_id)) return(cargar(persona))
      racafeForms::racafeNotify(session, "Se registró en Consulta por cliente y se edita allí", type = "warning")
    })
    output$titulo <- renderUI({
      persona <- elegida()
      .subtitulo(if (is.null(persona)) "Añadir persona" else
        paste(if (persona$persona_id == persona$empresa_id) "Editar contacto principal:" else "Editar persona:",
              persona$nombre), tags$div)
    })
    output$botones <- renderUI({
      boton <- function(...) racafeForms::racafeButton(..., size = "xs", ns = ns)
      persona <- elegida()
      tagList(if (!is.null(persona) && persona$persona_id != persona$empresa_id) {
        boton("eliminar", "Eliminar", icon = "trash", variant = "ghost")
      }, racafeForms::racafeButtonCancel("cancelar", "Cancelar", size = "xs", ns = ns),
      boton("guardar", "Guardar persona", icon = "check"))
    })
    observeEvent(input$agregar, cargar())
    observeEvent(input$cancelar, cargar(abrir = FALSE))
    escribir <- function(valores, motivo) {
      if (prosp$sin_permiso()) return(invisible(NULL))
      id <- entidad()$empresa_id
      esperada <- elegida()
      tryCatch({
        prosp$escribir(function(t, operacional, corte, usuario) {
          .prosp_persona(t, operacional, corte, id, valores, esperada)
        }, motivo, id)
        cargar(abrir = FALSE)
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
      abierto(FALSE)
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
