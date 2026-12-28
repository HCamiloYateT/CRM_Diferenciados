# Captura de oportunidades ----

.oportunidad_botones <- function(ns) {
  tagList(racafeForms::racafeButtonCancel("cancelar", "Cancelar", size = "xs", ns = ns),
          racafeForms::racafeButton("guardar", "Guardar oportunidad", icon = "check", size = "xs", ns = ns))
}

# Formulario de una oportunidad: fijo en la barra lateral o dentro de un modal.
CapturaOportunidadUI <- function(id, en_modal = FALSE) {
  ns <- NS(id)
  requerido <- racafeCore::Obligatorio
  elegir <- function(id, etiqueta, opciones) {
    racafeForms::racafeInputSelect(id, requerido(etiqueta), opciones, selected = opciones[[1L]], empty = FALSE,
                                   search = FALSE, uppercase = FALSE, ns = ns)
  }
  fila <- function(...) racafeForms::racafeFormRow(..., responsive = "fixed")
  # Sin margen propio: dentro del panel condicional correría el campo respecto a su fila.
  elemento <- function(id, etiqueta) {
    conditionalPanel(sprintf("input.dimension === '%s'", id), ns = ns,
                     tagAppendAttributes(.selector_comercial(ns(id), requerido(etiqueta)), class = "mb-0"))
  }
  formulario <- racafeForms::racafeForm(size = "compact", variant = "plain",
    if (!en_modal) .subtitulo("Nueva oportunidad"),
    .selector_clientes(ns("cliente"), requerido("Cliente")),
    fila(elegir("dimension", "Medir por", .oportunidad_elementos),
         tagList(elemento("nombre", "Nombre comercial"), elemento("marca", "Marca"))),
    fila(elegir("unidad", "Unidad de medida", .oportunidad_unidad_opciones),
         racafeForms::racafeInputNumeric("cantidad", requerido("Volumen esperado"), value = NA, format = "integer",
                                         ns = ns)),
    fila(racafeForms::racafeInputDate("limite", requerido("Fecha límite para cumplir"),
                                      value = .HoyProductos() + .oportunidad_plazo_dias, ns = ns),
         racafeForms::racafeInputNumeric("margen_usc_lb", "Margen esperado (US¢/lb)", value = NA, format = "currency",
                                         ns = ns)),
    if (!en_modal) racafeForms::racafeFormFooter(.oportunidad_botones(ns), align = "right"))
  if (en_modal) return(formulario)
  racafeForms::racafePanel(title = NULL, formulario, padding = "compact", bordered = FALSE)
}

# Detalle de la oportunidad para revisarla antes de guardar.
.oportunidad_confirmacion <- function(campos, meta, clientes, responsable, registro) {
  coma <- racafeShiny::ObtenerFormato("coma")
  margen <- .gestion_numero(campos$margen_usc_lb, "margen esperado", TRUE)
  detalle <- list(
    Cliente = .cliente_etiqueta(campos$PerCod, clientes$PerRazSoc[match(campos$PerCod, clientes$PerCod)]),
    `Medir por` = names(.oportunidad_elementos)[match(meta$dimension, .oportunidad_elementos)],
    `Marca o nombre comercial` = meta$producto,
    `Volumen esperado` = paste(coma(meta$cantidad),
                               tolower(names(.oportunidad_unidad_opciones)[match(meta$unidad,
                                                                                 .oportunidad_unidad_opciones)])),
    `Equivalencia en sacos de 70 kg` = coma(meta$sacos),
    `Margen esperado (US¢/lb)` = if (!is.na(margen)) paste("$", formatC(margen, digits = 2, format = "f",
                                                                        big.mark = ",")),
    `MNFCC esperado (US$)` = if (!is.na(margen)) paste("$", coma(meta$sacos * .presupuesto_factor * margen)),
    `Fecha de registro` = .formato_fecha_crm(registro), `Fecha límite` = .formato_fecha_crm(meta$limite),
    Responsable = responsable)
  # racafeConfirmation() omite los campos nulos: el margen sin dato debe verse.
  lapply(detalle, function(x) x %||% "Sin información")
}

# Servidor de captura. En modal devuelve la función que abre el formulario, nuevo o con un registro.
CapturaOportunidad <- function(id, publicaciones, raiz, al_guardar, en_modal = FALSE) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    identidad <- .crm_identidad_notas(session)
    edicion <- reactiveVal(NULL)
    borrador <- reactiveVal(NULL)

    # Solo cambia con un corte nuevo: guardar gestión no debe reiniciar las listas.
    fuentes <- reactiveVal(NULL)
    observe(fuentes(publicaciones()$operacional$tablas[c("clientes", "lineas_pedido")]))
    cargar_listas <- function(cliente, nombre, marca) {
      clientes <- fuentes()$clientes
      # Al editar no se puede cambiar el cliente.
      if (!is.null(edicion())) clientes <- clientes[clientes$PerCod %in% cliente, , drop = FALSE]
      .actualizar_selector_clientes(session, "cliente", clientes, cliente)
      .actualizar_selector_comercial(session, "nombre", .comercial_vendidos(fuentes()$lineas_pedido, "MCNom"), nombre)
      .actualizar_selector_comercial(session, "marca", .comercial_vendidos(fuentes()$lineas_pedido, "MrcNom"), marca)
    }
    observeEvent(fuentes(), cargar_listas(input$cliente, input$nombre, input$marca))

    cargar <- function(valores = list()) {
      valor <- function(campo, inicial) {
        x <- valores[[campo]]
        if (is.null(x) || is.na(x)) inicial else x
      }
      dimension <- valor("dimension", "nombre")
      # Un registro antiguo por código de producto debe elegir marca o nombre comercial.
      if (!dimension %in% .oportunidad_elementos) {
        dimension <- "nombre"
        valores$producto <- NULL
      }
      elemento <- valor("producto", "")
      cargar_listas(valores$PerCod, if (dimension == "nombre") elemento else "",
                    if (dimension == "marca") elemento else "")
      racafeForms::racafeUpdateSelect(session, "dimension", selected = dimension)
      racafeForms::racafeUpdateSelect(session, "unidad", selected = valor("unidad", .oportunidad_unidad_opciones[[1L]]))
      racafeForms::racafeUpdateNumeric(session, "cantidad", value = valor("cantidad", NA))
      racafeForms::racafeUpdateNumeric(session, "margen_usc_lb", value = valor("margen_usc_lb", NA))
      racafeForms::racafeUpdateDate(session, "limite",
                                    value = valor("embarque", .HoyProductos() + .oportunidad_plazo_dias))
    }
    mostrar <- function(valores) {
      showModal(racafeForms::racafeModalDetail(
        title = if (is.null(edicion())) "Nueva oportunidad" else "Editar oportunidad", size = "subventana3",
        CapturaOportunidadUI(id, en_modal = TRUE),
        footer = racafeForms::racafeModalFooter(.oportunidad_botones(ns))))
      session$onFlushed(function() isolate(cargar(valores)), once = TRUE)
    }
    observeEvent(input$cancelar, if (en_modal) removeModal() else cargar())

    # Confirmación y guardado ----
    observeEvent(input$guardar, {
      if (.gestion_sin_permiso(session, identidad)) return(invisible(NULL))
      campos <- list(PerCod = input$cliente, estado = "ABIERTA", dimension = input$dimension,
                     producto = input[[input$dimension]], unidad = input$unidad, cantidad = input$cantidad,
                     margen_usc_lb = input$margen_usc_lb, embarque = input$limite)
      registro <- edicion()$registro %||% .HoyProductos()
      detalle <- tryCatch({
        .gestion_campo(campos$PerCod, "cliente")
        .oportunidad_confirmacion(campos, .oportunidad_validar(campos, registro), fuentes()$clientes,
                                  edicion()$responsable %||% identidad$usuario, registro)
      }, error = function(e) {
        racafeForms::racafeNotify(session, "Revise la oportunidad", conditionMessage(e), type = "warning")
        NULL
      })
      req(detalle)
      borrador(campos)
      showModal(racafeForms::racafeConfirmation("confirmar", detalle, title = "Confirmar oportunidad",
                                                cancel_label = "Volver", cancel_id = "volver", ns = ns))
    })
    observeEvent(input$volver, if (en_modal) mostrar(borrador()))
    observeEvent(input$confirmar, {
      campos <- req(borrador())
      t <- publicaciones()$operacional$tablas
      tryCatch({
        .gestion_guardar(raiz, "oportunidad", campos, edicion()$id, identidad$usuario, t$clientes, t$pedidos,
                         edicion()$esperado, grupos = identidad$grupos, sesion_local = identidad$local)
        borrador(NULL)
        removeModal()
        if (!en_modal) cargar()
        al_guardar()
        racafeForms::racafeNotify(session, "Oportunidad guardada", type = "success")
      }, error = function(e) {
        racafeForms::racafeNotify(session, "No se pudo guardar la oportunidad", conditionMessage(e), type = "error")
      })
    })

    function(origen = NULL, cliente = NULL) {
      if (.gestion_sin_permiso(session, identidad)) return(invisible(NULL))
      edicion(NULL)
      if (is.null(origen)) return(mostrar(list(PerCod = cliente)))
      t <- publicaciones()$crm$tablas
      valores <- .gestion_oportunidad(t, origen, publicaciones()$operacional$tablas)
      req(length(valores$PerCod) == 1L)
      valores$embarque <- valores$embarque_estimado
      edicion(list(id = origen, registro = valores$creada, responsable = valores$responsable,
                   esperado = .gestion_esperado(t, "oportunidades", origen)))
      mostrar(valores)
    }
  })
}
