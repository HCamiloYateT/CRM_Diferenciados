# Captura de oportunidades ----

# Formulario para crear o editar una oportunidad desde la barra lateral.
CapturaOportunidadUI <- function(id) {
  ns <- NS(id)
  elegir <- function(id, etiqueta, opciones) {
    racafeForms::racafeInputSelect(id, etiqueta, opciones, selected = opciones[[1L]], empty = FALSE, search = FALSE,
                                   uppercase = FALSE, ns = ns)
  }
  fila <- function(...) racafeForms::racafeFormRow(..., responsive = "fixed")
  # Sin margen propio: dentro del panel condicional correría el campo respecto a su fila.
  elemento <- function(id, etiqueta) {
    conditionalPanel(sprintf("input.dimension === '%s'", id), ns = ns,
                     tagAppendAttributes(.selector_comercial(ns(id), etiqueta), class = "mb-0"))
  }
  tagList(
    # updateControlbar() solo alterna: abrirla siempre exige mirar su estado en el navegador.
    tags$script(HTML("Shiny.addCustomMessageHandler('crm-abrir-controlbar', function (x) {
      if (!document.body.classList.contains('control-sidebar-slide-open')) {
        $('#controlbar-toggle').ControlSidebar('toggle');
      }
    });")),
    racafeForms::racafePanel(title = NULL, padding = "compact", bordered = FALSE,
      racafeForms::racafeForm(size = "compact", variant = "plain",
        .subtitulo(textOutput(ns("titulo"), inline = TRUE)),
        .selector_clientes(ns("cliente"), "Cliente"),
        racafeForms::racafeInputText("asunto", "Asunto", ns = ns),
        fila(elegir("dimension", "Medir por", .oportunidad_elementos),
             tagList(elemento("nombre", "Nombre comercial"), elemento("marca", "Marca"))),
        fila(elegir("unidad", "Unidad de medida", .oportunidad_unidad_opciones),
             .campo_numero(ns("cantidad"), "Volumen esperado")),
        fila(racafeForms::racafeInputDate("limite", "Fecha límite para cumplir",
                                          value = .HoyProductos() + .oportunidad_plazo_dias, ns = ns),
             .campo_numero(ns("margen_usc_lb"), "Margen esperado (US¢/lb)")),
        racafeForms::racafeFormFooter(
          racafeForms::racafeButtonCancel("cancelar", "Cancelar", size = "xs", ns = ns),
          racafeForms::racafeButton("guardar", "Guardar oportunidad", icon = "check", size = "xs", ns = ns),
          align = "right")))
  )
}

# Servidor de captura. Devuelve la función que carga el formulario y abre la barra lateral.
CapturaOportunidad <- function(id, publicaciones, raiz, al_guardar) {
  moduleServer(id, function(input, output, session) {
    identidad <- .crm_identidad_notas(session)
    principal <- session$rootScope()
    edicion <- reactiveVal(NULL)
    output$titulo <- renderText(if (is.null(edicion())) "Nueva oportunidad" else "Editar oportunidad")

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

    cargar <- function(valores = list(), cliente = NULL) {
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
      cargar_listas(cliente, if (dimension == "nombre") elemento else "", if (dimension == "marca") elemento else "")
      updateTextInput(session, "asunto", value = valor("asunto", ""))
      racafeForms::racafeUpdateSelect(session, "dimension", selected = dimension)
      racafeForms::racafeUpdateSelect(session, "unidad", selected = valor("unidad", .oportunidad_unidad_opciones[[1L]]))
      updateNumericInput(session, "cantidad", value = valor("cantidad", NA_real_))
      updateNumericInput(session, "margen_usc_lb", value = valor("margen_usc_lb", NA_real_))
      racafeForms::racafeUpdateDate(session, "limite",
                                    value = valor("embarque_estimado", .HoyProductos() + .oportunidad_plazo_dias))
    }
    limpiar <- function() {
      edicion(NULL)
      cargar()
    }
    observeEvent(input$cancelar, limpiar())

    observeEvent(input$guardar, {
      if (.gestion_sin_permiso(session, identidad)) return(invisible(NULL))
      campos <- list(PerCod = input$cliente, estado = "ABIERTA", asunto = input$asunto, dimension = input$dimension,
                     producto = input[[input$dimension]], unidad = input$unidad, cantidad = input$cantidad,
                     margen_usc_lb = input$margen_usc_lb, embarque = input$limite)
      t <- publicaciones()$operacional$tablas
      tryCatch({
        .gestion_guardar(raiz, "oportunidad", campos, edicion()$id, identidad$usuario, t$clientes, t$pedidos,
                         edicion()$esperado, grupos = identidad$grupos, sesion_local = identidad$local)
        limpiar()
        al_guardar()
        racafeForms::racafeNotify(session, "Oportunidad guardada", type = "success")
      }, error = function(e) {
        racafeForms::racafeNotify(session, "No se pudo guardar la oportunidad", conditionMessage(e), type = "error")
      })
    })

    function(origen = NULL, cliente = NULL) {
      if (.gestion_sin_permiso(session, identidad)) return(invisible(NULL))
      valores <- list()
      edicion(NULL)
      if (!is.null(origen)) {
        t <- publicaciones()$crm$tablas
        valores <- .gestion_oportunidad(t, origen, publicaciones()$operacional$tablas)
        req(length(valores$PerCod) == 1L)
        cliente <- valores$PerCod
        edicion(list(id = origen, esperado = .gestion_esperado(t, "oportunidades", origen)))
        removeModal(principal)
      }
      cargar(valores, cliente)
      updateTabsetPanel(principal, "controlbarMenu", selected = "Oportunidades")
      session$sendCustomMessage("crm-abrir-controlbar", list())
    }
  })
}
