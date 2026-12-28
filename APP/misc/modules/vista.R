# Módulo reutilizable por vista ----

.acciones_vista <- c(contactos = "contacto", actividades = "gestion", oportunidades = "oportunidad",
                     muestras = "muestra", solicitudes = "muestra", tareas = "tarea", notas = "tarea")

.panel_vista <- function(titulo, ...) div(class = "mb-3", racafeForms::racafePanel(titulo, ...))

# Interfaz común de las vistas del catálogo: título, gráfica, detalle y acciones.
VistaUI <- function(id, vista) {
  ns <- NS(id)
  accion <- unname(.acciones_vista[id])
  div(class = "crm-vista",
      div(class = "crm-vista-cabecera", h1(vista$titulo),
          if (!is.na(accion)) .boton(ns("accion"), .acciones[[accion]]$titulo, "plus")),
      if (id == "catalogos") .AsesoresUI(id),
      uiOutput(ns("estado")),
      if (length(.acciones_pendientes[[id]])) {
        .panel_vista("Acciones del registro",
                     div(class = "crm-controles-registro", lapply(.acciones_pendientes[[id]], .boton_inactivo)),
                     tags$small("Pendiente de vínculo con el registro, permisos y servicio validado de gestión."))
      },
      if (!is.null(vista$grafico)) uiOutput(ns("panel_grafico")),
      if (id == "kanban") uiOutput(ns("tablero")),
      .panel_vista(if (id == "estado") "Registro de fuentes" else "Detalle", .tabla_ui(ns("tabla"))),
      if (id %in% c("productos", "tier_admin")) uiOutput(ns("administrar")),
      uiOutput(ns("dependencias")), uiOutput(ns("nota")))
}

.formato_cantidad <- function(x) {
  if (!length(x) || is.na(x)) return("No disponible")
  format(x, big.mark = ".", decimal.mark = ",", trim = TRUE, scientific = FALSE, digits = 10L)
}

# Servidor común de las vistas del catálogo.
VistaServer <- function(id, vista, publicaciones, operativo, filtros, abrir_accion, cargando) {
  moduleServer(id, function(input, output, session) {
    datos <- reactive({
      tabla <- .vista_datos(publicaciones(), operativo(), vista$fuente, filtros())
      if (id %in% c("prospectos", "leads") && !is.null(tabla)) {
        if (!"etapa" %in% names(tabla)) return(NULL)
        etapa <- if (id == "prospectos") "PROSPECTO" else "LEAD"
        tabla <- tabla[which(tabla$etapa == etapa), , drop = FALSE]
      }
      if (id == "prospectos_clientes") {
        pedidos <- operativo()$pedidos
        tabla <- .clientes_vista(tabla, pedidos, .margenes_filtrados(publicaciones(), pedidos))
      }
      tabla
    })
    output$estado <- renderUI({
      if (cargando()) return(.nota("Cargando publicación…"))
      estado <- if (vista$fuente == "registro") "Disponible" else .estado_fuente(publicaciones(), vista$fuente)
      if (estado != "Disponible") {
        tipo <- if (estado %in% c("Error de lectura", "Esquema incompatible")) "error" else "muted"
        return(.nota(paste(estado, "·", gsub("_", " ", vista$fuente)), tipo))
      }
      if (!is.null(datos()) && !nrow(datos())) return(.nota("Sin registros para los filtros activos.", "empty"))
      NULL
    })
    output$dependencias <- renderUI({
      fuentes <- .dependencias_vista[[id]]
      if (!length(fuentes)) return(NULL)
      filas <- lapply(seq_along(fuentes), function(i) {
        estado <- .estado_fuente(publicaciones(), unname(fuentes[i]))
        tags$li(strong(names(fuentes)[i]), paste("·", estado))
      })
      tags$details(class = "crm-panel", tags$summary("Disponibilidad de componentes"), tags$ul(filas))
    })
    output$nota <- renderUI(if (!is.null(vista$nota)) .nota(vista$nota))
    .tabla_server("tabla", reactive(.etiquetar_clientes(datos(), operativo()$clientes)), output)

    if (!is.null(vista$grafico)) {
      serie <- reactive({
        d <- datos()
        if (is.null(d) || !nrow(d)) return(NULL)
        conteo <- table(d$cohorte)
        data.frame(etiqueta = names(conteo), total = as.integer(conteo))
      })
      output$panel_grafico <- renderUI({
        dat <- serie()
        salida <- if (is.null(dat) || !nrow(dat)) {
          .nota("Serie no disponible para esta selección.", "muted")
        } else if (requireNamespace("plotly", quietly = TRUE)) {
          plotly::plotlyOutput(session$ns("grafico"), height = "500px")
        } else plotOutput(session$ns("grafico"), height = "500px")
        .panel_vista("Clientes por cohorte", salida)
      })
      if (requireNamespace("plotly", quietly = TRUE)) {
        output$grafico <- plotly::renderPlotly({
          dat <- serie()
          validate(need(!is.null(dat) && nrow(dat), "Serie no disponible para esta selección."))
          dat$etiqueta <- .etiquetas_mes_crm(dat$etiqueta)
          p <- plotly::plot_ly(dat, x = ~etiqueta, y = ~total, type = "bar", marker = list(color = "#DA291C"),
                               hovertemplate = .plotly_hover_crm("%{x}", "Clientes", "%{y:,.0f}"))
          tema <- if (.disponible_api("racafeGraph", "tema_racafe_plotly")) {
            racafeGraph::tema_racafe_plotly()
          } else list()
          ejes <- list(xaxis = list(title = "", automargin = TRUE, type = "category", categoryorder = "array",
                                    categoryarray = dat$etiqueta), yaxis = list(title = "Cantidad"))
          p <- do.call(plotly::layout, c(list(p), utils::modifyList(tema, ejes)))
          plotly::config(p, displayModeBar = FALSE)
        })
      } else {
        output$grafico <- renderPlot({
          dat <- serie()
          validate(need(!is.null(dat) && nrow(dat), "Serie no disponible para esta selección."))
          par(mar = c(7, 4, 1, 1))
          barplot(dat$total, names.arg = .etiquetas_mes_crm(dat$etiqueta), las = 2, col = "#DA291C",
                  ylab = "Cantidad", cex.names = 0.75)
        })
      }
    }

    if (id == "kanban") output$tablero <- renderUI({
      registros <- datos()
      if (is.null(registros) || !all(c("etapa", "empresa") %in% names(registros))) return(NULL)
      div(class = "crm-kpis", lapply(c("CONTACTO", "PROSPECTO", "LEAD"), function(etapa) {
        grupo <- registros[which(registros$etapa == etapa), , drop = FALSE]
        titulo <- h2(etapa, style = paste0("color:", .colores_etapa_crm[[etapa]]))
        div(class = "crm-panel", titulo, lapply(grupo$empresa, function(empresa) {
          if (.disponible_api("racafeModulos", "TarjetaKanbanUI")) return(racafeModulos::TarjetaKanbanUI(empresa))
          div(class = "crm-kpi", empresa)
        }))
      }))
    })
    if (id %in% c("productos", "tier_admin")) output$administrar <- renderUI({
      campos <- switch(id,
                       productos = c("Código original", "Descripción", "Marca", "Nombre comercial", "Producto",
                                     "Vigencia"),
                       tier_admin = c("Código de cliente", "Versión de método", "Tier propuesto", "Vigencia"))
      .panel_vista("Propuesta y aprobación",
                   tags$fieldset(class = "crm-form-grid", disabled = NA, lapply(seq_along(campos), function(i) {
                     racafeForms::racafeInputText(paste0("campo_", i), campos[i], ns = session$ns)
                   })),
                   .bloqueado("Aprobar cambios", "Pendiente de contrato aprobado, permisos y servicio de escritura."))
    })
    if (id %in% names(.acciones_vista)) observeEvent(input$accion, abrir_accion(unname(.acciones_vista[id])))
  })
}
