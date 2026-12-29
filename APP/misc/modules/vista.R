# Módulo reutilizable por vista ----

.acciones_vista <- c(actividades = "gestion", oportunidades = "oportunidad",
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
      .panel_vista(if (id == "estado") "Registro de fuentes" else "Detalle", .tabla_ui(ns("tabla"))),
      if (id %in% c("productos", "tier_admin")) uiOutput(ns("administrar")),
      uiOutput(ns("dependencias")), uiOutput(ns("nota")))
}

# Vista de analítica por construir: muestra el alcance propuesto para definirlo.
.AnaliticaUI <- function(vista) {
  div(class = "crm-vista", h1(vista$titulo), .nota("En construcción"),
      .panel_vista("Alcance por definir",
                   racafeForms::racafeInfoGrid(columns = 1, lapply(names(vista$nota), function(campo) {
                     racafeForms::racafeInfoItem(campo, vista$nota[[campo]])
                   }))))
}

.formato_cantidad <- function(x) {
  if (!length(x) || is.na(x)) return("No disponible")
  format(x, big.mark = ".", decimal.mark = ",", trim = TRUE, scientific = FALSE, digits = 10L)
}

# Servidor común de las vistas del catálogo.
VistaServer <- function(id, vista, publicaciones, operativo, filtros, abrir_accion, cargando) {
  moduleServer(id, function(input, output, session) {
    datos <- reactive(.vista_datos(publicaciones(), operativo(), vista$fuente, filtros()))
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
