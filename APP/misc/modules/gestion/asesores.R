# Catálogo de asesores ----

.asesor_usuario <- function(x) toupper(trimws(as.character(x)))

.asesor_correo_valido <- function(correo) grepl("^[^[:space:]@]+@[^[:space:]@]+[.][^[:space:]@]+$", correo)

.asesor_correo <- function(usuario) if (length(usuario)) paste0(tolower(usuario), "@racafe.com") else character()

# Asignación provisional de cartera ----
.asesor_provisional <- "LMGRANADOS"

.asesores_catalogo <- function(tablas, incluir_retirados = FALSE, solo_activos = FALSE) {
  guardados <- .gestion_filas(tablas, "asesores")
  nombres <- c(LMGRANADOS = "Lina Granados", JFCASTRO = "Juan Felipe Castro", PCAICEDOP = "Pablo Caicedo",
               TRESTREPO = "Tomás Restrepo", WMUNOZS = "Wilmar Muñoz", IRADICS = "Ildikó Radics",
               HVERGARA = "Hernán Vergara")
  claves <- setdiff(names(nombres), guardados$usuario)
  base <- data.frame(usuario = claves, nombre = unname(nombres[claves]),
                     correo = .asesor_correo(claves), vigente = rep(TRUE, length(claves)))
  orden <- .gestion_filas(tablas, "asesores_orden")
  eliminado <- orden$usuario[orden$eliminado]
  d <- rbind(guardados, base)
  if (!incluir_retirados) d <- d[!d$usuario %in% eliminado, , drop = FALSE]
  if (solo_activos) d <- d[d$vigente %in% TRUE, , drop = FALSE]
  d
}

.asesor_nombre <- function(usuario, catalogo) {
  nombre <- catalogo$nombre[match(.asesor_usuario(usuario), catalogo$usuario)]
  nombre[is.na(nombre)] <- usuario[is.na(nombre)]
  nombre
}

.asesor_asignado <- function(tablas, creador, seleccionado = NULL) {
  elegido <- .asesor_usuario(.gestion_texto(seleccionado %||% creador))
  catalogo <- .asesores_catalogo(tablas)
  encontrado <- match(elegido, catalogo$usuario)
  if (!is.na(encontrado) && isTRUE(catalogo$vigente[encontrado])) return(elegido)
  if (is.null(seleccionado)) {
    stop("Su usuario no está activo en el catálogo de Personas. Solicite su activación.", call. = FALSE)
  }
  stop("Seleccione un responsable vigente.", call. = FALSE)
}

# Guarda un asesor del catálogo; solo administradores y sin pisar cambios de otra sesión.
.asesores_guardar <- function(raiz, clave, nombre, correo, vigente, identidad, origen,
                              pedidos = NULL, posicion = NULL) {
  if (!.crm_es_admin(identidad$usuario, identidad$grupos)) {
    stop("Solo un administrador puede editar el catálogo.", call. = FALSE)
  }
  clave <- .asesor_usuario(.gestion_campo(clave, "usuario"))
  nombre <- .gestion_campo(nombre, "nombre del asesor")
  correo <- tolower(.gestion_campo(correo, "correo"))
  if (!grepl("^[A-Z0-9._-]+$", clave) || !.asesor_correo_valido(correo)) {
    stop("Indique un usuario válido y un correo electrónico válido.", call. = FALSE)
  }
  .gestion_actualizar(raiz, function(tablas) {
    a <- tablas$asesores
    actual <- a[a$usuario == clave, , drop = FALSE]
    rownames(actual) <- NULL
    rownames(origen) <- NULL
    if (!identical(actual, origen)) stop("El asesor cambió en otra sesión. Vuelva a seleccionarlo.", call. = FALSE)
    fila <- data.frame(usuario = clave, nombre = nombre, correo = correo, vigente = isTRUE(vigente))
    tablas$asesores <- .gestion_upsert(a, fila, "usuario")
    i <- match(clave, tablas$asesores_orden$usuario)
    if (!is.na(i)) tablas$asesores_orden$eliminado[i] <- FALSE
    if (!is.null(posicion)) tablas$asesores_orden <- .asesores_reordenar(tablas, pedidos, clave, posicion)
    tablas
  }, identidad$usuario, "Actualizar catálogo de asesores", clave)
}

.asesores_filas <- function(pedidos, catalogo, orden = .gestion_filas(NULL, "asesores_orden")) {
  creadores <- .asesor_usuario(pedidos$PdcUsu)
  claves <- unique(c(creadores, catalogo$usuario))
  claves <- claves[!is.na(claves) & grepl("^[A-Z0-9._-]+$", claves)]
  claves <- setdiff(claves, orden$usuario[orden$eliminado])
  i <- match(claves, catalogo$usuario)
  fechas <- pedidos$fecha_creacion %||% rep(as.Date(NA), length(creadores))
  recientes <- order(fechas, decreasing = TRUE, na.last = NA)
  ultima <- fechas[recientes[match(claves, creadores[recientes])]]
  filas <- data.frame(usuario = claves, nombre = .asesor_nombre(claves, catalogo),
                      correo = ifelse(is.na(i), "", catalogo$correo[i]),
                      vigente = !is.na(i) & catalogo$vigente[i], ultima_creacion = ultima)
  manual <- orden$orden[match(filas$usuario, orden$usuario)]
  manual[is.na(manual)] <- Inf
  filas[order(manual, -as.numeric(filas$ultima_creacion), filas$usuario, na.last = TRUE), , drop = FALSE]
}

.asesores_reordenar <- function(tablas, pedidos, clave, posicion) {
  orden <- tablas$asesores_orden
  claves <- .asesores_filas(pedidos, .asesores_catalogo(tablas), orden)$usuario
  if (length(posicion) != 1L || !is.numeric(posicion) || !is.finite(posicion) ||
      posicion != trunc(posicion) || !posicion %in% seq_along(claves) || !clave %in% claves) {
    stop("Indique una posición válida dentro del listado.", call. = FALSE)
  }
  if (match(clave, claves) == posicion) return(orden)
  claves <- append(claves[claves != clave], clave, after = posicion - 1L)
  filas <- data.frame(usuario = claves, orden = seq_along(claves), eliminado = FALSE)
  rbind(orden[orden$eliminado, , drop = FALSE], filas)
}

.AsesoresUI <- function(id) {
  ns <- NS(id)
  ui <- .panel_vista("Personas", racafeModulos::TablaVancouverUI(ns("asesores"), descargable = FALSE),
                     uiOutput(ns("alta")))
  htmltools::attachDependencies(ui, racafeModulos::MenuAccionesDependencies())
}

# Servidor del catálogo de personas: alta, edición, orden y retiro.
.AsesoresServer <- function(id, publicaciones, raiz, refrescar) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    identidad <- .crm_identidad_notas(session)
    autorizado <- .crm_es_admin(identidad$usuario, identidad$grupos)
    origen <- reactiveVal(NULL)
    eliminar <- reactiveVal(NULL)
    pendiente <- reactiveVal(NULL)
    output$alta <- renderUI({
      req(autorizado)
      tagList(div(class = "small text-muted mt-1", "Catálogo independiente, sin jerarquía"),
              racafeForms::racafeFormFooter(
                racafeForms::racafeButton("anadir", "Nueva opción", icon = "plus",
                                          variant = "secondary", size = "xs", ns = ns),
                align = "right"
              ))
    })
    catalogo <- reactive(.asesores_catalogo(publicaciones()$crm$tablas))
    filas <- reactive({
      req(autorizado)
      d <- .asesores_filas(.tabla_fuente(publicaciones(), "pedidos"), catalogo(),
                           .gestion_filas(publicaciones()$crm$tablas, "asesores_orden"))
      d$numero <- seq_len(nrow(d))
      d$acciones <- d$usuario
      d
    })
    boton_accion <- function(clave, accion, titulo, icono) {
      evento <- jsonlite::toJSON(ns("accion"), auto_unbox = TRUE)
      valor <- jsonlite::toJSON(list(usuario = clave, tipo = accion), auto_unbox = TRUE)
      onclick <- sprintf("Shiny.setInputValue(%s,%s,{priority:'event'});", evento, valor)
      if (accion == "editar") {
        return(tags$button(type = "button", class = "rm-action-option",
                           style = "--rm-action-color:var(--color-gray-920);",
                           title = titulo, `aria-label` = titulo, onclick = onclick, icon(icono)))
      }
      variante <- if (accion == "eliminar") "danger" else "secondary"
      tagAppendAttributes(
        racafeForms::racafeButton(paste("fila", accion, clave, sep = "_"), NULL, icon = icono,
                                  variant = variante, size = "xxs", title = titulo, ns = ns),
        `aria-label` = titulo, onclick = onclick,
        style = paste0("height:19px;min-height:19px;width:19px;min-width:19px;padding:0;",
                       "font-size:10px;line-height:17px;margin:0;border-radius:50%;")
      )
    }
    racafeModulos::TablaVancouverServer(
      "asesores", data = filas, id_col = "usuario", modo_seleccion = "ninguno", descargable = FALSE, sortable = FALSE,
      tabla_fn = function(datos, ...) {
        tabla <- racafeShiny::gt_minimal_style(gt::gt(datos))
        tabla <- gt::cols_move_to_start(tabla, columns = "numero")
        gt::tab_options(tabla, table.width = gt::pct(100), table.font.size = gt::px(11),
                        data_row.padding = gt::px(1), column_labels.padding = gt::px(2),
                        table_body.hlines.style = "none", row.striping.include_table_body = FALSE)
      },
      col_specs = list(
        numero = list(name = "#", align = "center", minWidth = 28,
                      format = list(digits = 0, separators = FALSE)),
        usuario = list(name = "Usuario"),
        nombre = list(name = "Nombre de la persona"),
        correo = list(name = "Correo"),
        vigente = list(name = "Activo", cell = function(valor) {
          racafeForms::racafeStatusBadge(if (valor) "Sí" else "No",
                                         variant = if (valor) "success" else "neutral")
        }),
        ultima_creacion = list(name = "Última creación de pedido", cell = function(fecha) {
          if (is.na(fecha)) "—" else .formato_fecha_crm(fecha)
        }),
        acciones = list(name = "Acciones", cell = function(clave, indice) {
          tags$span(class = "d-inline-flex align-items-center", style = "gap:3px;white-space:nowrap;",
                    boton_accion(clave, "editar", "Editar", "pen"),
                    if (indice > 1L) boton_accion(clave, "subir", "Subir", "arrow-up"),
                    if (indice < nrow(filas())) boton_accion(clave, "bajar", "Bajar", "arrow-down"),
                    if (!identical(clave, .asesor_provisional)) {
                      boton_accion(clave, "eliminar", "Eliminar", "trash")
                    })
        })
      )
    )
    editar <- function(fila = NULL) {
      pendiente(NULL)
      anterior <- .gestion_filas(publicaciones()$crm$tablas, "asesores")
      clave <- if (is.null(fila)) NULL else fila$usuario
      origen(list(clave = clave, fila = anterior[anterior$usuario %in% clave, , drop = FALSE]))
      showModal(racafeForms::racafeModalDetail(
        title = if (is.null(clave)) "Añadir asesor" else paste("Editar asesor", clave), size = "subventana3",
        racafeForms::racafeForm(
          if (is.null(clave)) racafeForms::racafeInputText("usuario_nuevo", "Usuario", required = TRUE, ns = ns),
          racafeForms::racafeInputText("nombre", "Nombre de la persona",
                                       value = fila$nombre %||% "", required = TRUE, ns = ns),
          racafeForms::racafeInputText("correo", "Correo", value = fila$correo %||% "", required = TRUE, ns = ns),
          if (!is.null(clave)) {
            racafeForms::racafeInputNumeric("posicion", "Posición en el listado", value = fila$numero,
                                            format = "integer", min = 1, max = nrow(filas()), ns = ns)
          },
          racafeForms::racafeInputSwitch("vigente", "Activo · disponible en listas",
                                         value = fila$vigente %||% TRUE, ns = ns),
          variant = "plain"
        ),
        footer = racafeForms::racafeModalFooter(
          modalButton("Cancelar"),
          racafeForms::racafeButton("guardar", "Guardar", icon = "check", ns = ns)
        )
      ))
    }
    observeEvent(input$anadir, {
      req(autorizado)
      editar()
    })
    observeEvent(input$guardar, {
      registro <- origen()
      req(autorizado, !is.null(registro))
      tryCatch({
        clave <- registro$clave %||% .asesor_usuario(input$usuario_nuevo)
        if (is.null(registro$clave) && clave %in% filas()$usuario) stop("El usuario ya está en el catálogo.")
        correo <- .gestion_campo(input$correo, "correo")
        nombre <- .gestion_campo(input$nombre, "nombre de la persona")
        if (!.asesor_correo_valido(correo)) stop("Indique un correo electrónico válido.")
        posicion <- if (!is.null(registro$clave)) input$posicion %||% NA_real_
        pedidos <- .tabla_fuente(publicaciones(), "pedidos")
        pendiente(list(clave = clave, nombre = nombre, correo = correo, vigente = isTRUE(input$vigente),
                       origen = registro$fila, pedidos = pedidos, posicion = posicion))
        racafeForms::racafeConfirm(session, "confirmar_guardar", "¿Guardar información de la persona?",
          paste(clave, nombre, correo, if (isTRUE(input$vigente)) "ACTIVO" else "INACTIVO", sep = " · "), ns = ns)
      }, error = function(e) racafeForms::racafeNotify(session, "No se pudo guardar", conditionMessage(e),
                                                       type = "error"))
    })
    observeEvent(input$confirmar_guardar, {
      datos <- pendiente()
      pendiente(NULL)
      if (!isTRUE(input$confirmar_guardar)) return(invisible(NULL))
      req(autorizado, !is.null(datos))
      tryCatch({
        .asesores_guardar(raiz, datos$clave, datos$nombre, datos$correo, datos$vigente, identidad, datos$origen,
                          pedidos = datos$pedidos, posicion = datos$posicion)
        origen(NULL)
        removeModal()
        refrescar()
        racafeForms::racafeNotify(session, "Asesor guardado", type = "success")
      }, error = function(e) racafeForms::racafeNotify(session, "No se pudo guardar", conditionMessage(e),
                                                       type = "error"))
    })
    aplicar_orden <- function(clave, paso = NULL) {
      req(autorizado, clave %in% filas()$usuario)
      pedidos <- .tabla_fuente(publicaciones(), "pedidos")
      tryCatch({
        .gestion_actualizar(raiz, function(tablas) {
          orden <- tablas$asesores_orden
          claves <- .asesores_filas(pedidos, .asesores_catalogo(tablas), orden)$usuario
          i <- match(clave, claves)
          if (is.na(i)) stop("El asesor ya no está disponible.")
          if (is.null(paso)) {
            if (identical(clave, .asesor_provisional)) stop("Lina Granados está asignada a la cartera provisional.")
            fila <- data.frame(usuario = clave, orden = NA_integer_, eliminado = TRUE)
            tablas$asesores_orden <- .gestion_upsert(orden, fila, "usuario")
          } else if ((i + paso) %in% seq_along(claves)) {
            tablas$asesores_orden <- .asesores_reordenar(tablas, pedidos, clave, i + paso)
          }
          tablas
        }, identidad$usuario, if (is.null(paso)) "Retirar asesor del catálogo" else "Reordenar asesores", clave)
        removeModal()
        refrescar()
      }, error = function(e) racafeForms::racafeNotify(session, "No se pudo guardar", conditionMessage(e),
                                                       type = "error"))
    }
    observeEvent(input$accion, {
      clave <- input$accion$usuario
      req(autorizado, is.character(clave), length(clave) == 1L, clave %in% filas()$usuario)
      switch(input$accion$tipo,
             editar = editar(filas()[filas()$usuario == clave, , drop = FALSE]),
             subir = aplicar_orden(clave, -1L),
             bajar = aplicar_orden(clave, 1L),
             eliminar = {
               eliminar(clave)
               racafeForms::racafeConfirm(session, "confirmar_eliminar", "¿Eliminar del catálogo?", clave, ns = ns)
             })
    })
    observeEvent(input$confirmar_eliminar, {
      clave <- eliminar()
      eliminar(NULL)
      if (isTRUE(input$confirmar_eliminar)) aplicar_orden(clave)
    })
  })
}
