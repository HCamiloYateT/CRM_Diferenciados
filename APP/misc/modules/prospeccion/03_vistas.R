# Prospección: tablero y vista de cada etapa ----

# Vista de cada etapa y su icono en el menú.
.prosp_vistas <- c(contactos = "CONTACTO", prospectos = "PROSPECTO", leads = "LEAD", clientes_nuevos = "CLIENTE_NUEVO",
                   clientes_activos = "CLIENTE_ACTIVO", clientes_recuperar = "A_RECUPERAR",
                   descartados = "DESCARTADO")
.prosp_dimensiones <- c("Origen" = "origen", "País" = "pais", "Tipo de comprador" = "comprador",
                        "Responsable" = "Responsable")

.prosp_encabezado <- function(ns, titulo, nuevo = FALSE) {
  tagList(div(class = "d-flex flex-wrap align-items-center justify-content-between", h1(class = "mb-0", titulo),
              if (nuevo) .boton(ns("nuevo"), "Nuevo contacto", "plus")), .prosp_fuente_ui(ns))
}

.prosp_selector <- function(ns, id, etiqueta, opciones, ...) {
  racafeForms::racafeInputSelect(id, etiqueta, opciones, uppercase = FALSE, search = FALSE, ns = ns, ...)
}

# Tablero ----

# Interfaz del tablero: filtros y una columna por etapa.
ProspeccionKanbanUI <- function(id) {
  ns <- NS(id)
  columnas <- lapply(names(.etapas_crm), function(etapa) {
    colapsar <- tags$button(type = "button", class = "kb-collapse-toggle", `data-kb-toggle` = "true",
                            title = paste("Colapsar", .etapas_crm[[etapa]]), `aria-expanded` = "true",
                            icon("chevron-down"))
    columna <- racafeModulos::ColumnaKanbanUI(
      .etapas_crm[[etapa]], cuerpo = uiOutput(ns(paste0("tarjetas_", etapa)), class = "kb-cards"), cantidad = 0,
      color = .colores_etapa_crm[[etapa]], header_filled = FALSE,
      acciones = tagList(uiOutput(ns(paste0("alerta_", etapa)), inline = TRUE), colapsar))
    columna <- htmltools::tagQuery(columna)$find(".kpb-col-count")$empty()$
      append(textOutput(ns(paste0("cantidad_", etapa)), inline = TRUE))$allTags()
    div(class = "kpb-slot", style = "min-width:250px;", `data-kb-stage` = etapa, columna)
  })
  tablero <- tagAppendAttributes(racafeModulos::TableroKanbanUI(columnas, ns = ns), class = "rm-task-board-shared")
  div(class = "crm-vista crm-tareas-form", .prosp_encabezado(ns, "Kanban", nuevo = TRUE),
      racafeForms::racafeForm(variant = "plain", racafeForms::racafeFormRow(columns = 4L, responsive = "fixed",
        racafeForms::racafeInputText("buscar", "Buscar", placeholder = "Empresa, código o persona", ns = ns),
        uiOutput(ns("filtro_responsable")),
        .prosp_selector(ns, "comprador", "Tipo de comprador", .prosp_compradores, multiple = TRUE,
                        empty_label = "Todos"),
        .prosp_selector(ns, "origen", "Origen", c(.prosp_origenes, .prosp_carga$origen), multiple = TRUE,
                        empty_label = "Todos"))),
      .titulo_seccion("Etapas", metodologia = .prosp_metodologia,
                      descripcion = "Arrastre una tarjeta o use su menú para cambiarla de etapa."),
      tablero)
}

# Datos de la tarjeta que ayudan a decidir la siguiente acción en cada etapa.
.prosp_tarjeta <- function(fila, ns, simulado) {
  dato <- function(etiqueta, valor) racafeForms::racafeInfoItem(etiqueta, valor, empty = "Sin dato")
  numero <- function(campo, tipo = "entero") .presupuesto_formato(fila[[campo]], tipo)
  cliente <- fila$etapa %in% .prosp_clientes
  contexto <- if (cliente) paste("Último pedido:", .formato_fecha_crm(fila$ultimo)) else
    if (fila$etapa == "DESCARTADO") paste0(fila$motivo, " · desde ", .etapas_crm[fila$previa]) else
    paste(stats::na.omit(c(fila$pais, fila$comprador, fila$origen)), collapse = " · ")
  cuerpo <- if (cliente) {
    tagList(dato("Código", fila$PerCod), dato("País", fila$pais), dato("Sacos, 12 meses", numero("sacos_anio")),
            dato("Pedidos", numero("pedidos")), dato("Ventana", paste(numero("ventana"), "días")))
  } else {
    tagList(dato("Contacto", fila$contacto), dato("Potencial", paste(numero("sacos"), "sacos al año")),
            dato("Margen", paste(numero("margen", "unit"), "US¢/lb")),
            dato("En etapa", .formato_fecha_crm(fila$ingreso)))
  }
  acciones <- .prosp_disponibles(fila, simulado)
  menu <- racafeModulos::MenuAccionesUI(fila$empresa_id,
    stats::setNames(vapply(.prosp_acciones[acciones], `[[`, character(1), "titulo"), acciones), ns = ns,
    config = lapply(.prosp_acciones, function(x) list(icono = x$icono, color = "#495057")))
  tarjeta <- racafeModulos::TarjetaKanbanUI(fila$empresa,
    responsables = racafeForms::racafeStatusBadge(fila$Responsable, size = "xs"), contexto = contexto,
    cuerpo = cuerpo, menu = menu, color = .colores_etapa_crm[[fila$etapa]], codigo = fila$empresa_id,
    origen = fila$etapa, destinos = .prosp_destinos(fila$etapa, fila$previa))
  if (!.prosp_con_alerta(fila$etapa)) return(tarjeta)
  nivel <- c("ok", "warning", "critical")[findInterval(fila$dias, .prosp_alertas) + 1L]
  htmltools::tagAppendChild(tarjeta, tags$span(class = paste0("kpb-sla mt-1 kpb-sla-", nivel),
                                               icon("clock"), paste(fila$dias, "días sin gestión")))
}

.prosp_con_alerta <- function(etapa) etapa %in% c(.prosp_previas, "A_RECUPERAR")

# Servidor del tablero: tarjetas, conteos, alertas y cambio de etapa.
ProspeccionKanban <- function(id, prosp, acciones) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    sin_gestion <- reactiveVal(character())
    .prosp_fuente_server(input, output, session, prosp)
    output$filtro_responsable <- renderUI({
      opciones <- sort(unique(prosp$base()$Responsable))
      .prosp_selector(ns, "responsable", "Responsable", opciones, multiple = TRUE, empty_label = "Todos",
                      selected = intersect(isolate(input$responsable), opciones))
    })
    buscar <- debounce(reactive(tolower(trimws(input$buscar %||% ""))), 250)
    visibles <- reactive({
      d <- prosp$base()
      if (length(input$responsable)) d <- d[d$Responsable %in% input$responsable, , drop = FALSE]
      if (length(input$comprador)) d <- d[d$comprador %in% input$comprador, , drop = FALSE]
      if (length(input$origen)) d <- d[d$origen %in% input$origen, , drop = FALSE]
      if (nzchar(buscar())) {
        d <- d[grepl(buscar(), tolower(paste(d$empresa, d$PerCod, d$contacto)), fixed = TRUE), , drop = FALSE]
      }
      d
    })
    for (nombre in names(.etapas_crm)) local({
      etapa <- nombre
      limite <- reactiveVal(50L)
      # Primero lo que lleva más tiempo sin gestión; en las demás etapas, lo más reciente.
      filas <- reactive({
        d <- visibles()
        d <- d[d$etapa == etapa, , drop = FALSE]
        if (etapa %in% sin_gestion()) d <- d[d$dias >= .prosp_alertas[1L], , drop = FALSE]
        orden <- if (.prosp_con_alerta(etapa)) -d$dias else
          -as.numeric(if (etapa == "DESCARTADO") d$ingreso else d$ultimo)
        d[order(orden), , drop = FALSE]
      })
      output[[paste0("cantidad_", etapa)]] <- renderText(nrow(filas()))
      output[[paste0("tarjetas_", etapa)]] <- renderUI({
        d <- filas()
        if (!nrow(d)) return(.nota("Sin registros en esta etapa.", "empty"))
        simulado <- isolate(prosp$simulado())
        tarjetas <- lapply(seq_len(min(nrow(d), limite())), function(i) {
          .prosp_tarjeta(as.list(d[i, , drop = FALSE]), ns, simulado)
        })
        tagList(tarjetas, if (nrow(d) > limite()) .boton(ns(paste0("mas_", etapa)), "Mostrar 50 más", "plus"))
      })
      observeEvent(input[[paste0("mas_", etapa)]], limite(limite() + 50L))
      if (.prosp_con_alerta(etapa)) {
        output[[paste0("alerta_", etapa)]] <- renderUI({
          activa <- etapa %in% sin_gestion()
          titulo <- paste("Ver solo los de", .prosp_alertas[1L], "días o más sin gestión")
          tagAppendAttributes(racafeForms::racafeButton(paste0("filtrar_", etapa), NULL, icon = "clock", size = "xxs",
                                                        title = titulo, ns = ns,
                                                        variant = if (activa) "primary" else "secondary"),
                              `aria-label` = titulo, `aria-pressed` = tolower(as.character(activa)))
        })
        observeEvent(input[[paste0("filtrar_", etapa)]], {
          activas <- sin_gestion()
          sin_gestion(if (etapa %in% activas) setdiff(activas, etapa) else c(activas, etapa))
        })
      }
    })
    observeEvent(input$nuevo, acciones$nuevo())
    observeEvent(input$AccionSeleccionada, acciones$abrir(input$AccionSeleccionada$accion,
                                                          input$AccionSeleccionada$codigo))
    # Arrastrar solo abre el formulario: la tarjeta se mueve cuando el cambio queda guardado.
    observeEvent(input$MoverTarjeta, {
      x <- input$MoverTarjeta
      accion <- if (x$hacia == "DESCARTADO") "descartar" else if (x$desde == "DESCARTADO") "reactivar" else "promover"
      acciones$abrir(accion, x$codigo, x$hacia)
    })
  })
}

# Vista de una etapa ----

.prosp_cajas <- function(etapa) {
  if (etapa %in% .prosp_clientes) {
    return(c(Clientes = "users", `Sacos, 12 meses` = "weight-hanging", `Días desde el último pedido` = "calendar-day",
             `Ciclo de compra (días)` = "rotate", `Sacos históricos` = "boxes-stacked"))
  }
  if (etapa == "DESCARTADO") {
    return(c(Descartados = "ban", `Motivo principal` = "comment-slash", `Eran clientes` = "user-slash",
             `Potencial (sacos al año)` = "weight-hanging", Reactivados = "rotate-left"))
  }
  c(`En la etapa` = "layer-group", `Sin gestión` = "clock", `Días en la etapa` = "calendar-day",
    `Potencial (sacos al año)` = "weight-hanging", `Avanzan de etapa` = "arrow-trend-up")
}

# Valores y detalles de los indicadores de una etapa.
.prosp_indicadores <- function(base, eventos, etapa, hoy = .HoyProductos()) {
  d <- base[base$etapa == etapa, , drop = FALSE]
  n <- function(x) .presupuesto_formato(x, "entero")
  mediana <- function(x) n(stats::median(x, na.rm = TRUE))
  maximo <- function(x) if (any(is.finite(x))) n(max(x, na.rm = TRUE)) else "—"
  recientes <- function(dias) sum(d$ingreso > hoy - dias, na.rm = TRUE)
  if (etapa %in% .prosp_clientes) {
    ultimo <- as.numeric(hoy - d$ultimo)
    return(list(
      c(n(nrow(d)), n(sum(d$sacos_anio)), mediana(ultimo), mediana(d$ciclo), n(sum(d$sacos_historicos))),
      c(paste("Primer pedido este año:", sum(format(d$primer, "%Y") == format(hoy, "%Y"))),
        paste("Pedidos:", n(sum(d$pedidos_anio))), paste("Mediana. Máximo:", maximo(ultimo)),
        paste("Mediana. Sin ciclo:", sum(is.na(d$ciclo))), paste("Pedidos:", n(sum(d$pedidos))))))
  }
  if (etapa == "DESCARTADO") {
    motivos <- sort(table(d$motivo), decreasing = TRUE)
    ids <- base$empresa_id
    reactivados <- unique(eventos$empresa_id[eventos$desde %in% "DESCARTADO" & eventos$empresa_id %in% ids])
    return(list(
      c(n(nrow(d)), if (length(motivos)) n(motivos[[1L]]) else "—", n(sum(d$previa %in% "A_RECUPERAR")),
        n(sum(d$sacos, na.rm = TRUE)), n(length(reactivados))),
      c(paste("En 90 días:", recientes(90)), names(motivos)[1L] %||% "", "Descartados desde Por recuperar",
        paste("Sin dato:", sum(is.na(d$sacos))), "Volvieron a su etapa")))
  }
  tasas <- .prosp_tasas(.prosp_recorrido(base, eventos))
  tasas <- tasas[tasas$etapa == etapa, , drop = FALSE]
  list(c(n(nrow(d)), n(sum(d$dias >= .prosp_alertas[1L])), mediana(d$dias_etapa), n(sum(d$sacos, na.rm = TRUE)),
         .presupuesto_formato(tasas$Avance, "percent")),
       c(paste("Ingresaron en 30 días:", recientes(30)),
         paste0("Desde ", .prosp_alertas[1L], " días. Con ", .prosp_alertas[2L], " o más: ",
                sum(d$dias >= .prosp_alertas[2L])),
         paste("Mediana. Máximo:", maximo(d$dias_etapa)), paste("Sin dato:", sum(is.na(d$sacos))),
         paste(tasas$Avanzaron, "de", tasas$Ingresaron, "que ingresaron")))
}

# Barras horizontales con las diez categorías principales.
.prosp_barras <- function(valores, color, etiqueta, formato = "entero") {
  validate(need(length(valores) > 0, "Sin registros para graficar."))
  valores <- utils::head(valores, 10L)
  textos <- vapply(valores, .presupuesto_formato, character(1), formato)
  nombres <- htmltools::htmlEscape(names(valores))
  margen <- list(l = 24 + 8 * max(nchar(strtrim(nombres, 28L))), r = 48)
  p <- plotly::plot_ly(x = as.numeric(valores), y = nombres, type = "bar", orientation = "h", height = 300,
                       marker = list(color = color), text = textos, textposition = "outside", cliponaxis = FALSE,
                       hovertemplate = .plotly_hover_crm("%{y}", etiqueta, "%{text}"))
  .presupuesto_plot(p, list(hovermode = "closest", bargap = 0.35, margin = margen,
    xaxis = list(title = "", showticklabels = FALSE, rangemode = "tozero"),
    yaxis = list(title = "", automargin = TRUE, categoryorder = "array", categoryarray = rev(nombres),
                 tickmode = "array", tickvals = nombres, ticktext = strtrim(names(valores), 28L))))
}

.prosp_conteo <- function(x) {
  x[is.na(x)] <- "Sin registrar"
  conteo <- sort(table(x), decreasing = TRUE)
  stats::setNames(as.integer(conteo), names(conteo))
}

.prosp_ultimos_meses <- function(hoy = .HoyProductos()) {
  rev(format(seq(as.Date(format(hoy, "%Y-%m-01")), by = "-1 month", length.out = 12L), "%Y-%m"))
}

# Interfaz de una etapa: indicadores, distribución, evolución y detalle.
ProspeccionEtapaUI <- function(id) {
  ns <- NS(id)
  etapa <- .prosp_vistas[[id]]
  cliente <- etapa %in% .prosp_clientes
  descartado <- etapa == "DESCARTADO"
  dimensiones <- c(if (descartado) c("Motivo" = "motivo", "Etapa previa" = "previa"),
                   if (cliente) .prosp_dimensiones[-1L], if (cliente) .prosp_dimensiones[1L] else .prosp_dimensiones)
  dimensiones <- dimensiones[!duplicated(dimensiones)]
  grafica <- function(salida) div(class = "crm-plot-frame-compact",
                                  plotly::plotlyOutput(ns(salida), width = "100%", height = "300px"))
  meses <- switch(etapa, CLIENTE_NUEVO = "Primer pedido por mes", CLIENTE_ACTIVO = "Último pedido por mes",
                  A_RECUPERAR = "Salida de la ventana por mes", DESCARTADO = "Descartes por mes", "Ingresos por mes")
  div(class = "crm-vista", .prosp_encabezado(ns, .vistas[[id]]$titulo, nuevo = etapa == "CONTACTO"),
      .titulo_seccion("Indicadores", metodologia = .prosp_metodologia), uiOutput(ns("kpis")),
      fluidRow(
        column(6, .titulo_seccion("Distribución"),
               div(class = "row", column(6, .prosp_selector(ns, "dimension", "Analizar por", dimensiones,
                                                            empty = FALSE))),
               grafica("distribucion")),
        column(6, .titulo_seccion(meses, descripcion = paste("Últimos 12 meses,", if (etapa %in% .prosp_previas)
                 "con los que ya pasaron a otra etapa." else "según quienes están hoy en la etapa.")),
               grafica("meses"))),
      .titulo_seccion("Detalle", descripcion = paste("Haga clic en", if (cliente) "el código" else "la empresa",
                                                     "para ver su historial y sus acciones.")),
      racafeModulos::TablaVancouverUI(ns("detalle"), descargable = requireNamespace("writexl", quietly = TRUE)))
}

# Servidor de una etapa; los clientes y los registros previos muestran medidas distintas.
ProspeccionEtapa <- function(id, prosp, acciones) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    etapa <- .prosp_vistas[[id]]
    color <- .colores_etapa_crm[[etapa]]
    cliente <- etapa %in% .prosp_clientes
    cajas <- .prosp_cajas(etapa)
    .prosp_fuente_server(input, output, session, prosp)
    datos <- reactive({
      d <- prosp$base()
      d <- d[d$etapa == etapa, , drop = FALSE]
      d$previa <- unname(.etapas_crm[d$previa])
      d[order(if (cliente) d$ultimo else d$ingreso, decreasing = TRUE), , drop = FALSE]
    })
    # Indicadores ----
    indicadores <- reactive(.prosp_indicadores(prosp$base(), prosp$eventos(), etapa))
    output$kpis <- renderUI({
      d <- indicadores()
      div(class = "crm-pedido-kpis mb-2", lapply(seq_along(cajas), function(i) {
        .traza_caja(paste0("caja_", i), ns, names(cajas)[i], cajas[[i]], d[[1L]][i], d[[2L]][i])
      }))
    })
    for (i in seq_along(cajas)) local({
      posicion <- i
      racafeModulos::cajaValor_server(paste0("caja_", posicion), reactive(indicadores()[[1L]][posicion]),
                                      formato = NULL, formatear = function(valor) tags$span(valor))
    })
    # Gráficas ----
    output$distribucion <- plotly::renderPlotly({
      req(input$dimension)
      .prosp_barras(.prosp_conteo(datos()[[input$dimension]]), color, if (cliente) "Clientes" else "Registros")
    })
    output$meses <- plotly::renderPlotly({
      d <- datos()
      fechas <- if (etapa == "CLIENTE_ACTIVO") d$ultimo else d$ingreso
      if (etapa %in% .prosp_previas) {
        eventos <- prosp$eventos()
        fechas <- .prosp_dia(eventos$fecha[eventos$hacia %in% etapa])
      }
      validate(need(length(fechas) > 0, "Sin registros para graficar."))
      meses <- .prosp_ultimos_meses()
      conteo <- table(factor(format(fechas, "%Y-%m"), meses))
      etiquetas <- .etiquetas_mes_crm(meses)
      p <- plotly::plot_ly(x = I(etiquetas), y = as.integer(conteo), type = "bar", height = 300,
                           marker = list(color = color),
                           hovertemplate = .plotly_hover_crm("%{x}", "Registros", "%{y}"))
      eje <- list(title = "", rangemode = "tozero", tickformat = "d")
      if (max(conteo) <= 5) eje$dtick <- 1
      .presupuesto_plot(p, list(hovermode = "closest", bargap = 0.35, yaxis = eje,
        xaxis = list(title = "", categoryorder = "array", categoryarray = etiquetas)))
    })
    # Detalle ----
    formato <- function(tipo) list(cell = function(valor) .presupuesto_formato(valor, tipo))
    fecha <- list(cell = function(valor) if (is.na(valor)) "—" else .formato_fecha_crm(valor))
    columnas <- if (cliente) {
      c("PerCod", "empresa", "pais", "origen", "primer", "ultimo", "pedidos", "sacos_anio", "ciclo", "ventana",
        "Responsable")
    } else {
      c("empresa", "pais", "comprador", "origen", if (etapa == "DESCARTADO") c("previa", "motivo"),
        "sacos", if (etapa != "DESCARTADO") "margen", "ingreso", if (etapa != "DESCARTADO") "dias", "Responsable")
    }
    tabla <- racafeModulos::TablaVancouverServer("detalle", datos, id_col = "empresa_id", modo_seleccion = "fila",
      descargable = requireNamespace("writexl", quietly = TRUE), nombre_archivo = id, columnas = columnas,
      col_labels = c(PerCod = "Código", empresa = "Empresa", pais = "País", comprador = "Tipo de comprador",
                     origen = "Origen", previa = "Etapa previa", motivo = "Motivo",
                     sacos = "Sacos al año", margen = "Margen (US¢/lb)",
                     ingreso = if (etapa == "DESCARTADO") "Fecha del descarte" else "En la etapa desde",
                     dias = "Días sin gestión", primer = "Primer pedido", ultimo = "Último pedido",
                     pedidos = "Pedidos", sacos_anio = "Sacos, 12 meses", ciclo = "Ciclo (días)",
                     ventana = "Ventana (días)"),
      col_specs = list(sacos = formato("entero"), margen = formato("unit"), ingreso = fecha, primer = fecha,
                       ultimo = fecha, pedidos = formato("entero"), sacos_anio = formato("entero"),
                       ciclo = formato("entero"), ventana = formato("entero"),
                       dias = c(formato("entero"), list(style = function(valor) {
                         if (valor >= .prosp_alertas[2L]) {
                           list(color = .presupuesto_semaforo[["bajo"]], fontWeight = "bold")
                         }
                       }))))
    observeEvent(tabla$seleccion(), {
      codigo <- tabla$seleccion()$fila$empresa_id
      tabla$limpiar()
      acciones$abrir("ver", codigo)
    })
    observeEvent(input$nuevo, acciones$nuevo())
  })
}

# Conversión ----

.conversion_cajas <- c(Registros = "address-book", `En proceso` = "spinner",
                       `Se convirtieron en clientes` = "handshake", `Días hasta el primer pedido` = "stopwatch",
                       Descartados = "ban")
.conversion_colores <- c(Cliente = .colores_etapa_crm[["CLIENTE_ACTIVO"]], `En proceso` = .colores_etapa_crm[["LEAD"]],
                         Descartada = .colores_etapa_crm[["DESCARTADO"]])
.conversion_metodologia <- c(
  "Base: entidades registradas en prospección. No cuenta a los clientes que ya compraban antes de registrarse.",
  "Conversión: registros con un primer pedido vigente, sobre los registros de la misma clase o etapa.",
  "Avanzaron: pasaron a una etapa posterior, aunque después se descartaran. Se puede pasar de contacto a lead.",
  "Un registro reciente ha tenido menos tiempo para avanzar: compare sobre todo los meses más antiguos.")

# Interfaz de conversión: avance por etapa y comparación por dimensión.
ConversionUI <- function(id) {
  ns <- NS(id)
  grafica <- function(salida) div(class = "crm-plot-frame-compact",
                                  plotly::plotlyOutput(ns(salida), width = "100%", height = "300px"))
  tabla <- function(salida) racafeModulos::TablaVancouverUI(ns(salida), searchable = FALSE,
                                                            descargable = requireNamespace("writexl", quietly = TRUE))
  div(class = "crm-vista", .prosp_encabezado(ns, "Conversión"),
      .titulo_seccion("Indicadores", metodologia = .conversion_metodologia), uiOutput(ns("kpis")),
      .titulo_seccion("Avance por etapa", descripcion = "Días: mediana entre el ingreso a la etapa y el avance."),
      tabla("etapas"),
      fluidRow(
        column(6, .titulo_seccion("Conversión a cliente"),
               div(class = "row", column(6, .prosp_selector(ns, "dimension", "Analizar por", .prosp_dimensiones,
                                                            empty = FALSE))), grafica("tasas")),
        column(6, .titulo_seccion("Resultado por mes de registro", descripcion = "Últimos 12 meses."),
               grafica("cohortes"))),
      .titulo_seccion("Comparación", descripcion = "Resultado de los registros por la dimensión elegida."),
      tabla("comparacion"))
}

# Resultado de los registros por la dimensión elegida.
.conversion_resumen <- function(d, dimension) {
  valor <- d[[dimension]]
  valor[is.na(valor)] <- "Sin registrar"
  conteo <- table(valor, factor(d$resultado, names(.conversion_colores)))
  dias <- tapply(as.numeric(d$CLIENTE - d$ingreso_registro), valor, stats::median, na.rm = TRUE)
  salida <- data.frame(Dimensión = rownames(conteo), Registros = as.integer(rowSums(conteo)),
                       Clientes = as.integer(conteo[, "Cliente"]), Proceso = as.integer(conteo[, "En proceso"]),
                       Descartadas = as.integer(conteo[, "Descartada"]), Dias = as.numeric(dias[rownames(conteo)]))
  salida$Conversion <- .presupuesto_razon(salida$Clientes, salida$Registros)
  salida[order(-salida$Conversion, -salida$Registros), , drop = FALSE]
}

# Servidor de conversión, solo con las entidades registradas en prospección.
Conversion <- function(id, prosp) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    .prosp_fuente_server(input, output, session, prosp)
    recorrido <- reactive(.prosp_recorrido(prosp$base(), prosp$eventos()))
    indicadores <- reactive({
      d <- recorrido()
      cuantos <- function(resultado) sum(d$resultado == resultado)
      parte <- function(resultado) {
        paste(.presupuesto_formato(.presupuesto_razon(cuantos(resultado), nrow(d)), "percent"), "de los registros")
      }
      dias <- as.numeric(d$CLIENTE - d$ingreso_registro)
      n <- function(x) .presupuesto_formato(x, "entero")
      list(c(n(nrow(d)), n(cuantos("En proceso")), n(cuantos("Cliente")), n(stats::median(dias, na.rm = TRUE)),
             n(cuantos("Descartada"))),
           c(paste("En 30 días:", sum(d$ingreso_registro > .HoyProductos() - 30)), parte("En proceso"),
             parte("Cliente"), "Mediana desde el registro", parte("Descartada")))
    })
    output$kpis <- renderUI({
      d <- indicadores()
      div(class = "crm-pedido-kpis mb-2", lapply(seq_along(.conversion_cajas), function(i) {
        .traza_caja(paste0("caja_", i), ns, names(.conversion_cajas)[i], .conversion_cajas[[i]], d[[1L]][i],
                    d[[2L]][i])
      }))
    })
    for (i in seq_along(.conversion_cajas)) local({
      posicion <- i
      racafeModulos::cajaValor_server(paste0("caja_", posicion), reactive(indicadores()[[1L]][posicion]),
                                      formato = NULL, formatear = function(valor) tags$span(valor))
    })
    formato <- function(tipo) list(cell = function(valor) .presupuesto_formato(valor, tipo))
    tabla <- function(id, datos, columnas, etiquetas = c()) {
      racafeModulos::TablaVancouverServer(id, datos, columnas = columnas, searchable = FALSE,
        descargable = requireNamespace("writexl", quietly = TRUE), nombre_archivo = paste0("conversion_", id),
        col_labels = reactive(c(Conversion = "Conversión a cliente", Avance = "Avance", Proceso = "En proceso",
                                Dias = "Días", if (id == "comparacion") c(Dimensión = names(.prosp_dimensiones)[
                                  match(input$dimension, .prosp_dimensiones)]))),
        col_specs = list(Ingresaron = formato("entero"), Avanzaron = formato("entero"), Siguen = formato("entero"),
                         Descartadas = formato("entero"), Registros = formato("entero"), Clientes = formato("entero"),
                         Proceso = formato("entero"), Avance = formato("percent"), Conversion = formato("percent"),
                         Dias = formato("entero")))
    }
    tabla("etapas", reactive(.prosp_tasas(recorrido())),
          c("Etapa", "Ingresaron", "Avanzaron", "Avance", "Dias", "Siguen", "Descartadas", "Conversion"))
    resumen <- reactive({
      req(input$dimension %in% .prosp_dimensiones)
      .conversion_resumen(recorrido(), input$dimension)
    })
    tabla("comparacion", resumen,
          c("Dimensión", "Registros", "Clientes", "Conversion", "Dias", "Proceso", "Descartadas"))
    output$tasas <- plotly::renderPlotly({
      d <- resumen()
      .prosp_barras(stats::setNames(d$Conversion, d$Dimensión), .conversion_colores[["Cliente"]], "Conversión",
                    "percent")
    })
    output$cohortes <- plotly::renderPlotly({
      d <- recorrido()
      validate(need(nrow(d) > 0, "Sin registros para graficar."))
      meses <- .prosp_ultimos_meses()
      conteo <- table(factor(format(d$ingreso_registro, "%Y-%m"), meses),
                      factor(d$resultado, names(.conversion_colores)))
      etiquetas <- .etiquetas_mes_crm(meses)
      p <- plotly::plot_ly(height = 300)
      for (resultado in names(.conversion_colores)) {
        p <- plotly::add_bars(p, x = I(etiquetas), y = as.integer(conteo[, resultado]), name = resultado,
          marker = list(color = .conversion_colores[[resultado]], line = list(color = "#FFFFFF", width = 2)),
          hovertemplate = .plotly_hover_crm("%{x}", resultado, "%{y}"))
      }
      .presupuesto_plot(p, list(barmode = "stack", hovermode = "closest", showlegend = TRUE, bargap = 0.35,
        margin = list(b = 70), legend = list(orientation = "h", y = -0.2, traceorder = "normal"),
        yaxis = list(title = "", rangemode = "tozero", tickformat = "d"),
        xaxis = list(title = "", categoryorder = "array", categoryarray = etiquetas)))
    })
  })
}
