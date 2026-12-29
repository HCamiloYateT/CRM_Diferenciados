# Elementos comunes de la analítica comercial ----

# Tonos corporativos: los mismos de Presupuesto. El rojo intenso marca lo principal o lo que pide atención.
.ana_colores <- c(rojo = "#DA291C", grafito = "#48515A", dorado = "#D8A145", bronce = "#97702E", gris = "#8A949E",
                  claro = "#C3C9CF")
.ana_dimensiones <- c("Responsable" = "Responsable", "País" = "pais", "Tipo de comprador" = "comprador",
                      "Foco" = "foco")

# Datos ----

# Compras del PyG por cliente y día. Las operaciones sin cierre no suman.
.ana_ventas <- function(margenes) {
  if (!all(c("PerCod", "fecha", "sacos_cierre_70", "MNFCC") %in% names(margenes))) return(NULL)
  d <- margenes[which(!is.na(margenes$PerCod) & !is.na(margenes$fecha)), , drop = FALSE]
  as.data.frame(dplyr::summarise(dplyr::group_by(d, PerCod, fecha), sacos = .presupuesto_suma(sacos_cierre_70),
                                 margen = .presupuesto_suma(MNFCC), .groups = "drop"))
}

# Suma por cliente sin contar lo que falta; cero si el cliente no tiene registros.
.ana_sumar <- function(codigos, valores, universo) {
  valores <- replace(valores, !is.finite(valores), 0)
  total <- if (length(codigos)) rowsum(valores, codigos)[, 1L] else numeric()
  x <- unname(total[universo])
  replace(x, is.na(x), 0)
}

# Fecha que inicia una ventana de meses, o de días si el período es personalizado.
.ana_ventana <- function(meses = NULL, dias = NULL) {
  if (is.null(dias)) return(function(fecha) lubridate::add_with_rollback(fecha, -lubridate::period(meses, "months")))
  function(fecha) fecha - dias
}

# Clientes que dejan los filtros globales, con los datos que comparten todas las vistas.
.AnaliticaDatos <- function(publicaciones, operativo, prosp) {
  corte <- reactive(.presupuesto_corte(publicaciones()))
  clientes <- reactive({
    d <- operativo()$clientes
    validate(need(!is.null(d) && nrow(d) > 0L, "Sin clientes para los filtros activos."))
    base <- prosp$base_real()
    base <- base[match(d$PerCod, base$PerCod), , drop = FALSE]
    nombre <- .prod_texto(d, "PerRazSoc")
    pais <- .prod_texto(d, "pais")
    data.frame(PerCod = d$PerCod, Cliente = ifelse(is.na(nombre), d$PerCod, nombre), empresa_id = base$empresa_id,
               Responsable = ifelse(is.na(base$Responsable), .prod_texto(d, "Asesor"), base$Responsable),
               pais = ifelse(is.na(base$pais), pais, base$pais), region = base$region, comprador = base$comprador,
               foco = base$foco, origen = ifelse(is.na(base$origen), "Sin registrar", base$origen),
               Estado = unname(.etapas_crm[base$etapa]), Incorporacion = base$primer,
               descartado = base$etapa %in% "DESCARTADO")
  })
  ventas <- reactive({
    d <- .ana_ventas(.tabla_fuente(publicaciones(), "margenes"))
    validate(need(!is.null(d), "Pendiente de compras y margen conciliados en el PyG."))
    d[d$PerCod %in% clientes()$PerCod, , drop = FALSE]
  })
  # Segmento vigente con la configuración inicial; las demás vistas lo usan para describir a sus clientes.
  rfmv <- reactive(.rfmv_base(ventas(), corte(), .ana_ventana(12L), .ana_ventana(6L)))
  segmento <- function(codigos) {
    x <- rfmv()$Segmento[match(codigos, rfmv()$PerCod)]
    replace(x, is.na(x), .rfmv_sin_compras)
  }
  list(corte = corte, clientes = clientes, ventas = ventas, rfmv = rfmv, segmento = segmento,
       base = reactive({
         req(!is.null(operativo()$lineas_pedido))
         .presupuesto_base(publicaciones(), operativo())
       }))
}

# Filtros ----

.ana_columna <- function(...) column(12, class = "col-sm-6 col-lg-3", ...)
.ana_elegir <- function(ns, ...) .ana_columna(.prosp_selector(ns, ...))
.ana_mitad <- function(...) column(12, class = "col-lg-6", ...)
# Selector junto al título de una sección, con el alto de los íconos de ayuda para no correr las gráficas vecinas.
.ana_control <- function(ns, ...) {
  div(class = "d-flex align-items-center position-relative", style = "width:256px;margin:-3px 0;",
      shiny::tagAppendAttributes(.prosp_selector(ns, ...), class = "mb-0"))
}

.ana_filtros_ui <- function(ns, dimensiones = .ana_dimensiones, ...) {
  fluidRow(lapply(names(dimensiones), function(nombre) {
    .ana_elegir(ns, paste0("filtro_", dimensiones[[nombre]]), nombre, NULL, multiple = TRUE, empty_label = "Todos")
  }), ...)
}

# Clientes que dejan los filtros de la vista. Las opciones salen de los datos y lo elegido se conserva si existe.
.ana_filtros <- function(input, session, base, dimensiones = .ana_dimensiones) {
  observe({
    req(.visible_crm("kpis"))
    for (campo in dimensiones) {
      opciones <- sort(unique(stats::na.omit(base()[[campo]])))
      entrada <- paste0("filtro_", campo)
      racafeForms::racafeUpdateSelect(session, entrada, choices = opciones,
                                      selected = intersect(isolate(input[[entrada]]), opciones))
    }
  })
  observeEvent(input$restablecer, {
    for (campo in dimensiones) {
      racafeForms::racafeUpdateSelect(session, paste0("filtro_", campo), selected = character())
    }
  })
  reactive({
    d <- base()
    for (campo in dimensiones) {
      valores <- input[[paste0("filtro_", campo)]]
      if (length(valores)) d <- d[d[[campo]] %in% valores, , drop = FALSE]
    }
    d
  })
}

.ana_encabezado <- function(ns, titulo) {
  div(class = "d-flex flex-wrap align-items-center justify-content-between", h1(class = "mb-0", titulo),
      .boton(ns("restablecer"), "Restablecer filtros", "rotate-left"))
}

# Cajas ----

# Cajas de indicadores. `valores` entrega los valores y sus notas; las de `clic` llaman a `accion` con su nombre.
# `ancho` es el mínimo de cada caja en píxeles, para filas que no ocupan toda la pantalla.
.ana_cajas <- function(output, ns, salida, cajas, valores, clic = character(), accion = NULL, ancho = NULL) {
  rejilla <- if (!is.null(ancho)) sprintf("grid-template-columns:repeat(auto-fit,minmax(%dpx,1fr));", ancho)
  codigo <- function(i) paste0(salida, "_", i)
  output[[salida]] <- renderUI({
    notas <- valores()[[2L]]
    div(class = "crm-pedido-kpis mb-2", style = rejilla, lapply(seq_along(cajas), function(i) {
      div(class = "crm-pedido-caja",
          racafeModulos::cajaValor_ui(ns(codigo(i)), texto = names(cajas)[i], icono = cajas[[i]], detalle = notas[i],
                                      compact = TRUE, mostrar_boton = names(cajas)[i] %in% clic, label_boton = NULL,
                                      tooltip = "Ver en el detalle", button_size = "icon"))
    }))
  })
  for (i in seq_along(cajas)) local({
    posicion <- i
    caja <- racafeModulos::cajaValor_server(codigo(posicion), reactive(valores()[[1L]][posicion]), formato = NULL,
                                            formatear = function(valor) tags$span(valor))
    if (names(cajas)[posicion] %in% clic) {
      observeEvent(caja$click_detalle(), accion(names(cajas)[posicion]), ignoreInit = TRUE)
    }
  })
}

# Selección ----

# Lo elegido en una caja, gráfica o tabla limita el detalle hasta que se quite. `clave` es la columna del detalle.
.ana_seleccion <- function(input, output, session, clave = "PerCod") {
  actual <- reactiveVal(NULL)
  output$seleccion <- renderUI({
    if (is.null(actual())) return(tags$small(class = "text-muted", "Sin selección: se muestran todos."))
    div(class = "d-flex flex-wrap align-items-center", style = "gap:8px;",
        racafeForms::racafeStatusBadge(actual()$texto, "info", "xs"),
        .boton(session$ns("quitar_seleccion"), "Quitar", "xmark"))
  })
  observeEvent(input$quitar_seleccion, actual(NULL))
  list(fijar = function(texto, codigos) {
         actual(list(texto = texto, codigos = codigos))
         racafeForms::racafeNotify(session, paste0("Detalle: ", texto, " (", length(codigos), ")"), type = "info")
       },
       limpiar = function() actual(NULL),
       aplicar = function(d) {
         if (is.null(actual())) d else d[d[[clave]] %in% actual()$codigos, , drop = FALSE]
       })
}

# Lo mismo en un modal: abre la tabla `detalle` del módulo con los clientes elegidos. `volver` la abre de nuevo.
.ana_modal <- function(session, texto = "Haga clic en el código para abrir la ficha del cliente.") {
  actual <- reactiveVal(NULL)
  volver <- function() {
    showModal(racafeForms::racafeModalDetail(
      title = paste0(actual()$texto, " (", length(unique(actual()$codigos)), ")"), size = "subventana1",
      easy_close = TRUE, .prosp_tabla_ui(session$ns("detalle"), texto = texto)))
  }
  observeEvent(session$input$volver, volver())
  list(fijar = function(texto, codigos) {
         actual(list(texto = texto, codigos = codigos))
         volver()
       },
       limpiar = function() actual(NULL),
       boton = function() {
         if (!is.null(isolate(actual()))) .boton(session$ns("volver"), "Volver al listado", "arrow-left")
       },
       aplicar = function(d) d[d$PerCod %in% req(actual())$codigos, , drop = FALSE])
}

# Tablas ----

.ana_millones <- function(x) {
  paste0(if (isTRUE(round(x / 1e6) < 0)) "-", "$", .presupuesto_formato(abs(x) / 1e6, "entero"), " MM")
}
.ana_texto <- function(valor, tipo) {
  if (tipo == "fecha") return(if (is.na(valor)) "—" else .formato_fecha_crm(valor))
  if (tipo == "decimal") return(.prosp_decimal(valor))
  if (tipo == "millones") return(.presupuesto_formato(valor / 1e6, "unit"))
  .presupuesto_formato(valor, tipo)
}

# Tabla completa con el formato de cada columna; la fila TOTAL va resaltada.
.ana_tabla <- function(id, datos, etiquetas, formatos = character(), ..., id_col = "Grupo") {
  especificar <- reactive({
    d <- datos()
    nombres <- names(if (is.reactive(etiquetas)) etiquetas() else etiquetas)
    tipos <- if (is.reactive(formatos)) formatos() else formatos
    total <- function(valor, fila) {
      if (identical(as.character(d[[id_col]][fila]), "TOTAL")) list(fontWeight = "bold", background = "#F8F9FA")
    }
    stats::setNames(lapply(nombres, function(columna) {
      tipo <- tipos[columna]
      c(list(style = total), if (!is.na(tipo)) list(cell = function(valor) .ana_texto(valor, tipo)))
    }), nombres)
  })
  .tabla_completa(id, datos, columnas = reactive(names(if (is.reactive(etiquetas)) etiquetas() else etiquetas)),
                  id_col = id_col, col_labels = etiquetas, col_specs = especificar, ...)
}

# Gráficas ----

# Un clic en la gráfica entrega el punto elegido. `p` lleva la fuente con su espacio de nombres.
.ana_clicable <- function(p, fuente) {
  p$x$source <- fuente
  plotly::event_register(p, "plotly_click")
}
.ana_clic <- function(session, fuente, accion) {
  # Se escucha la entrada: plotly avisa en el registro si se le pregunta antes de que la gráfica exista.
  observeEvent(session$rootScope()$input[[paste0("plotly_click-", session$ns(fuente))]], {
    accion(plotly::event_data("plotly_click", source = session$ns(fuente), priority = "event"))
  })
}

# Mapa de calor con el valor escrito en cada celda; las filas se leen de arriba hacia abajo. Con `centro`, los tonos se
# separan a cada lado de ese valor. Un cero se muestra solo si `ceros` lo pide.
.ana_mapa <- function(matriz, titulos, formato, medida, alto = 320, centro = NULL, ceros = FALSE, textos = NULL) {
  validate(need(any(is.finite(matriz)), "Sin registros para graficar."))
  if (is.null(textos)) {
    textos <- matrix(vapply(matriz, .ana_texto, character(1), formato), nrow(matriz))
    textos[is.na(matriz) | (!ceros & matriz == 0)] <- ""
  }
  columnas <- colnames(matriz)
  valores <- matriz[is.finite(matriz)]
  if (is.null(centro) && any(valores < 0)) centro <- 0
  # Los extremos son versiones claras del rojo y el grafito para que el valor escrito se lea en todas las celdas.
  escala <- if (is.null(centro)) list(list(0, "#FBF3F2"), list(1, "#E9756C")) else
    list(list(0, "#A4ACB4"), list(0.5, "#F4F4F4"), list(1, "#E9756C"))
  amplitud <- max(1e-9, abs(valores - (centro %||% 0)))
  limites <- if (is.null(centro)) c(0, max(1e-9, valores)) else centro + c(-1, 1) * amplitud
  p <- plotly::plot_ly(x = columnas, y = rownames(matriz), z = unname(matriz), type = "heatmap", height = alto,
    text = textos, texttemplate = "%{text}", textfont = list(color = "#212529"),
    showscale = FALSE, xgap = 2, ygap = 2, zmin = limites[1L],
    zmax = limites[2L], colorscale = escala, hoverongaps = FALSE,
    hovertemplate = .plotly_hover_crm(paste0(titulos[["y"]], ": %{y}<br>", titulos[["x"]], ": %{x}"), medida,
                                      "%{text}"))
  eje <- function(titulo, valores, separacion = 12) {
    list(title = list(text = titulo, standoff = separacion), type = "category", categoryorder = "array",
         categoryarray = valores, automargin = TRUE, tickangle = 0, tickfont = list(size = 11))
  }
  # Los estilos pasan las etiquetas a mayúsculas y plotly mide el texto original: se reserva más espacio.
  margen <- list(l = 45 + 7.5 * max(nchar(rownames(matriz))), b = 50)
  .presupuesto_plot(p, list(hovermode = "closest", margin = margen,
                            xaxis = eje(titulos[["x"]], columnas),
                            yaxis = eje(titulos[["y"]], rev(rownames(matriz)), 35)))
}

# Barras horizontales; las negativas van en grafito.
.ana_barras <- function(valores, etiqueta, formato = "entero", alto = NULL) {
  validate(need(any(is.finite(valores)), "Sin registros para graficar."))
  valores <- valores[is.finite(valores)]
  alto <- alto %||% max(180, 60 + 26 * length(valores))
  textos <- vapply(valores, .ana_texto, character(1), formato)
  extremos <- range(0, valores)
  aire <- max(0.1 * diff(extremos), 1e-9)
  nombres <- htmltools::htmlEscape(names(valores))
  p <- plotly::plot_ly(x = as.numeric(valores), y = nombres, type = "bar", orientation = "h", height = alto,
    marker = list(color = unname(ifelse(valores < 0, .ana_colores["grafito"], .ana_colores["rojo"]))), text = textos,
    textposition = "outside", cliponaxis = FALSE, hovertemplate = .plotly_hover_crm("%{y}", etiqueta, "%{text}"))
  .presupuesto_plot(p, list(hovermode = "closest", bargap = 0.35,
    margin = list(l = 24 + 8 * max(nchar(strtrim(nombres, 28L))), r = 76),
    xaxis = list(title = "", showticklabels = FALSE, range = extremos + c(-aire * (extremos[1L] < 0), aire)),
    yaxis = list(title = "", automargin = TRUE, categoryorder = "array", categoryarray = rev(nombres),
                 tickmode = "array", tickvals = nombres,
                 ticktext = htmltools::htmlEscape(strtrim(names(valores), 28L)))))
}

# Barras apiladas de una matriz de períodos por serie, en valores o como parte del total de cada período.
.ana_apiladas <- function(matriz, colores, formato = "entero", relativo = FALSE, alto = 300,
                          unificado = FALSE) {
  valores <- if (relativo) .presupuesto_razon(pmax(matriz, 0), rowSums(pmax(matriz, 0))) else matriz
  etiquetas <- rownames(matriz)
  p <- plotly::plot_ly(height = alto)
  for (serie in colnames(matriz)) {
    texto <- vapply(matriz[, serie], .ana_texto, character(1), formato)
    if (relativo) texto <- paste0(vapply(valores[, serie], .ana_texto, character(1), "percent"), " (", texto, ")")
    p <- plotly::add_bars(p, x = I(etiquetas), y = valores[, serie], name = serie, text = texto, textposition = "none",
      marker = list(color = colores[[serie]], line = list(color = "#FFFFFF", width = 2)),
      hovertemplate = if (unificado) paste0("<b>", serie, "</b> %{text}<extra></extra>") else
        .plotly_hover_crm("%{x}", serie, "%{text}"))
  }
  .presupuesto_plot(p, list(barmode = if (any(matriz < 0, na.rm = TRUE) && !relativo) "relative" else "stack",
    hovermode = if (unificado) "x unified" else "closest", showlegend = TRUE, bargap = 0.35, margin = list(b = 70),
    legend = list(orientation = "h", y = -0.2, traceorder = "normal"),
    yaxis = if (relativo) list(title = "", range = c(0, 1.02), tickformat = ".0%") else
      c(list(title = "", rangemode = "tozero"),
        .presupuesto_marcas_eje(c(rowSums(pmax(matriz, 0), na.rm = TRUE), rowSums(pmin(matriz, 0), na.rm = TRUE)),
                                moneda = startsWith(formato, "moneda"))),
    xaxis = list(title = "", categoryorder = "array", categoryarray = etiquetas, tickangle = 0)))
}

# Dispersión de clientes o grupos, con el tamaño según una medida y un color por grupo.
.ana_dispersion <- function(d, x, y, tamano, grupo, colores, titulos, texto, formas = NULL, alto = 340, ejes = list()) {
  validate(need(any(is.finite(d[[x]]) & is.finite(d[[y]])), "Sin registros para graficar."))
  tope <- max(1e-9, abs(d[[tamano]]), na.rm = TRUE)
  p <- plotly::plot_ly(height = alto)
  for (nombre in intersect(names(colores), d[[grupo]])) {
    f <- which(d[[grupo]] == nombre)
    p <- plotly::add_trace(p, x = as.list(d[[x]][f]), y = as.list(d[[y]][f]), name = nombre, type = "scatter",
      mode = "markers", hovertext = as.list(texto[f]), customdata = as.list(d[[1L]][f]),
      hovertemplate = "%{hovertext}<extra></extra>",
      marker = list(color = colores[[nombre]], opacity = 0.75, line = list(color = "#FFFFFF", width = 1),
                    size = as.list(8 + 26 * sqrt(replace(abs(d[[tamano]][f]), is.na(d[[tamano]][f]), 0) / tope))))
  }
  eje <- function(titulo) list(title = list(text = titulo, standoff = 14L), automargin = TRUE)
  .presupuesto_plot(p, utils::modifyList(list(hovermode = "closest", showlegend = length(colores) > 1L, shapes = formas,
    margin = list(l = 70, r = 20, t = 10, b = 90),
    legend = list(orientation = "h", y = -95 / alto, traceorder = "normal", itemsizing = "constant"),
    xaxis = eje(titulos[[1L]]), yaxis = eje(titulos[[2L]])), ejes))
}

# Líneas de una matriz de períodos por serie.
.ana_lineas <- function(matriz, colores, formato, titulo = "", alto = 300, x = rownames(matriz), escalon = FALSE,
                        eje_x = list(), eje_y = list()) {
  validate(need(any(is.finite(matriz)), "Sin datos para graficar."))
  p <- plotly::plot_ly(height = alto)
  for (serie in colnames(matriz)) {
    texto <- vapply(matriz[, serie], .ana_texto, character(1), formato)
    p <- plotly::add_trace(p, x = x, y = matriz[, serie], name = serie, type = "scatter",
      mode = if (escalon) "lines" else "lines+markers", text = texto, marker = list(color = colores[[serie]], size = 6),
      line = list(color = colores[[serie]], width = 2, shape = if (escalon) "hv" else "linear"),
      hovertemplate = paste0("<b>", htmltools::htmlEscape(serie), "</b>: %{text}<extra></extra>"))
  }
  categorias <- if (is.character(x)) list(type = "category", categoryorder = "array", categoryarray = x)
  .presupuesto_plot(p, list(showlegend = ncol(matriz) > 1L, margin = list(l = 60, b = 80),
    legend = list(orientation = "h", y = -0.25, traceorder = "normal"),
    xaxis = utils::modifyList(c(list(title = "", tickangle = 0), categorias), eje_x),
    yaxis = utils::modifyList(list(title = titulo, automargin = TRUE, rangemode = "tozero",
                                   tickformat = if (formato == "percent") ".0%"), eje_y)))
}
