# Elementos comunes de la analítica comercial ----

# Tonos corporativos: los mismos de Presupuesto. El rojo intenso marca lo principal o lo que pide atención.
.ana_colores <- c(rojo = "#DA291C", grafito = "#48515A", dorado = "#D8A145", bronce = "#97702E", gris = "#8A949E",
                  claro = "#C3C9CF")
# Características para agrupar a los clientes. Para filtrarlos están los filtros globales.
.ana_dimensiones <- c("Asesor" = "Responsable", "Región" = "region", "Tipo de comprador" = "comprador",
                      "Foco" = "foco")

# Datos ----

# Compras del PyG por cliente y día. Las operaciones sin cierre no suman. Margen en US¢/lb = `cop` ÷ `base`, sumados
# por separado y solo con los cierres que tienen peso y tasa, como en Presupuesto; `usados` son los sacos de esos
# cierres.
.ana_ventas <- function(margenes) {
  if (!all(c("PerCod", "fecha", "sacos_cierre_70", "MNFCC") %in% names(margenes))) return(NULL)
  d <- margenes[which(!is.na(margenes$PerCod) & !is.na(margenes$fecha)), , drop = FALSE]
  d[.ana_partes] <- .ana_centavos(d)
  as.data.frame(dplyr::summarise(dplyr::group_by(d, PerCod, fecha), sacos = .presupuesto_suma(sacos_cierre_70),
                                 margen = .presupuesto_suma(MNFCC), cop = sum(cop), base = sum(base),
                                 usados = sum(usados), .groups = "drop"))
}

# Partes del margen en US¢/lb de cada cierre; cero si le falta el peso o la tasa.
.ana_partes <- c("cop", "base", "usados")
.ana_centavos <- function(d) {
  d <- data.frame(MNFCC = .presupuesto_numero(d, "MNFCC"), sacos_cierre = .presupuesto_numero(d, "kilos_pyg") / 70,
                  tasa_factura = .presupuesto_numero(d, "tasa_factura"))
  valido <- .presupuesto_convertible(d)
  data.frame(cop = ifelse(valido, d$MNFCC, 0),
             base = ifelse(valido, .presupuesto_factor * d$sacos_cierre * d$tasa_factura, 0),
             usados = ifelse(valido, d$sacos_cierre, 0))
}

# Margen en US¢/lb con los sacos, el MNFCC y la tasa promedio que lo explican, a partir de las partes ya sumadas.
.ana_libra <- function(cop, base, usados) {
  data.frame(MargenLibra = .presupuesto_razon(cop, base), SacosLibra = usados, MnfccLibra = cop,
             Tasa = .presupuesto_razon(base, .presupuesto_factor * usados))
}
.ana_total_libra <- function(d) .ana_libra(sum(d$cop), sum(d$base), sum(d$usados))
.ana_calculo <- function(d) .presupuesto_detalle_unitario(d$SacosLibra, d$MnfccLibra, d$Tasa)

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
.AnaliticaDatos <- function(publicaciones, operativo, filtros, prosp) {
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
    # Con todos los clientes: los puntajes y el segmento de cada uno no pueden depender de los filtros.
    d[d$PerCod %in% .tabla_fuente(publicaciones(), "clientes")$PerCod, , drop = FALSE]
  })
  # Segmento vigente con la configuración inicial; las demás vistas lo usan para describir a sus clientes.
  rfmv <- reactive(.rfmv_base(ventas(), corte(), .ana_ventana(12L), .ana_ventana(6L)))
  segmento <- function(codigos) {
    x <- rfmv()$Segmento[match(codigos, rfmv()$PerCod)]
    replace(x, is.na(x), .rfmv_sin_compras)
  }
  base <- reactive({
    req(!is.null(operativo()$lineas_pedido))
    .presupuesto_base(publicaciones(), operativo())
  })
  # Las canastas de quienes compran la marca o el nombre elegidos conservan todos sus productos.
  base_canastas <- reactive({
    sel <- filtros()
    if (!length(c(sel$marca, sel$nombre))) return(base())
    sel$marca <- sel$nombre <- NULL
    sel$cliente <- c("", clientes()$PerCod)
    .presupuesto_base(publicaciones(), .filtrar_operacional(publicaciones(), sel))
  })
  list(corte = corte, clientes = clientes, ventas = ventas, rfmv = rfmv, segmento = segmento, base = base,
       base_canastas = base_canastas)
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

# Filtro propio de una vista. Las opciones salen de los datos y lo elegido se conserva si existe.
.ana_filtro_ui <- function(ns, campo, etiqueta) {
  .ana_elegir(ns, paste0("filtro_", campo), etiqueta, NULL, multiple = TRUE, empty_label = "Todos")
}
.ana_filtro <- function(input, session, base, campo) {
  entrada <- paste0("filtro_", campo)
  observe({
    req(.visible_crm("kpis"))
    opciones <- sort(unique(stats::na.omit(base()[[campo]])))
    racafeForms::racafeUpdateSelect(session, entrada, choices = opciones,
                                    selected = intersect(isolate(input[[entrada]]), opciones))
  })
  observeEvent(input$restablecer, racafeForms::racafeUpdateSelect(session, entrada, selected = character()))
  reactive({
    d <- base()
    if (length(input[[entrada]])) d[d[[campo]] %in% input[[entrada]], , drop = FALSE] else d
  })
}

.ana_encabezado <- function(ns, titulo, ...) {
  div(class = "d-flex flex-wrap align-items-center justify-content-between",
      div(class = "d-flex flex-wrap align-items-center", h1(class = "mb-0", titulo), .ayudas_crm(...)),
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
                                      tooltip = "Ver los clientes", button_size = "icon"))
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

# Lo elegido en una caja, gráfica o tabla abre un modal con la tabla `detalle` del módulo; `clave` es la columna que
# identifica cada fila. `volver` lo abre de nuevo desde la ficha de un cliente.
.ana_modal <- function(session, texto = "Haga clic en el código para abrir la ficha del cliente.",
                       clave = "PerCod") {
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
       aplicar = function(d) d[d[[clave]] %in% req(actual())$codigos, , drop = FALSE])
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

# Tabla completa con el formato de cada columna; el TOTAL va resaltado.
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

# Títulos de los ejes de un mapa de cambios, con el mes de cada fecha comparada.
.ana_ejes_cambio <- function(actual, anterior) {
  mes <- function(fecha) paste0(" (", tolower(.meses_crm[as.integer(format(fecha, "%m"))]), format(fecha, " %Y)"))
  c(x = paste0("Actual", mes(actual)), y = paste0("Anterior", mes(anterior)))
}

# Mapa de calor con el valor escrito en cada celda; las filas se leen de arriba hacia abajo. Con `centro`, los tonos se
# separan a cada lado de ese valor. Un cero se muestra solo si `ceros` lo pide. `notas` es el detalle de cada celda.
.ana_mapa <- function(matriz, titulos, formato, medida, alto = 320, centro = NULL, ceros = FALSE, textos = NULL,
                      notas = NULL) {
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
    text = textos, hovertext = if (is.null(notas)) textos else matrix(paste0(textos, "<br>", notas), nrow(matriz)),
    texttemplate = "%{text}", textfont = list(color = "#212529"), showscale = FALSE, xgap = 2, ygap = 2,
    zmin = limites[1L], zmax = limites[2L], colorscale = escala, hoverongaps = FALSE,
    hovertemplate = .plotly_hover_crm(paste0(titulos[["y"]], ": %{y}<br>", titulos[["x"]], ": %{x}"), medida,
                                      "%{hovertext}"))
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

# Barras horizontales; las negativas van en grafito. `notas` es el detalle de cada una al pasar el cursor.
.ana_barras <- function(valores, etiqueta, formato = "entero", alto = NULL, notas = NULL) {
  validate(need(any(is.finite(valores)), "Sin registros para graficar."))
  notas <- if (!is.null(notas)) paste0("<br>", notas[is.finite(valores)])
  valores <- valores[is.finite(valores)]
  alto <- alto %||% max(180, 60 + 26 * length(valores))
  textos <- vapply(valores, .ana_texto, character(1), formato)
  extremos <- range(0, valores)
  aire <- max(0.1 * diff(extremos), 1e-9)
  nombres <- htmltools::htmlEscape(names(valores))
  p <- plotly::plot_ly(x = as.numeric(valores), y = nombres, type = "bar", orientation = "h", height = alto,
    marker = list(color = unname(ifelse(valores < 0, .ana_colores["grafito"], .ana_colores["rojo"]))),
    text = textos, textposition = "outside", cliponaxis = FALSE, customdata = as.list(paste0(textos, notas)),
    hovertemplate = .plotly_hover_crm("%{y}", etiqueta, "%{customdata}"))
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

# Cuatro cuadrantes con el promedio de cada eje. `nombres` los describe en este orden: arriba a la izquierda, arriba a
# la derecha, abajo a la izquierda y abajo a la derecha. `formatos` es el de los promedios de x y de y. `limites` deja
# espacio arriba y abajo para que los nombres no tapen los círculos.
.ana_cuadrantes <- function(x, y, nombres, formatos, limites = range(y[is.finite(y)])) {
  medio <- c(mean(x[is.finite(x)]), mean(y[is.finite(y)]))
  linea <- list(color = "#8A949E", width = 1, dash = "dash")
  nota <- function(texto, ...) {
    list(text = texto, showarrow = FALSE, bgcolor = "rgba(255,255,255,0.75)", font = list(size = 11, color = "#6B7280"),
         ...)
  }
  esquina <- function(i) {
    derecha <- i %in% c(2L, 4L)
    arriba <- i < 3L
    nota(paste0("<b>", nombres[i], "</b>"), xref = "paper", yref = "paper", x = as.numeric(derecha),
         y = as.numeric(arriba), xanchor = if (derecha) "right" else "left", yanchor = if (arriba) "top" else "bottom")
  }
  promedio <- function(i) paste("Promedio:", .ana_texto(medio[i], formatos[i]))
  list(shapes = list(list(type = "line", x0 = medio[1L], x1 = medio[1L], yref = "paper", y0 = 0, y1 = 1, line = linea),
                     list(type = "line", y0 = medio[2L], y1 = medio[2L], xref = "paper", x0 = 0, x1 = 1, line = linea)),
       annotations = c(lapply(1:4, esquina), list(
         nota(promedio(1L), x = medio[1L], yref = "paper", y = 1, xanchor = "center", yanchor = "bottom"),
         nota(promedio(2L), xref = "paper", x = 1, y = medio[2L], xanchor = "right", yanchor = "bottom"))),
       rango = limites + c(-0.18, 0.18) * max(diff(limites), abs(medio[2L]) / 10, 1e-6))
}

# Dispersión de clientes o grupos, con el tamaño según una medida, un color por grupo y sus `cuadrantes`.
.ana_dispersion <- function(d, x, y, tamano, grupo, colores, titulos, texto, cuadrantes, formas = NULL, notas = NULL,
                            alto = 340, ejes = list()) {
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
  .presupuesto_plot(p, utils::modifyList(list(hovermode = "closest", showlegend = length(colores) > 1L,
    shapes = c(formas, cuadrantes$shapes), annotations = c(notas, cuadrantes$annotations),
    margin = list(l = 70, r = 20, t = 30, b = 90),
    legend = list(orientation = "h", y = -95 / alto, traceorder = "normal", itemsizing = "constant"),
    xaxis = eje(titulos[[1L]]), yaxis = c(eje(titulos[[2L]]), list(range = cuadrantes$rango))), ejes))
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
