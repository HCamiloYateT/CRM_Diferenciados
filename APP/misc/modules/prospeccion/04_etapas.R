# Prospección: indicadores, resumen por dimensión y análisis de conversión de cada etapa ----

# Datos ----

# Paso entre dos etapas: quién entró a la primera, quién llegó a la segunda o a una posterior y cuánto tardó.
.prosp_paso <- function(recorrido, eventos, desde, hacia, hoy = .HoyProductos()) {
  etapas <- c(.prosp_previas, "CLIENTE")
  siguientes <- lapply(recorrido[etapas[match(hacia, etapas):length(etapas)]], as.numeric)
  recorrido$fin <- do.call(pmin, c(unname(siguientes), na.rm = TRUE))
  recorrido$inicio <- as.numeric(recorrido[[desde]])
  # Quien llegó a la segunda etapa antes de pasar por la primera no hace este recorrido.
  d <- recorrido[!is.na(recorrido$inicio) & !(recorrido$fin < recorrido$inicio) %in% TRUE, , drop = FALSE]
  d$convertido <- !is.na(d$fin)
  d$dias <- d$fin - d$inicio
  d$tiempo <- ifelse(d$convertido, d$dias, as.numeric(hoy) - d$inicio)
  mes <- function(x) as.POSIXlt(as.Date(x, origin = "1970-01-01"))
  d$cohorte <- format(mes(d$inicio), "%Y-%m")
  d$mes <- 12L * (mes(d$fin)$year - mes(d$inicio)$year) + mes(d$fin)$mon - mes(d$inicio)$mon
  # Gestiones de quienes avanzaron, antes y después del cambio.
  gestiones <- eventos[eventos$tipo == "GESTION", , drop = FALSE]
  i <- match(gestiones$empresa_id, d$empresa_id)
  dia <- as.numeric(.prosp_dia(gestiones$fecha))
  contar <- function(filas) ifelse(d$convertido, tabulate(i[which(filas)], nrow(d)), NA_integer_)
  d$antes <- contar(dia >= d$inicio[i] & dia < d$fin[i])
  d$despues <- contar(dia >= d$fin[i])
  d
}

# Aplica la misma medida a cada grupo y al total, que queda en la última fila.
.prosp_agrupar <- function(d, grupo, medir) {
  grupo[is.na(grupo)] <- "Sin registrar"
  filas <- lapply(split(d, grupo), medir)
  filas <- do.call(rbind, c(unname(filas), list(medir(d))))
  cbind(Grupo = c(sort(unique(grupo)), "TOTAL"), filas)
}

.prosp_medir_paso <- function(convertidos) function(x) {
  n <- sum(x$convertido)
  data.frame(Base = nrow(x), Convertidos = n, Parte = .presupuesto_razon(n, convertidos),
             Tasa = .presupuesto_razon(n, nrow(x)), Dias = mean(x$dias, na.rm = TRUE),
             Antes = mean(x$antes, na.rm = TRUE), Despues = mean(x$despues, na.rm = TRUE))
}

# Resumen de quienes están hoy en la etapa.
.prosp_medir_etapa <- function(total) function(x) {
  previas <- vapply(c(.prosp_previas, "A_RECUPERAR"), function(etapa) sum(x$previa %in% etapa), integer(1))
  cbind(data.frame(Registros = nrow(x), Parte = .presupuesto_razon(nrow(x), total), Dias = mean(x$dias),
                   SinGestion = sum(x$dias >= .prosp_alertas[1L]), Potencial = sum(x$sacos, na.rm = TRUE),
                   SacosAnio = sum(x$sacos_anio, na.rm = TRUE), Historicos = sum(x$sacos_historicos, na.rm = TRUE),
                   Ultimo = mean(as.numeric(.HoyProductos() - x$ultimo), na.rm = TRUE)), as.list(previas))
}

# Clientes de hoy y conversión hasta cliente, desde contacto y desde lead.
.prosp_resumen_clientes <- function(d, contacto, lead, dimension) {
  valores <- list(d[[dimension]], contacto[[dimension]], lead[[dimension]])
  hoy <- .prosp_agrupar(d, valores[[1L]], function(x) data.frame(Clientes = nrow(x)))
  contacto <- .prosp_agrupar(contacto, valores[[2L]], .prosp_medir_paso(sum(contacto$convertido)))
  lead <- .prosp_agrupar(lead, valores[[3L]], .prosp_medir_paso(sum(lead$convertido)))
  grupos <- c(setdiff(sort(unique(c(hoy$Grupo, contacto$Grupo, lead$Grupo))), "TOTAL"), "TOTAL")
  salida <- data.frame(Grupo = grupos, Clientes = hoy$Clientes[match(grupos, hoy$Grupo)])
  salida$Clientes[is.na(salida$Clientes)] <- 0L
  i <- match(grupos, contacto$Grupo)
  salida[c("Base", "Convertidos", "Tasa", "Dias", "Antes", "Despues")] <-
    contacto[i, c("Base", "Convertidos", "Tasa", "Dias", "Antes", "Despues")]
  i <- match(grupos, lead$Grupo)
  salida[c("BaseLead", "TasaLead", "DiasLead")] <- lead[i, c("Base", "Tasa", "Dias")]
  salida
}

# Conversión acumulada de Kaplan-Meier: quienes no han avanzado cuentan hasta hoy, sin darlos por perdidos.
.prosp_curva <- function(d) {
  dias <- sort(unique(d$tiempo[d$convertido]))
  siguen <- vapply(dias, function(x) 1 - sum(d$convertido & d$tiempo == x) / sum(d$tiempo >= x), numeric(1))
  acumulada <- c(0, 1 - cumprod(siguen))
  data.frame(dias = c(0, dias, max(d$tiempo)), conversion = c(acumulada, utils::tail(acumulada, 1L)))
}

# Convertidos por mes de entrada y meses transcurridos; NA marca los meses que aún no llegan.
.prosp_matriz <- function(d, hoy = .HoyProductos()) {
  cohortes <- sort(unique(d$cohorte), decreasing = TRUE)
  meses <- seq(0L, max(0L, d$mes, na.rm = TRUE))
  conteo <- unclass(table(factor(d$cohorte, cohortes), factor(d$mes, meses)))
  edad <- 12L * (as.integer(format(hoy, "%Y")) - as.integer(substr(cohortes, 1L, 4L))) +
    as.integer(format(hoy, "%m")) - as.integer(substr(cohortes, 6L, 7L))
  conteo[outer(edad, meses, "<")] <- NA
  salida <- data.frame(Grupo = cohortes, Base = as.integer(table(factor(d$cohorte, cohortes))),
                       Convertidos = as.integer(rowSums(conteo, na.rm = TRUE)))
  salida[paste("Mes", meses)] <- as.data.frame(matrix(conteo, nrow = length(cohortes)))
  salida
}

# Componentes ----

.prosp_decimal <- function(x) {
  if (is.finite(x)) formatC(x, digits = 1L, format = "f", big.mark = ".", decimal.mark = ",") else "—"
}

# Con `texto`, la ayuda, los filtros propios, la búsqueda y la descarga quedan en una sola fila sobre la tabla.
.prosp_tabla_ui <- function(id, ..., texto = NULL, control = NULL) {
  descargable <- requireNamespace("writexl", quietly = TRUE)
  if (is.null(texto)) return(racafeModulos::TablaVancouverUI(id, descargable = descargable, ...))
  ns <- NS(id)
  sin_margen <- function(campo) tagAppendAttributes(campo, style = "margin-bottom:0;")
  tagList(
    div(class = "d-flex flex-wrap align-items-center justify-content-between", style = "gap:10px;",
        tags$small(class = "text-muted", texto),
        div(class = "d-flex flex-wrap align-items-center", style = "gap:10px;",
            if (!is.null(control)) div(style = "width:240px;", sin_margen(control)),
            div(style = "width:180px;", sin_margen(racafeForms::racafeInputText("buscar", NULL, ns = ns,
                                                                               placeholder = "Buscar..."))),
            if (descargable) racafeForms::racafeButtonDownload("descargar_excel", "Excel", ns = ns, size = "xs",
                                                               variant = "secondary"))),
    racafeModulos::TablaVancouverUI(id, searchable = FALSE, descargable = FALSE, ...))
}

# Tabla con la primera columna de grupos y la fila TOTAL resaltada; etiquetas define columnas y orden.
.prosp_tabla <- function(id, datos, etiquetas, ..., estilo = NULL) {
  formatos <- c(Parte = "percent", Tasa = "percent", TasaLead = "percent", TasaContacto = "percent",
                Dias = "decimal", DiasLead = "decimal",
                Ultimo = "decimal", Antes = "decimal", Despues = "decimal")
  especificar <- reactive({
    d <- datos()
    columnas <- setdiff(names(d), "Grupo")
    total <- function(valor, fila) if (d$Grupo[fila] == "TOTAL") list(fontWeight = "bold", background = "#F8F9FA")
    celda <- function(tipo) function(valor) {
      if (tipo == "decimal") .prosp_decimal(valor) else .presupuesto_formato(valor, tipo)
    }
    c(list(Grupo = list(style = total)), stats::setNames(lapply(columnas, function(columna) {
      tipo <- if (columna %in% names(formatos)) formatos[[columna]] else "entero"
      list(cell = celda(tipo), style = if (is.null(estilo)) total else estilo(d, columna))
    }), columnas))
  })
  .tabla_completa(id, datos, columnas = reactive(names(etiquetas())), id_col = "Grupo", col_labels = etiquetas,
                  col_specs = especificar, nombre_archivo = id, ...)
}

# Intensidad de cada celda frente al mes con más conversiones de su fila; gris si el mes aún no llega.
.prosp_estilo_matriz <- function(d, columna) {
  meses <- grep("^Mes ", names(d), value = TRUE)
  function(valor, fila) {
    if (!columna %in% meses) return(NULL)
    if (is.na(valor)) return(list(background = "#F3F4F6", color = "#CBD5E1"))
    maximo <- max(unlist(d[fila, meses]), na.rm = TRUE)
    if (maximo == 0) return(NULL)
    color <- grDevices::colorRamp(c("#FDF1F0", "#F0A9A3"))(valor / maximo)
    list(background = grDevices::rgb(color, maxColorValue = 255), color = "#212529")
  }
}

.prosp_caja <- function(ns, id, titulo, icono, nota, abrir = NULL) {
  div(class = "mb-3", racafeModulos::cajaValor_ui(ns(id), texto = titulo, icono = icono, footer = nota,
    compact = TRUE, mostrar_boton = !is.null(abrir), label_boton = NULL, tooltip = abrir, button_size = "icon",
    footer_position = "outside"))
}

.prosp_grafica_ui <- function(id, alto = 300) {
  div(class = "crm-plot-frame-compact", plotly::plotlyOutput(id, width = "100%", height = paste0(alto, "px")))
}

# Análisis de conversión ----

# Promedio, su intervalo de confianza del 95% (t de Student) y mediana. Sin intervalo si no hay variación que medir.
.prosp_referencias <- function(x) {
  n <- length(x)
  error <- if (n > 1L) stats::qt(0.975, n - 1L) * stats::sd(x) / sqrt(n) else NA_real_
  c(promedio = mean(x), inferior = max(0, mean(x) - error), superior = mean(x) + error, mediana = stats::median(x))
}

# Mismo margen en las dos gráficas de tiempos; el inferior alcanza para la leyenda y así plotly no lo cambia.
.prosp_margen_tiempos <- list(l = 20, r = 20, t = 24, b = 100)

# Colores de los grupos de la curva; del cuarto en adelante se repiten con línea punteada.
.prosp_colores_grupo <- c("#48515A", "#D8A145", "#2A8FC4")

.prosp_paso_texto <- function(desde, hacia) {
  etiqueta <- c(CONTACTO = "contacto", PROSPECTO = "prospecto", LEAD = "lead", CLIENTE = "cliente")
  paste(etiqueta[[desde]], "→", etiqueta[[hacia]])
}

# Ventana de análisis: filtros, tiempos, curva y cohortes de un paso entre etapas.
AnalisisConversionUI <- function(id, desde, hacia) {
  ns <- NS(id)
  inicio <- .etapas_crm[[desde]]
  fin <- if (hacia == "CLIENTE") "Cliente" else .etapas_crm[[hacia]]
  tagList(
    fluidRow(column(4, uiOutput(ns("filtro_origen"))), column(4, uiOutput(ns("filtro_responsable")))),
    .titulo_seccion("Indicadores"),
    fluidRow(
      column(4, .prosp_caja(ns, "analizados", "Registros analizados", "address-book",
                            paste0("Pasaron por la etapa ", inicio, ", sin importar su etapa actual."))),
      column(4, .prosp_caja(ns, "convertidos", "Convertidos", "circle-check",
                            paste(if (hacia == "CLIENTE") "Hicieron su primer pedido," else
                              paste("Llegaron a", fin, "o a una etapa posterior,"), "aunque después salieran."))),
      column(4, .prosp_caja(ns, "pendientes", "Sin convertir aún", "hourglass-half",
                            paste0("No han llegado a ", fin, "; incluye a los descartados.")))),
    fluidRow(
      column(6, .titulo_seccion("Tiempo hasta la conversión"), .prosp_grafica_ui(ns("rangos"))),
      column(6, .titulo_seccion("Distribución del tiempo de conversión", metodologia = list(
        .concepto("Curva", "Suaviza los días que tardó cada registro en avanzar para mostrar dónde se concentran",
                  "(densidad). Con muy pocos datos se muestran barras."),
        .concepto("Promedio", "Suma de los días ÷ número de conversiones."),
        .concepto("IC 95%", "Margen de error del promedio: se calcula con cuánto varían los días y con cuántas",
                  "conversiones hay (t de Student)."),
        .concepto("Mediana", "Los días ordenados de menor a mayor: el del medio.")),
        lectura = list(
          .concepto("Altura", "Donde la curva es más alta, más registros tardaron ese tiempo."),
          .concepto("Mediana", "La mitad avanzó en ese tiempo o menos. Si el promedio es mucho mayor, unos pocos casos",
                    "muy lentos lo están subiendo."),
          .concepto("IC 95%", "Entre esos dos valores está, muy probablemente, el promedio real. Una franja ancha",
                    "indica que hay pocos datos para confiar en él."),
          .concepto("Al pasar el cursor", "El valor del promedio, de la mediana y del rango sombreado."))),
        .prosp_grafica_ui(ns("tiempos")))),
    .titulo_seccion(paste("Conversión", .prosp_paso_texto(desde, hacia)), metodologia = list(
      .concepto("Conversión acumulada", "Cada día se calcula qué parte de los que seguían pendientes avanzó, y esos",
                "avances se acumulan (método de Kaplan-Meier)."),
      .concepto("Tiempo", "Días entre la entrada a la primera etapa y la llegada a la segunda o a una posterior."),
      .concepto("Sin convertir", "Cuentan hasta hoy, incluidos los descartados. No se dan por perdidos.")),
      lectura = list(
        .concepto("Pendiente", "Una curva que sube antes avanza más rápido."),
        .concepto("Altura", "40 % a los 30 días es el avance estimado del grupo, no el de cada empresa."),
        .concepto("Final de la curva", "Queda por encima de la tasa simple. Con pocos registros, un solo avance puede",
                  "llevarla a 100 %. Sirve para comparar, no para prometer fechas."),
        .concepto("Al pasar el cursor", "El grupo, el tiempo transcurrido y la parte que ya habría avanzado."))),
    fluidRow(
      column(4, .prosp_selector(ns, "desglose", "Desglosar por",
                                c("Solo total" = "total", .prosp_dimensiones, "Mes de entrada" = "cohorte"),
                                empty = FALSE)),
      column(4, .prosp_selector(ns, "unidad", "Unidad de tiempo",
                                c("Días" = "1", "Semanas" = "7", "Meses" = "30.4375"), empty = FALSE))),
    .prosp_grafica_ui(ns("curva"), .presupuesto_altura_grafica), uiOutput(ns("nota_curva")),
    .titulo_seccion(paste("Conversión por mes de entrada a", inicio)),
    .prosp_tabla_ui(ns("cohorte"), searchable = FALSE),
    .titulo_seccion("Meses hasta la conversión", descripcion = paste("Cuántos avanzaron según el mes en que",
      "entraron. En gris, los meses que todavía no llegan.")),
    div(style = "overflow-x:auto;", .prosp_tabla_ui(ns("matriz"), searchable = FALSE)))
}

# Servidor del análisis; `paso` es la salida reactiva de .prosp_paso().
AnalisisConversion <- function(id, paso, desde, hacia) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    color <- .presupuesto_colores_grafica[["real"]]
    inicio <- .etapas_crm[[desde]]
    fin <- if (hacia == "CLIENTE") "Cliente" else .etapas_crm[[hacia]]
    filtros <- c(origen = "Origen", responsable = "Responsable")
    for (nombre in names(filtros)) local({
      filtro <- nombre
      output[[paste0("filtro_", filtro)]] <- renderUI({
        .prosp_selector(ns, filtro, filtros[[filtro]], sort(unique(paso()[[.prosp_dimensiones[[filtros[[filtro]]]]]])),
                        multiple = TRUE, empty_label = "Todos")
      })
    })
    datos <- reactive({
      d <- paso()
      if (length(input$origen)) d <- d[d$origen %in% input$origen, , drop = FALSE]
      if (length(input$responsable)) d <- d[d$Responsable %in% input$responsable, , drop = FALSE]
      d
    })
    dias <- reactive({
      x <- datos()$dias
      x[!is.na(x)]
    })
    # Tiempos ----
    output$rangos <- plotly::renderPlotly({
      validate(need(length(dias()) > 0, "Sin conversiones para estos filtros."))
      rangos <- table(cut(dias(), c(-Inf, 7, 15, 30, 60, Inf),
                          c("0 a 7", "8 a 15", "16 a 30", "31 a 60", "Más de 60")))
      # Barras verticales con el mismo margen de la distribución: las dos gráficas comparten la línea base y los días.
      nombres <- names(rangos)
      p <- plotly::plot_ly(x = nombres, y = as.integer(rangos), type = "bar", height = 300,
        marker = list(color = color), text = as.integer(rangos), textposition = "outside", cliponaxis = FALSE,
        hovertemplate = .plotly_hover_crm("%{x} días", "Conversiones", "%{y}"))
      .presupuesto_plot(p, list(hovermode = "closest", bargap = 0.35, margin = .prosp_margen_tiempos,
        xaxis = list(title = list(text = "Días hasta avanzar", standoff = 14L), categoryorder = "array",
                     categoryarray = nombres),
        yaxis = list(title = "", showticklabels = FALSE, rangemode = "tozero")))
    })
    output$tiempos <- plotly::renderPlotly({
      x <- dias()
      validate(need(length(x) > 0, "Sin conversiones para estos filtros."))
      pocas <- length(unique(x)) < 3L
      p <- if (pocas) {
        conteo <- table(x)
        plotly::plot_ly(x = as.numeric(names(conteo)), y = as.integer(conteo), type = "bar", height = 300,
                        marker = list(color = color), showlegend = FALSE,
                        hovertemplate = .plotly_hover_crm("%{x} días", "Conversiones", "%{y}"))
      } else {
        densidad <- stats::density(x, from = 0)
        plotly::plot_ly(x = densidad$x, y = densidad$y, type = "scatter", mode = "lines", fill = "tozeroy",
                        height = 300, line = list(color = color), fillcolor = plotly::toRGB(color, 0.12),
                        showlegend = FALSE, hoverinfo = "skip")
      }
      # Referencias a toda la altura; la leyenda lleva el valor de cada una.
      ref <- .prosp_referencias(x)
      alto <- 1.05 * if (pocas) max(table(x)) else max(densidad$y)
      if (is.finite(ref[["superior"]]) && ref[["superior"]] > ref[["inferior"]]) {
        intervalo <- paste("IC 95%:", .prosp_decimal(ref[["inferior"]]), "a", .prosp_decimal(ref[["superior"]]))
        p <- plotly::add_trace(p, x = ref[c("inferior", "inferior", "superior", "superior")], y = c(0, alto, alto, 0),
          type = "scatter", mode = "lines", fill = "toself", fillcolor = "rgba(72,81,90,0.16)", line = list(width = 0),
          name = intervalo, text = intervalo, hoveron = "fills", hoverinfo = "text", inherit = FALSE)
      }
      linea <- function(p, valor, nombre, clave, trazo) {
        nombre <- paste0(nombre, ": ", .prosp_decimal(valor))
        plotly::add_trace(p, x = c(valor, valor), y = c(0, alto), type = "scatter", mode = "lines", name = nombre,
          line = list(color = .presupuesto_colores_grafica[[clave]], dash = trazo),
          hovertemplate = paste0(nombre, "<extra></extra>"), inherit = FALSE)
      }
      p <- linea(p, ref[["promedio"]], "Promedio", "meta", "solid")
      p <- linea(p, ref[["mediana"]], "Mediana", "ritmo", "dash")
      .presupuesto_plot(p, list(hovermode = "closest", showlegend = TRUE, margin = .prosp_margen_tiempos,
        legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.28),
        xaxis = list(title = list(text = "Días hasta avanzar", standoff = 14L), rangemode = "tozero"),
        yaxis = list(title = "", showticklabels = FALSE, rangemode = "tozero")))
    })
    # Curva ----
    grupos <- reactive({
      if (req(input$desglose) == "total") return(character())
      valores <- datos()[[input$desglose]]
      if (input$desglose == "cohorte") return(utils::tail(sort(unique(valores)), 6L))
      utils::head(names(sort(table(valores), decreasing = TRUE)), 6L)
    })
    output$curva <- plotly::renderPlotly({
      d <- datos()
      validate(need(nrow(d) > 0, "Sin registros para estos filtros."))
      escala <- as.numeric(req(input$unidad))
      p <- plotly::plot_ly(height = .presupuesto_altura_grafica)
      trazar <- function(p, filas, nombre, linea) {
        curva <- .prosp_curva(filas)
        plotly::add_trace(p, x = curva$dias / escala, y = curva$conversion, name = nombre, type = "scatter",
          mode = "lines", line = c(list(shape = "hv"), linea),
          text = paste0(nombre, " (", sum(filas$convertido), " de ", nrow(filas), ")"),
          hovertemplate = "<b>%{text}</b><br>Tiempo: %{x:.1f}<br>Conversión: %{y:.1%}<extra></extra>")
      }
      for (i in seq_along(grupos())) {
        filas <- d[which(d[[input$desglose]] == grupos()[i]), , drop = FALSE]
        p <- trazar(p, filas, grupos()[i], list(color = .prosp_colores_grupo[(i - 1L) %% 3L + 1L],
                                                dash = if (i > 3L) "dot" else "solid"))
      }
      p <- trazar(p, d, "Total", list(color = color, width = 3))
      unidad <- c("1" = "Días", "7" = "Semanas", "30.4375" = "Meses")[[input$unidad]]
      .presupuesto_plot(p, list(hovermode = "closest", showlegend = length(grupos()) > 0,
        margin = list(l = 60, b = 90), legend = list(orientation = "h", y = -0.22),
        xaxis = list(title = list(text = paste(unidad, "desde la entrada a", inicio), standoff = 14L),
                     rangemode = "tozero"),
        yaxis = list(title = list(text = "Conversión acumulada", standoff = 14L), range = c(0, 1.02),
                     tickformat = ".0%")))
    })
    output$nota_curva <- renderUI({
      if (length(grupos()) == 6L) {
        .nota_pie_crm(if (input$desglose == "cohorte") "Se muestran hasta seis meses, los más recientes." else
          "Se muestran hasta seis grupos, los de más registros.")
      }
    })
    conteos <- list(analizados = function(d) nrow(d), convertidos = function(d) sum(d$convertido),
                    pendientes = function(d) sum(!d$convertido))
    for (nombre in names(conteos)) local({
      contar <- conteos[[nombre]]
      racafeModulos::cajaValor_server(nombre, reactive(contar(datos())), formato = NULL, formatear = function(valor) {
        tags$span(.presupuesto_formato(valor, "entero"))
      })
    })
    # Cohortes ----
    .prosp_tabla("cohorte", reactive({
      d <- .prosp_agrupar(datos(), datos()$cohorte, .prosp_medir_paso(sum(datos()$convertido)))
      d[c(rev(seq_len(nrow(d) - 1L)), nrow(d)), , drop = FALSE]
    }),
      reactive(c(Grupo = "Mes de entrada", Base = inicio, Convertidos = fin, Tasa = "Tasa de conversión",
                 Dias = "Días, promedio", Antes = paste("Gestiones antes de", fin),
                 Despues = paste("Gestiones desde", fin))), searchable = FALSE)
    matriz <- reactive(.prosp_matriz(datos()))
    .prosp_tabla("matriz", matriz, reactive({
      meses <- grep("^Mes ", names(matriz()), value = TRUE)
      c(Grupo = "Mes de entrada", Base = inicio, Convertidos = fin, stats::setNames(meses, meses))
    }), searchable = FALSE, estilo = .prosp_estilo_matriz)
  })
}

# Creación de contactos ----

.CreacionContactosUI <- function(ns) {
  tagList(fluidRow(column(4, .prosp_selector(ns, "creacion_periodo", "Agrupar por", c("Mes" = "%Y-%m", "Año" = "%Y"),
                                             empty = FALSE)),
                   column(4, .prosp_selector(ns, "creacion_origen", "Origen", .prosp_origenes, multiple = TRUE,
                                             empty_label = "Todos"))),
          .prosp_grafica_ui(ns("creacion_serie")), .prosp_tabla_ui(ns("creacion_tabla"), searchable = FALSE))
}

# Vista de una etapa ----

# Indicadores de cada vista. `paso` abre el análisis de conversión y `creacion`, el de contactos creados.
.prosp_cajas <- function(vista) {
  caja <- function(titulo, icono, nota, paso = NULL) list(titulo = titulo, icono = icono, nota = nota, paso = paso)
  sin_gestion <- caja("Sin gestión", "clock", paste("Con", .prosp_alertas[1L], "días o más sin un registro nuevo."))
  tasa <- function(desde, hacia) {
    caja(paste("Tasa de conversión", .prosp_paso_texto(desde, hacia)), "arrow-trend-up",
         paste0(if (hacia == "CLIENTE") "Hicieron su primer pedido" else
                  paste("Llegaron a", .etapas_crm[[hacia]], "o a una etapa posterior"),
                ", sobre todos los que pasaron por ", .etapas_crm[[desde]], ", sin importar su etapa actual."),
         c(desde, hacia))
  }
  descartados <- function(etapa) {
    caja(paste("Descartados desde", tolower(.etapas_crm[[etapa]])), "ban", "Hoy siguen descartados.")
  }
  switch(vista,
    contactos = list(total = caja("Total de contactos", "address-book", "Están hoy en la etapa Contacto."),
      creacion = caja("Contactos creados por mes", "calendar-plus",
                      "Promedio desde el primer registro; incluye a los que ya avanzaron.", "creacion"),
      sin_gestion = sin_gestion),
    prospectos = list(total = caja("Total de prospectos", "handshake", "Están hoy en la etapa Prospecto."),
      contacto = tasa("CONTACTO", "PROSPECTO"), sin_gestion = sin_gestion),
    leads = list(total = caja("Total de leads", "user-plus", "Están hoy en la etapa Lead."),
      contacto = tasa("CONTACTO", "LEAD"), sin_gestion = sin_gestion),
    clientes = list(
      total = caja("Total de clientes", "users", "Compraron dentro de su ventana; incluye la carga inicial."),
      contacto = tasa("CONTACTO", "CLIENTE"), lead = tasa("LEAD", "CLIENTE")),
    clientes_recuperar = list(
      total = caja("Clientes por recuperar", "user-clock", "Superaron su ventana sin un pedido nuevo."),
      ultimo = caja("Días desde el último pedido", "calendar-day", "Promedio de los clientes por recuperar."),
      sin_gestion = sin_gestion),
    descartados = list(CONTACTO = descartados("CONTACTO"), PROSPECTO = descartados("PROSPECTO"),
                       LEAD = descartados("LEAD"), A_RECUPERAR = descartados("A_RECUPERAR")))
}

# Meses entre el primer registro y hoy, para que un mes sin contactos también cuente en el promedio.
.prosp_creacion_mensual <- function(fechas, hoy = .HoyProductos()) {
  if (!length(fechas)) return(NA_real_)
  meses <- function(x) 12 * as.integer(format(x, "%Y")) + as.integer(format(x, "%m"))
  length(fechas) / (meses(hoy) - meses(min(fechas)) + 1)
}

# Pestañas y columnas del resumen de cada vista.
.prosp_pestanas <- function(vista) {
  c(if (vista == "descartados") c("Motivo" = "motivo"),
    .prosp_dimensiones,
    if (vista == "clientes") c("Tipo de cliente" = "tipo"))
}

# Columnas del resumen, en orden, con su etiqueta.
.prosp_columnas_resumen <- function(vista) {
  alerta <- paste0(.prosp_alertas[1L], " días o más")
  switch(vista,
    contactos = c(Registros = "Contactos", Parte = "% del total", Dias = "Días sin gestión", SinGestion = alerta,
                  Potencial = "Sacos al año"),
    prospectos = c(Base = "Contactos", Convertidos = "Prospectos", Parte = "% del total", Tasa = "Conversión",
                   Dias = "Días", Antes = "Gest. previas", Despues = "Gest. después"),
    leads = c(Base = "Contactos", Convertidos = "Leads", Parte = "% del total", Tasa = "Conversión", Dias = "Días",
              Antes = "Gest. previas", Despues = "Gest. después"),
    clientes = c(Clientes = "Clientes hoy", Base = "Contactos", BaseLead = "Leads", Convertidos = "Convertidos",
                 Tasa = "Contacto → cliente", Dias = "Días", TasaLead = "Lead → cliente", DiasLead = "Días desde lead",
                 Antes = "Gest. previas", Despues = "Gest. después"),
    tipo = c(Registros = "Clientes", Parte = "% del total", Ultimo = "Días desde el último pedido",
             SacosAnio = "Sacos, 12 meses", Historicos = "Sacos históricos"),
    clientes_recuperar = c(Registros = "Clientes", Parte = "% del total", Ultimo = "Días desde el último pedido",
                           Historicos = "Sacos históricos", SinGestion = "Sin gestión"),
    descartados = c(Registros = "Total", Parte = "% del total", CONTACTO = "Contacto", PROSPECTO = "Prospecto",
                    LEAD = "Lead", A_RECUPERAR = "Por recuperar", Potencial = "Sacos al año"))
}

# Qué registros incluye el resumen de cada vista.
.prosp_nota_resumen <- function(vista) {
  hoy <- "Solo los que están hoy en la etapa."
  switch(vista, contactos = paste(hoy, "Días es un promedio y sacos, el potencial estimado."),
         prospectos = , leads = "Todos los que llegaron a la etapa o a una posterior, sin importar su etapa actual.",
         clientes = "«Clientes hoy» incluye la carga inicial; lo demás, solo a los registrados en prospección.",
         clientes_recuperar = paste(hoy, "Días es un promedio."),
         descartados = paste(hoy, "Se cuentan según la etapa en que estaban; sacos es el potencial estimado."))
}

# Cálculo de las columnas de conversión; las demás vistas solo cuentan y no lo necesitan.
.prosp_metodologia_resumen <- function(vista) {
  if (!vista %in% c("prospectos", "leads", "clientes")) return(NULL)
  fin <- switch(vista, prospectos = "prospecto", leads = "lead", clientes = "cliente")
  comunes <- list(
    .concepto("Gestiones previas", paste0("Promedio, por registro convertido, de las gestiones entre contacto y ", fin,
                                          ".")),
    .concepto("Gestiones después", paste0("Promedio, por registro convertido, de las gestiones desde que llegó a ", fin,
                                          ".")))
  if (vista == "clientes") {
    return(c(list(
      .concepto("Convertidos", "Registrados en prospección que hicieron su primer pedido, aunque hoy estén por",
                "recuperar o descartados."),
      .concepto("Contacto → cliente", "Convertidos ÷ registros que pasaron por Contacto."),
      .concepto("Días", "Promedio entre la entrada a Contacto y el primer pedido."),
      .concepto("Lead → cliente", "Leads con primer pedido ÷ registros que pasaron por Lead."),
      .concepto("Días desde lead", "Promedio entre la entrada a Lead y el primer pedido.")), comunes))
  }
  c(list(.concepto("Conversión", paste0("Registros que llegaron a ", fin, " o a una etapa posterior ÷ contactos.")),
         .concepto("% del total", "Convertidos de la fila ÷ total de convertidos."),
         .concepto("Días", paste0("Promedio entre la entrada a Contacto y la llegada a ", fin, "."))), comunes)
}

# Interfaz de una etapa, con la forma de CRM Nacional: indicadores y resumen en una fila y el detalle plegado.
ProspeccionEtapaUI <- function(id) {
  ns <- NS(id)
  titulo <- .vistas[[id]]$titulo
  cajas <- .prosp_cajas(id)
  pestanas <- .prosp_pestanas(id)
  div(class = "crm-vista", .prosp_encabezado(ns, titulo, nuevo = id == "contactos"),
      fluidRow(
        div(class = "col-12 col-lg-4", .plegable_crm(
          ns("indicadores"), paste("Indicadores de", tolower(titulo)), abierto = TRUE,
          lapply(names(cajas), function(clave) {
            caja <- cajas[[clave]]
            .prosp_caja(ns, paste0("caja_", clave), caja$titulo, caja$icono, caja$nota,
                        if (!is.null(caja$paso)) paste("Analizar", tolower(caja$titulo)))
          }))),
        div(class = "col-12 col-lg-8", .plegable_crm(
          ns("resumen"), "Resumen por dimensión", abierto = TRUE,
          div(class = "d-flex flex-wrap align-items-center mb-2", tags$small(class = "text-muted",
              .prosp_nota_resumen(id)), .ayudas_crm(.prosp_metodologia_resumen(id))),
          do.call(racafeForms::racafeTabs, c(lapply(names(pestanas), function(nombre) {
            tabPanel(nombre, div(class = "pt-2", .prosp_tabla_ui(ns(paste0("resumen_", pestanas[[nombre]])))))
          }), list(id = ns("dimension"), engine = "bs4dash")))))),
      .plegable_crm(ns("listado"), paste("Detalle de", tolower(titulo)), .prosp_tabla_ui(ns("detalle"),
        texto = paste("Haga clic en", if (id %in% c("clientes", "clientes_recuperar")) "el código" else "la empresa",
                      "para ver su historial o use su menú de acciones."),
        control = if ("sin_gestion" %in% names(cajas)) {
          .prosp_selector(ns, "dias", NULL, stats::setNames(c("0", .prosp_alertas),
            c("Días sin gestión: todos", paste("Sin gestión:", .prosp_alertas, "días o más"))), empty = FALSE)
        })))
}

# Servidor de una etapa.
ProspeccionEtapa <- function(id, prosp, acciones) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    cliente <- id %in% c("clientes", "clientes_recuperar")
    descartado <- id == "descartados"
    cajas <- .prosp_cajas(id)
    .prosp_fuente_server(input, output, session, prosp)
    # Datos ----
    actuales <- reactive({
      d <- prosp$base()
      d <- d[d$etapa %in% .prosp_vistas[[id]], , drop = FALSE]
      d$tipo <- ifelse(d$etapa == "CLIENTE_NUEVO", "Nuevo", "Activo")
      d[order(if (cliente) d$ultimo else d$ingreso, decreasing = TRUE), , drop = FALSE]
    })
    recorrido <- reactive(.prosp_recorrido(prosp$base(), prosp$eventos()))
    pasos <- lapply(Filter(function(caja) length(caja$paso) == 2L, cajas), function(caja) {
      reactive(.prosp_paso(recorrido(), prosp$eventos(), caja$paso[1L], caja$paso[2L]))
    })
    # Indicadores ----
    calcular <- function(clave) {
      d <- actuales()
      if (clave %in% names(pasos)) {
        paso <- pasos[[clave]]()
        return(.presupuesto_formato(.presupuesto_razon(sum(paso$convertido), nrow(paso)), "percent"))
      }
      if (clave == "creacion") {
        return(.prosp_decimal(.prosp_creacion_mensual(recorrido()$ingreso_registro)))
      }
      .presupuesto_formato(switch(clave, total = nrow(d), sin_gestion = sum(d$dias >= .prosp_alertas[1L]),
        ultimo = mean(as.numeric(.HoyProductos() - d$ultimo)), sum(d$previa %in% clave)), "entero")
    }
    for (nombre in names(cajas)) local({
      clave <- nombre
      caja <- cajas[[clave]]
      tarjeta <- racafeModulos::cajaValor_server(paste0("caja_", clave), reactive(calcular(clave)), formato = NULL,
                                                 formatear = function(valor) tags$span(valor))
      if (is.null(caja$paso)) return(NULL)
      analisis <- paste0("analisis_", clave)
      if (clave %in% names(pasos)) AnalisisConversion(analisis, pasos[[clave]], caja$paso[1L], caja$paso[2L])
      observeEvent(tarjeta$click_detalle(), {
        showModal(racafeForms::racafeModalDetail(title = caja$titulo, size = "ventana", easy_close = TRUE,
          if (clave == "creacion") .CreacionContactosUI(ns) else
            AnalisisConversionUI(ns(analisis), caja$paso[1L], caja$paso[2L])))
      }, ignoreInit = TRUE)
    })
    # Resumen por dimensión ----
    pestanas <- .prosp_pestanas(id)
    for (nombre in names(pestanas)) local({
      etiqueta <- nombre
      dimension <- pestanas[[nombre]]
      resumen <- reactive({
        d <- actuales()
        if (dimension == "tipo") return(.prosp_agrupar(d, d$tipo, .prosp_medir_etapa(nrow(d))))
        if (id == "clientes") return(.prosp_resumen_clientes(d, pasos$contacto(), pasos$lead(), dimension))
        if (length(pasos)) {
          paso <- pasos$contacto()
          return(.prosp_agrupar(paso, paso[[dimension]], .prosp_medir_paso(sum(paso$convertido))))
        }
        .prosp_agrupar(d, d[[dimension]], .prosp_medir_etapa(nrow(d)))
      })
      .prosp_tabla(paste0("resumen_", dimension), resumen,
                   reactive(c(Grupo = etiqueta, .prosp_columnas_resumen(if (dimension == "tipo") dimension else id))))
    })
    # Contactos creados ----
    if (id == "contactos") {
      creados <- reactive({
        d <- recorrido()
        if (length(input$creacion_origen)) d <- d[d$origen %in% input$creacion_origen, , drop = FALSE]
        periodo <- format(d$ingreso_registro, req(input$creacion_periodo))
        # Los meses sin contactos también aparecen en la serie.
        validate(need(nrow(d) > 0, "Sin contactos para estos filtros."))
        todos <- unique(format(seq(as.Date(format(min(d$ingreso_registro), "%Y-%m-01")), .HoyProductos(), "month"),
                               input$creacion_periodo))
        conteo <- table(factor(periodo, todos))
        data.frame(Grupo = todos, Registros = as.integer(conteo), Parte = as.numeric(conteo) / nrow(d))
      })
      output$creacion_serie <- plotly::renderPlotly({
        d <- creados()
        etiquetas <- .etiquetas_mes_crm(d$Grupo)
        p <- plotly::plot_ly(x = etiquetas, y = d$Registros, type = "scatter", mode = "lines+markers", height = 300,
          line = list(color = .presupuesto_colores_grafica[["real"]]),
          marker = list(color = .presupuesto_colores_grafica[["real"]], size = 9),
          hovertemplate = .plotly_hover_crm("%{x}", "Contactos", "%{y}"))
        .presupuesto_plot(p, list(hovermode = "closest",
          yaxis = list(title = "", rangemode = "tozero", tickformat = "d"),
          xaxis = list(title = "", type = "category", categoryorder = "array", categoryarray = etiquetas)))
      })
      .prosp_tabla("creacion_tabla", reactive({
        d <- creados()
        rbind(d[rev(seq_len(nrow(d))), ], data.frame(Grupo = "TOTAL", Registros = sum(d$Registros), Parte = 1))
      }), reactive(c(Grupo = "Período", Registros = "Contactos", Parte = "% del total")), searchable = FALSE)
    }
    # Detalle ----
    detalle <- reactive({
      d <- actuales()
      d$previa <- unname(.etapas_crm[d$previa])
      if (!is.null(input$dias)) d <- d[d$dias >= as.numeric(input$dias), , drop = FALSE]
      # Vacía para que la búsqueda no encuentre texto del menú, que se pinta aparte.
      d$Acciones <- rep("", nrow(d))
      d
    })
    menus <- reactive(.prosp_menus(actuales(), prosp$simulado(), ns))
    formato <- function(tipo) list(cell = function(valor) .presupuesto_formato(valor, tipo))
    fecha <- list(cell = function(valor) if (is.na(valor)) "—" else .formato_fecha_crm(valor))
    columnas <- if (cliente) {
      c("Acciones", "PerCod", "empresa", if (id == "clientes") "tipo", "pais", "iso2", "region", "comprador", "foco",
        "origen", "primer", "ultimo", "pedidos",
        "sacos_anio", "ciclo", "ventana", if (id == "clientes_recuperar") "dias", "Responsable")
    } else {
      c("Acciones", "empresa", "pais", "iso2", "region", "comprador", "foco", "origen",
        if (descartado) c("previa", "motivo"), "sacos",
        if (!descartado) "margen", "ingreso", if (!descartado) "dias", "Responsable")
    }
    tabla <- .tabla_completa("detalle", detalle, id_col = "empresa_id", modo_seleccion = "fila", nombre_archivo = id,
      columnas = columnas,
      col_labels = c(PerCod = "Código", empresa = "Empresa", tipo = "Tipo", pais = "País", iso2 = "ISO",
                     region = "Región", foco = "Foco",
                     comprador = "Tipo de comprador", origen = "Origen", previa = "Etapa previa", motivo = "Motivo",
                     sacos = "Sacos al año", margen = "Margen (US¢/lb)",
                     ingreso = if (descartado) "Fecha del descarte" else "En la etapa desde",
                     dias = "Días sin gestión", primer = "Primer pedido", ultimo = "Último pedido",
                     pedidos = "Pedidos", sacos_anio = "Sacos, 12 meses", ciclo = "Ciclo (días)",
                     ventana = "Ventana (días)"),
      col_specs = list(sacos = formato("entero"), margen = formato("unit"), ingreso = fecha, primer = fecha,
                       ultimo = fecha, pedidos = formato("entero"), sacos_anio = formato("entero"),
                       ciclo = formato("entero"), ventana = formato("entero"),
                       # El color va en la celda: el estilo por fila de gt es lento con todas las filas a la vista.
                       dias = list(cell = function(valor) {
                         if (valor < .prosp_alertas[2L]) return(.presupuesto_formato(valor, "entero"))
                         HTML(sprintf("<b style='color:%s'>%s</b>", .presupuesto_semaforo[["bajo"]],
                                      .presupuesto_formato(valor, "entero")))
                       }),
                       Acciones = list(align = "center", cell = function(valor, i) {
                         HTML(menus()[match(detalle()$empresa_id[i], actuales()$empresa_id)])
                       })))
    observeEvent(tabla$seleccion(), {
      codigo <- tabla$seleccion()$fila$empresa_id
      tabla$limpiar()
      acciones$abrir("ver", codigo)
    })
    observeEvent(input$AccionSeleccionada, acciones$abrir(input$AccionSeleccionada$accion,
                                                          input$AccionSeleccionada$codigo))
    observeEvent(input$nuevo, acciones$nuevo())
  })
}
