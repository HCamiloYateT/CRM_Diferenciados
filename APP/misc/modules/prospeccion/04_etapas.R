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

.prosp_plegable <- function(ns, id, titulo, ..., abierto = TRUE) {
  racafeShiny::racafeCollapsible(ns(id), titulo, open = abierto, ..., color = "#6C757D", class = "crm-seccion")
}

.prosp_tabla_ui <- function(id, ...) {
  racafeModulos::TablaVancouverUI(id, descargable = requireNamespace("writexl", quietly = TRUE), ...)
}

# Tabla con la primera columna de grupos y la fila TOTAL resaltada; etiquetas define columnas y orden.
.prosp_tabla <- function(id, datos, etiquetas, ..., estilo = NULL) {
  formatos <- c(Parte = "percent", Tasa = "percent", TasaLead = "percent", Dias = "decimal", DiasLead = "decimal",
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
  racafeModulos::TablaVancouverServer(id, datos, columnas = reactive(names(etiquetas())), id_col = "Grupo",
    col_labels = etiquetas, col_specs = especificar, page_size = 12, nombre_archivo = id,
    descargable = requireNamespace("writexl", quietly = TRUE), ...)
}

# Intensidad de cada celda frente al mes con más conversiones de su fila; gris si el mes aún no llega.
.prosp_estilo_matriz <- function(d, columna) {
  meses <- grep("^Mes ", names(d), value = TRUE)
  function(valor, fila) {
    if (!columna %in% meses) return(NULL)
    if (is.na(valor)) return(list(background = "#F3F4F6", color = "#CBD5E1"))
    maximo <- max(unlist(d[fila, meses]), na.rm = TRUE)
    if (maximo == 0) return(NULL)
    color <- grDevices::colorRamp(c("#F5EFE4", "#C8A77D"))(valor / maximo)
    list(background = grDevices::rgb(color, maxColorValue = 255), color = "#493C2D")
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
    fluidRow(
      column(6, .titulo_seccion("Tiempo hasta la conversión"), .prosp_grafica_ui(ns("rangos"))),
      column(6, .titulo_seccion("Distribución del tiempo de conversión"), .prosp_grafica_ui(ns("tiempos")),
             uiOutput(ns("nota_tiempos")))),
    .titulo_seccion(paste("Conversión", .prosp_paso_texto(desde, hacia))),
    .prosp_plegable(ns, "leer", "Cómo leer esta curva", abierto = FALSE, .nota_pie_crm(c(
      "Muestra qué porcentaje ya avanzó a medida que pasa el tiempo. Una curva que sube antes avanza más rápido.",
      "Por ejemplo, 40% a los 30 días es el avance estimado del grupo, no el de cada empresa.",
      "Quienes no han avanzado, incluidos los descartados, cuentan hasta hoy: no se dan por perdidos.",
      paste("Por eso termina por encima de la tasa simple, y con pocos registros un solo avance puede llevarla a 100%.",
            "Sirve para comparar, no para prometer fechas.")))),
    fluidRow(
      column(4, .prosp_selector(ns, "desglose", "Desglosar por",
                                c("Solo total" = "total", .prosp_dimensiones, "Mes de entrada" = "cohorte"),
                                empty = FALSE)),
      column(4, .prosp_selector(ns, "unidad", "Unidad de tiempo",
                                c("Días" = "1", "Semanas" = "7", "Meses" = "30.4375"), empty = FALSE))),
    fluidRow(
      column(9, .prosp_grafica_ui(ns("curva"), 420), uiOutput(ns("nota_curva"))),
      column(3, .prosp_caja(ns, "analizados", "Registros analizados", "address-book",
                            paste0("Pasaron por la etapa ", inicio, ", sin importar su etapa actual.")),
             .prosp_caja(ns, "convertidos", "Convertidos", "circle-check",
                         paste(if (hacia == "CLIENTE") "Hicieron su primer pedido," else
                           paste("Llegaron a", fin, "o a una etapa posterior,"), "aunque después salieran.")),
             .prosp_caja(ns, "pendientes", "Sin convertir aún", "hourglass-half",
                         paste0("No han llegado a ", fin, "; incluye a los descartados.")))),
    .prosp_plegable(ns, "cohortes", paste("Conversión por mes de entrada a", inicio),
      .prosp_tabla_ui(ns("cohorte"), searchable = FALSE),
      .titulo_seccion("Meses hasta la conversión", descripcion = paste("Cuántos avanzaron según el mes en que",
        "entraron. En gris, los meses que todavía no llegan.")),
      div(style = "overflow-x:auto;", .prosp_tabla_ui(ns("matriz"), searchable = FALSE))))
}

# Servidor del análisis; `paso` es la salida reactiva de .prosp_paso().
AnalisisConversion <- function(id, paso, desde, hacia) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    color <- .colores_etapa_crm[[if (hacia == "CLIENTE") "CLIENTE_ACTIVO" else hacia]]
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
                          c("0 a 7 días", "8 a 15 días", "16 a 30 días", "31 a 60 días", "Más de 60 días")))
      .prosp_barras(stats::setNames(as.integer(rangos), names(rangos)), color, "Conversiones")
    })
    output$tiempos <- plotly::renderPlotly({
      x <- dias()
      validate(need(length(x) > 0, "Sin conversiones para estos filtros."))
      p <- if (length(unique(x)) < 3L) {
        conteo <- table(x)
        plotly::plot_ly(x = as.numeric(names(conteo)), y = as.integer(conteo), type = "bar", height = 300,
                        marker = list(color = color),
                        hovertemplate = .plotly_hover_crm("%{x} días", "Conversiones", "%{y}"))
      } else {
        densidad <- stats::density(x, from = 0)
        plotly::plot_ly(x = densidad$x, y = densidad$y, type = "scatter", mode = "lines", fill = "tozeroy",
                        height = 300, line = list(color = color, width = 2),
                        fillcolor = plotly::toRGB(color, 0.18), hovertemplate = "%{x:.0f} días<extra></extra>")
      }
      .presupuesto_plot(p, list(hovermode = "closest", margin = list(l = 20, b = 45),
        xaxis = list(title = "Días hasta avanzar", rangemode = "tozero"),
        yaxis = list(title = "", showticklabels = FALSE, rangemode = "tozero")))
    })
    output$nota_tiempos <- renderUI({
      req(length(dias()) > 0)
      .nota_pie_crm(paste0(length(dias()), " conversiones. Promedio: ", .prosp_decimal(mean(dias())),
                           " días. Mediana: ", .prosp_decimal(stats::median(dias())), " días."))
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
      p <- plotly::plot_ly(height = 420)
      trazar <- function(p, filas, nombre, linea) {
        curva <- .prosp_curva(filas)
        plotly::add_trace(p, x = curva$dias / escala, y = curva$conversion, name = nombre, type = "scatter",
          mode = "lines", line = c(list(shape = "hv"), linea),
          text = paste0(nombre, " (", sum(filas$convertido), " de ", nrow(filas), ")"),
          hovertemplate = "<b>%{text}</b><br>Tiempo: %{x:.1f}<br>Conversión: %{y:.1%}<extra></extra>")
      }
      colores <- unname(.colores_etapa_crm[c("LEAD", "PROSPECTO", "CLIENTE_ACTIVO", "DESCARTADO", "A_RECUPERAR",
                                             "CLIENTE_NUEVO")])
      for (i in seq_along(grupos())) {
        filas <- d[which(d[[input$desglose]] == grupos()[i]), , drop = FALSE]
        p <- trazar(p, filas, grupos()[i], list(color = colores[i], width = 2))
      }
      p <- trazar(p, d, "Total", list(color = "#212529", width = 2.5, dash = "dot"))
      unidad <- c("1" = "Días", "7" = "Semanas", "30.4375" = "Meses")[[input$unidad]]
      .presupuesto_plot(p, list(hovermode = "closest", showlegend = length(grupos()) > 0,
        margin = list(l = 60, b = 90), legend = list(orientation = "h", y = -0.22),
        xaxis = list(title = paste(unidad, "desde la entrada a", inicio), rangemode = "tozero"),
        yaxis = list(title = "Conversión acumulada", range = c(0, 1.02), tickformat = ".0%")))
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
      tono <- c(analizados = "#404040", convertidos = "#198754", pendientes = "#C11007")[[nombre]]
      racafeModulos::cajaValor_server(nombre, reactive(contar(datos())), formato = NULL, formatear = function(valor) {
        tags$span(style = paste0("color:", tono, ";"), .presupuesto_formato(valor, "entero"))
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
    .prosp_dimensiones[c("Responsable", "Origen", "País", "Tipo de comprador")],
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

.prosp_nota_resumen <- function(vista) {
  historia <- "Incluye a todos los que llegaron a la etapa o a una posterior, sin importar su etapa actual."
  switch(vista,
         prospectos = , leads = c(historia, paste("Días desde contacto y gestiones antes y después del cambio:",
                                                  "promedios de quienes avanzaron.")),
         clientes = c(paste0("«Clientes hoy» incluye a los de origen «", .prosp_carga$origen, "», que no cuentan en ",
                             "la conversión porque ya compraban antes del registro."),
                      "Convertidos también cuenta a quienes compraron y hoy están por recuperar o descartados.",
                      "Días hasta el primer pedido y gestiones antes y después de él: promedios de los convertidos."),
         contactos = paste("Incluye solo a los que están hoy en la etapa. Días es un promedio y sacos, el",
                           "potencial estimado."),
         clientes_recuperar = "Incluye solo a los que están hoy en la etapa. Días es un promedio.",
         descartados = paste("Incluye solo a los que hoy están descartados, según la etapa en que estaban. Sacos es el",
                             "potencial estimado."))
}

# Interfaz de una etapa: indicadores, resumen por dimensión y detalle plegable.
ProspeccionEtapaUI <- function(id) {
  ns <- NS(id)
  titulo <- .vistas[[id]]$titulo
  cajas <- .prosp_cajas(id)
  pestanas <- .prosp_pestanas(id)
  div(class = "crm-vista", .prosp_encabezado(ns, titulo, nuevo = id == "contactos"),
      fluidRow(
        column(4, .prosp_plegable(ns, "indicadores", paste("Indicadores de", tolower(titulo)),
          lapply(names(cajas), function(clave) {
            caja <- cajas[[clave]]
            .prosp_caja(ns, paste0("caja_", clave), caja$titulo, caja$icono, caja$nota,
                        if (!is.null(caja$paso)) paste("Analizar", tolower(caja$titulo)))
          }))),
        column(8, .prosp_plegable(ns, "resumen", "Resumen por dimensión",
          do.call(bs4Dash::tabsetPanel, lapply(names(pestanas), function(nombre) {
            tabPanel(nombre, div(class = "pt-2", .prosp_tabla_ui(ns(paste0("resumen_", pestanas[[nombre]])))))
          })), .nota_pie_crm(.prosp_nota_resumen(id))))),
      .prosp_plegable(ns, "listado", paste("Detalle de", tolower(titulo)), abierto = FALSE,
        div(class = "d-flex flex-wrap align-items-end justify-content-between",
            tags$small(class = "text-muted", paste("Haga clic en", if (id %in% c("clientes", "clientes_recuperar"))
              "el código" else "la empresa", "para ver su historial y sus acciones.")),
            if ("sin_gestion" %in% names(cajas)) {
              .prosp_selector(ns, "dias", "Días sin gestión", stats::setNames(c("0", .prosp_alertas),
                c("Todos", paste(.prosp_alertas, "o más"))), empty = FALSE)
            }),
        .prosp_tabla_ui(ns("detalle"))))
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
          line = list(color = .colores_etapa_crm[["CONTACTO"]], width = 2),
          marker = list(color = .colores_etapa_crm[["CONTACTO"]], size = 8),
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
      if (is.null(input$dias)) d else d[d$dias >= as.numeric(input$dias), , drop = FALSE]
    })
    formato <- function(tipo) list(cell = function(valor) .presupuesto_formato(valor, tipo))
    fecha <- list(cell = function(valor) if (is.na(valor)) "—" else .formato_fecha_crm(valor))
    columnas <- if (cliente) {
      c("PerCod", "empresa", if (id == "clientes") "tipo", "pais", "origen", "primer", "ultimo", "pedidos",
        "sacos_anio", "ciclo", "ventana", if (id == "clientes_recuperar") "dias", "Responsable")
    } else {
      c("empresa", "pais", "comprador", "origen", if (descartado) c("previa", "motivo"), "sacos",
        if (!descartado) "margen", "ingreso", if (!descartado) "dias", "Responsable")
    }
    tabla <- racafeModulos::TablaVancouverServer("detalle", detalle, id_col = "empresa_id", modo_seleccion = "fila",
      descargable = requireNamespace("writexl", quietly = TRUE), nombre_archivo = id, columnas = columnas,
      col_labels = c(PerCod = "Código", empresa = "Empresa", tipo = "Tipo", pais = "País",
                     comprador = "Tipo de comprador", origen = "Origen", previa = "Etapa previa", motivo = "Motivo",
                     sacos = "Sacos al año", margen = "Margen (US¢/lb)",
                     ingreso = if (descartado) "Fecha del descarte" else "En la etapa desde",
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
