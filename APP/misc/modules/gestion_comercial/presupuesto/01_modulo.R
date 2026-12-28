# Tablero de ejecución presupuestal ----

.presupuesto_dimensiones <- c("Producto", "Cliente", "Asesor", "Segmento", "País", "Marca",
                              "Nombre comercial", "Preparación", "Sucursal")
.presupuesto_altura_grafica <- 400L
.presupuesto_medidas <- c(sacos = "Sacos de 70 kg", cop = "$MNFCC ($COP)", unitario = "$MN en US¢/lb")
.presupuesto_etiquetas <- c("Mes", "Sacos de 70 kg", "Sacos acumulados", "MNFCC cerrado", "MNFCC acumulado",
                            "Margen cerrado (US¢/lb)", "Presupuesto", "Contratado", "Cumplimiento",
                            "Presupuesto acum.", "Contratado acum.", "Cumplimiento acum.",
                            "Presupuesto", "MNFCC cerrado", "Cumplimiento",
                            "Presupuesto acum.", "MNFCC cerrado acum.", "Cumplimiento acum.",
                            "Tasa ponderada ($COP/USD)", "Presupuesto", "Margen cerrado", "Cumplimiento")
.presupuesto_columnas_dimension <- list(
  sacos = c("Sacos contratados", "Participación", "Presupuesto", "Cumplimiento", "Brecha", "Sacos al mes"),
  cop = c("MNFCC", "Presupuesto", "Cumplimiento", "Brecha", "MNFCC al mes"),
  unitario = c("Sacos cerrados", "Tasa ponderada ($COP/USD)", "Presupuesto (US¢/lb)", "Margen (US¢/lb)"))

# Fondo de cada grupo de columnas. Los acumulados usan un tono más intenso del mismo color.
.presupuesto_colores_tabla <- c(anterior = "#F1F3F5", sacos_mes = "#FBDDDA", sacos_acum = "#F5BDB8",
                                margen_mes = "#D3D8DD", margen_acum = "#B9C0C7", unitario = "#F6EAD2")
.presupuesto_grupos_tabla <- c(anterior = "Año anterior", sacos_mes = "Sacos del mes",
                               sacos_acum = "Sacos acumulados", margen_mes = "MNFCC del mes",
                               margen_acum = "MNFCC acumulado", unitario = "Margen US¢/lb")

# Semáforo del cumplimiento y color de las cifras negativas. Usa los mismos límites que la gráfica de ritmo.
.presupuesto_semaforo <- c(alto = "#146C2E", medio = "#7A4B00", bajo = "#B3180D")
.presupuesto_color_cumplimiento <- function(x) {
  x <- round(x, 3)
  unname(.presupuesto_semaforo[ifelse(x >= 1, "alto", ifelse(x >= 0.7, "medio", "bajo"))])
}
.presupuesto_color_cifra <- function(x, tipo) {
  if (tipo == "percent") return(.presupuesto_color_cumplimiento(x))
  if (!tipo %in% c("currency", "moneda_unitaria", "moneda_entera")) return(rep(NA_character_, length(x)))
  ifelse(x < 0, .presupuesto_semaforo[["bajo"]], NA_character_)
}

# Aplica a una tabla gt el color de cada cifra de una columna.
.presupuesto_colorear <- function(tabla, valores, columna, tipo) {
  colores <- .presupuesto_color_cifra(valores, tipo)
  for (color in unique(stats::na.omit(colores))) {
    tabla <- gt::tab_style(tabla, gt::cell_text(color = color, weight = "bold"),
                           gt::cells_body(columns = tidyselect::all_of(columna), rows = which(colores == color)))
  }
  tabla
}

# Convenciones del semáforo, comunes a las dos pestañas.
.presupuesto_convencion_cumplimiento <- function() {
  .nota_pie_crm(c("100 % o más", "Entre 70 % y 99,9 %", "Menos de 70 % y cifras negativas"), title = "Cumplimiento",
                variant = "footnote", inline = TRUE, swatches = unname(.presupuesto_semaforo))
}

.presupuesto_ayuda <- paste0(
  "<b>Activado:</b> cada operación cuenta en el mes en que se facturó. Solo suman los sacos con cierre financiero.",
  "<br><b>Desactivado:</b> cuenta en el último mes de embarque pactado. Suman todos los sacos contratados.",
  "<br><b>Implicación:</b> cambian los indicadores, las tablas y las gráficas de ambas pestañas. También cambia el ",
  "presupuesto mientras sea provisional. Con mes de factura, lo contratado sin cierre no aparece.")

# Metodología de cada sección, visible desde el icono que acompaña al título.
.presupuesto_metodologia <- function(seccion) {
  item <- function(nombre, ...) tags$span(tags$strong(paste0(nombre, ". ")), ...)
  margen <- item("Margen US¢/lb", "MNFCC en $COP ÷ (sacos × tasa ponderada × 1,54322).",
                 "El factor 1,54322 son las libras de un saco de 70 kg divididas entre 100.")
  tasa <- item("Tasa ponderada ($COP/USD)", "Σ(sacos de cada cierre × tasa de su factura) ÷ Σ(sacos).",
               "Los cierres con más sacos pesan más. Solo incluye cierres con peso y tasa.")
  requeridos <- item("Requerido al mes", "(presupuesto del año − ejecutado) ÷ meses restantes. Es 0 si ya se cumplió.",
                     "En MNFCC nunca es menor que el presupuesto del año ÷ 12.")
  provisional <- item("Presupuesto provisional", "Mientras no haya uno oficial se toma la misma ejecución del año.",
                      "Por eso el cumplimiento anual da 100 %.")
  switch(seccion,
         indicadores = list(item("Cumplimiento en sacos", "Sacos ejecutados ÷ presupuesto de sacos del año."),
                            item("Cumplimiento en MNFCC", "MNFCC de los cierres ÷ presupuesto de MNFCC del año."),
                            requeridos, margen, tasa, provisional),
         tabla = list(item("Sacos", "Por factura, los sacos con cierre financiero en el mes de facturación.",
                           "Por embarque, los sacos contratados en el último mes pactado."),
                      item("Presupuesto del mes", "Presupuesto del año ÷ 12 en sacos y MNFCC.",
                           "El de margen US¢/lb es igual todos los meses."),
                      item("Cumplimiento", "Ejecución ÷ presupuesto del mismo período."),
                      tasa, margen,
                      item("Total anual", "La tasa y el margen se recalculan con todo el año, sin promediar meses.")),
         dimension = list(item("Participación", "Sacos de cada fila ÷ total de sacos."),
                          item("Cumplimiento", "Ejecución ÷ presupuesto del período."),
                          item("Brecha", "Ejecución − presupuesto."), requeridos, tasa, margen, provisional),
         graficas = list(item("Cumplimiento acumulado", "Ejecutado hasta el mes de corte ÷ presupuesto de esos meses."),
                         item("Cumplimiento del período", "Ejecutado ÷ presupuesto de todo el año."),
                         item("Ritmo actual", "Promedio mensual de los últimos tres meses completos.",
                              "El más reciente pesa más."),
                         requeridos,
                         item("Franjas del ritmo", "Hasta 70 %, 100 % y 125 % del ritmo requerido.",
                              "Si no falta nada por ejecutar, usan el presupuesto mensual.")))
}

.presupuesto_vancouver <- function() {
  .disponible_api("racafeModulos", "TablaVancouverUI") && .disponible_api("racafeModulos", "TablaVancouverServer")
}

# Texto de una cifra según su tipo: número, porcentaje, moneda o valor unitario.
.presupuesto_formato <- function(x, tipo = "number") {
  if (!length(x) || !is.finite(x)) return("—")
  decimales <- switch(tipo, unit = 2L, entero = 0L, moneda_unitaria = 2L, moneda_entera = 0L)
  # Sumar cero evita mostrar "-0" cuando la diferencia es solo de redondeo.
  if (length(decimales)) x <- round(x, decimales) + 0
  if (tipo %in% c("unit", "entero")) tipo <- "number"
  if (tipo %in% c("moneda_unitaria", "moneda_entera")) tipo <- "currency"
  if (.disponible_api("racafeShiny", "racafeDetailValue")) {
    return(racafeShiny::racafeDetailValue(x, tipo, digits = decimales))
  }
  if (length(decimales)) {
    return(paste0(if (tipo == "currency") "$", formatC(x, digits = decimales, format = "f",
                                                       big.mark = ".", decimal.mark = ",")))
  }
  if (tipo == "percent") return(paste0(.formato_cantidad(round(100 * x, 1)), "%"))
  paste0(if (tipo == "currency") "$", .formato_cantidad(round(x, 2)))
}

# Interfaz del tablero presupuestal: indicadores, tabla mensual, gráficas y dimensiones.
.PresupuestoCeroUI <- function(id) {
  ns <- NS(id)
  grafica <- function(id, altura) {
    if (requireNamespace("plotly", quietly = TRUE)) plotly::plotlyOutput(ns(id), width = "100%", height = altura)
  }
  tabla <- function(clave) if (.presupuesto_vancouver()) {
    racafeModulos::TablaVancouverUI(ns(clave), descargable = requireNamespace("writexl", quietly = TRUE))
  } else div(style = "max-height:400px;overflow:auto;", .tabla_ui(ns(clave)))
  descarga <- function(clave) {
    if (requireNamespace("writexl", quietly = TRUE)) {
      racafeForms::racafeButtonDownload(ns(clave), "Excel", size = "xs")
    }
  }
  medidas <- c(.presupuesto_medidas[1:2], margen = "Margen US¢/lb del período")
  # Pestaña de seguimiento mensual ----
  seguimiento <- tagList(
    .titulo_seccion("Tabla mensual",
                    .interruptor_titulo(ns("tabla_acumulados"), "Mostrar acumulados", FALSE),
                    "Presupuesto, ejecución y cumplimiento de cada mes frente al año anterior.",
                    .presupuesto_metodologia("tabla")),
    if (.disponible_api("racafeShiny", "racafeTableVancouver") && requireNamespace("gt", quietly = TRUE)) {
      gt::gt_output(ns("seguimiento"))
    } else uiOutput(ns("seguimiento")),
    uiOutput(ns("convenciones")),
    .titulo_seccion("Gráficas mensuales",
                    .interruptor_titulo(ns("acumulado"), "Vista acumulada", TRUE),
                    "Ejecución frente al presupuesto. El margen en US¢/lb siempre se muestra por mes."),
    fluidRow(lapply(names(.presupuesto_medidas), function(clave) {
      altura <- paste0(.presupuesto_altura_grafica, "px")
      div(class = "col-12 col-md-4", .subtitulo(.presupuesto_medidas[[clave]], tags$h3),
          div(style = paste0("height:", altura, ";overflow:hidden;"), grafica(clave, altura)),
          if (clave == "cop") uiOutput(ns("leyenda_graficas")))
    })))
  # Pestaña de cumplimiento por dimensión ----
  dimension <- tagList(
    div(class = "col-12 col-md-4 px-0 mt-3",
        racafeForms::racafeInputSelect(ns("dimension"), "Dimensión", .presupuesto_dimensiones, selected = "Producto",
                                       uppercase = FALSE, empty = FALSE)),
    .titulo_seccion("Tablas por medida", descripcion = "Haga clic en un nombre para ver sus registros.",
                    metodologia = .presupuesto_metodologia("dimension")),
    lapply(names(.presupuesto_medidas), function(clave) {
      tags$section(class = "mb-3",
                   div(class = "d-flex justify-content-between",
                       .subtitulo(.presupuesto_medidas[[clave]], tags$h3),
                       if (!.presupuesto_vancouver()) descarga(paste0("excel_", clave))),
                   div(class = "row",
                       div(class = "col-12 col-xl-8", tabla(clave)),
                       div(class = "col-12 col-xl-4",
                           div(style = "height:300px;overflow:hidden;", grafica(paste0("arbol_", clave), "300px")))),
                   if (!.presupuesto_vancouver()) uiOutput(ns(paste0("detalle_", clave))))
    }),
    .presupuesto_convencion_cumplimiento(),
    .nota_pie_crm(paste("En los mapas, el área indica el tamaño y el tono más oscuro, el valor más alto.",
                        "El rojo indica un valor negativo. En margen, el área son los sacos."), variant = "footnote"),
    .titulo_seccion("Comparación gráfica", metodologia = .presupuesto_metodologia("graficas")),
    div(class = "col-12 col-md-4 px-0",
        racafeForms::racafeInputSelect(ns("medida_dimension"), "Medida", setNames(names(medidas), medidas),
                                       uppercase = FALSE, empty = FALSE)),
    fluidRow(column(6, .subtitulo("Cumplimiento del año y acumulado", tags$h3), grafica("cuadrantes", "290px")),
             column(6, .subtitulo("Ritmo actual y requerido", tags$h3), grafica("ritmo", "290px"))))
  # Página completa ----
  div(class = "crm-vista",
      div(class = "d-flex flex-wrap align-items-start justify-content-between",
          uiOutput(ns("titulo")),
          div(class = "d-flex align-items-center ml-auto",
              .interruptor_titulo(ns("fecha_factura"), "Usar mes de factura", TRUE),
              .ayuda_crm(HTML(.presupuesto_ayuda), label = "Qué cambia al usar el mes de factura", align = "left"))),
      uiOutput(ns("estado")),
      .titulo_seccion("Indicadores del año", metodologia = .presupuesto_metodologia("indicadores")),
      uiOutput(ns("kpis")),
      racafeForms::racafeTabs(id = ns("pestana"), engine = "bs4dash",
                              tabPanel("Seguimiento presupuestal", seguimiento),
                              tabPanel("Cumplimiento presupuestal por dimensión", dimension)))
}

# Tabla mensual con el año anterior, la meta, la ejecución y el cumplimiento.
.presupuesto_tabla_principal <- function(d, anio, acumulados = FALSE, por_factura = FALSE) {
  etiquetas <- setNames(.presupuesto_etiquetas, names(d))
  if (por_factura) etiquetas[c("s_real", "sa_real")] <- c("Facturado", "Facturado acum.")
  grupos <- list(anterior = names(d)[2:6], sacos_mes = names(d)[7:9], sacos_acum = names(d)[10:12],
                 margen_mes = names(d)[13:15], margen_acum = names(d)[16:18], unitario = names(d)[19:22])
  if (!acumulados) {
    grupos$anterior <- setdiff(grupos$anterior, c("ant_sa", "ant_ma"))
    grupos[c("sacos_acum", "margen_acum")] <- NULL
  }
  columnas <- unlist(grupos, use.names = FALSE)
  d <- d[c("Mes", columnas)]
  titulos <- c(anterior = as.character(anio - 1L), sacos_mes = "Sacos de 70 kg · Mes",
               sacos_acum = "Sacos de 70 kg · Acumulado", margen_mes = "$MNFCC ($COP) · Mes",
               margen_acum = "$MNFCC ($COP) · Acumulado", unitario = "$MN en US¢/lb")
  colores <- .presupuesto_colores_tabla
  tipos <- setNames(rep("number", ncol(d)), names(d))
  tipos[grepl("_pct$", names(d))] <- "percent"
  tipos[intersect(c("ant_m", "ant_ma", "m_meta", "m_real", "ma_meta", "ma_real"), names(d))] <- "currency"
  tipos[intersect(c("ant_s", "ant_sa", "s_meta", "s_real", "sa_meta", "sa_real"), names(d))] <- "entero"
  tipos[c("ant_u", "u_trm", "u_meta", "u_real")] <- "moneda_unitaria"
  if (.disponible_api("racafeShiny", "racafeTableVancouver") && requireNamespace("gt", quietly = TRUE)) {
    tabla <- racafeShiny::racafeTableVancouver(d, header_color = "#6B7280", font_size = 11, row_padding = 4,
      align = c("left", rep("right", length(columnas))), min_width = if (acumulados) "1550px" else "1050px",
      total_columns = FALSE, total_label = tail(d$Mes, 1L))
    tabla <- gt::cols_label(tabla, .list = as.list(etiquetas[names(d)]))
    for (grupo in names(grupos)) {
      nivel <- if (grupo == "anterior") 2L else 1L
      tabla <- gt::tab_spanner(tabla, titulos[[grupo]], columns = tidyselect::all_of(grupos[[grupo]]),
                               level = nivel)
      tabla <- gt::tab_style(tabla, gt::cell_fill(color = colores[[grupo]]),
                             gt::cells_body(columns = tidyselect::all_of(grupos[[grupo]])))
    }
    tabla <- gt::tab_spanner(tabla, as.character(anio),
                             columns = tidyselect::all_of(setdiff(columnas, grupos$anterior)), level = 2L)
    tabla <- gt::fmt_percent(tabla, columns = tidyselect::all_of(names(tipos)[tipos == "percent"]),
                             decimals = 1L, locale = "es-CO")
    tabla <- gt::fmt_currency(tabla, columns = tidyselect::all_of(names(tipos)[tipos == "currency"]),
                              currency = "COP", decimals = 0L, locale = "es-CO")
    tabla <- gt::fmt_number(tabla, columns = tidyselect::all_of(names(tipos)[tipos == "entero"]),
                            decimals = 0L, locale = "es-CO")
    tabla <- gt::fmt_currency(tabla, columns = tidyselect::all_of(names(tipos)[tipos == "moneda_unitaria"]),
                              currency = "COP", decimals = 2L, locale = "es-CO")
    for (columna in columnas) tabla <- .presupuesto_colorear(tabla, d[[columna]], columna, tipos[[columna]])
    return(gt::sub_missing(tabla, missing_text = "—"))
  }
  fondos <- setNames(rep(colores[names(grupos)], lengths(grupos)), columnas)
  div(class = "table-responsive", tags$table(class = "table table-sm",
    tags$thead(tags$tr(tags$th(rowspan = 3L, "Mes"),
                       tags$th(rowspan = 2L, colspan = length(grupos$anterior), anio - 1L),
                       tags$th(colspan = length(columnas) - length(grupos$anterior), anio)),
               tags$tr(lapply(names(grupos)[-1L], function(g) tags$th(colspan = length(grupos[[g]]), titulos[[g]]))),
               tags$tr(lapply(etiquetas[columnas], tags$th))),
    tags$tbody(lapply(seq_len(nrow(d)), function(i) tags$tr(
      class = if (i == nrow(d)) "font-weight-bold", tags$th(d$Mes[i]),
      lapply(columnas, function(j) {
        color <- .presupuesto_color_cifra(d[[j]][i], tipos[[j]])
        tags$td(class = "text-right",
                style = paste0("background-color:", fondos[j], if (!is.na(color)) paste0(";color:", color)),
                .presupuesto_formato(d[[j]][i], tipos[j]))
      }))))))
}

.presupuesto_grupos_dimension <- function(medida) {
  switch(medida,
         sacos = list("Sacos realizados" = 2:3, "Presupuesto y cumplimiento" = 4:6, "Ritmo requerido" = 7L),
         cop = list("MNFCC cerrado" = 2L, "Presupuesto y cumplimiento" = 3:5, "Ritmo requerido" = 6L),
         unitario = list("Sacos y tasa" = 2:3, "Presupuesto y margen cerrado" = 4:5))
}

# Tipo de cifra de una columna de las tablas por dimensión.
.presupuesto_tipo_columna <- function(campo, medida) {
  if (grepl("^Cumplimiento|^Participación", campo)) return("percent")
  if (medida == "cop") return("moneda_entera")
  if (medida == "unitario" && grepl("US¢|COP/USD", campo)) return("moneda_unitaria")
  "entero"
}

# Tabla por dimensión con grupos de columnas, semáforo de cumplimiento y negativos en rojo.
.presupuesto_tabla_dimension <- function(d, medida, ...) {
  tabla <- racafeShiny::racafeTableVancouver(d, header_color = "#6B7280", decimals = NULL,
                                             max_height = "400px", total_columns = FALSE, ...)
  grupos <- .presupuesto_grupos_dimension(medida)
  for (i in seq_along(grupos)) {
    tabla <- gt::tab_spanner(tabla, names(grupos)[i], columns = tidyselect::all_of(names(d)[grupos[[i]]]))
  }
  for (campo in setdiff(names(d)[-1L], "Participación")) {
    tabla <- .presupuesto_colorear(tabla, d[[campo]], campo, .presupuesto_tipo_columna(campo, medida))
  }
  tabla
}

# Datos compartidos por tablas, métricas, gráficos y descargas ----

.PresupuestoCeroServer <- function(id, publicaciones, filtros) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    corte <- reactive({
      d <- .dp_fecha(as.character(publicaciones()$operacional$manifiesto$procedencia$corte))
      if (length(d) && !is.na(d[1L])) min(d[1L], .HoyProductos()) else .HoyProductos()
    })
    output$estado <- renderUI({
      fuentes <- c("pedidos", "lineas_pedido")
      estados <- vapply(fuentes, function(fuente) .estado_fuente(publicaciones(), fuente), character(1))
      if (any(!estados %in% c("Disponible", "Sin información"))) {
        .nota("Los datos de pedidos todavía no están disponibles.", "muted")
      } else if (!nrow(anual()$c)) {
        .nota(if (por_factura()) "Sin facturas con cierre para el año vigente." else
          "Sin contratos vigentes para el año vigente.", "muted")
      }
    })
    por_factura <- reactive(isTRUE(input$fecha_factura %||% TRUE))
    meses <- seq_along(.presupuesto_meses)
    output$titulo <- renderUI({
      calendario <- if (por_factura()) "Por mes de factura" else "Por mes de embarque pactado"
      tipo <- if (is.null(oficial())) "Presupuesto provisional, calculado con la ejecución" else "Presupuesto oficial"
      div(h1(class = "mb-0", paste("Ejecución presupuestal", anio())),
          tags$small(class = "text-muted", paste(calendario, tipo, sep = " · ")))
    })
    lotes <- reactive(.tabla_fuente(publicaciones(), "lotes"))
    base <- reactive({
      pub <- publicaciones()
      seleccion <- filtros()
      seleccion$embarque <- NULL
      seleccion$periodo <- NULL
      operativo <- .filtrar_operacional(pub, seleccion)
      operativo$destino_filtrado <- length(seleccion$destino) > 0L
      contratos <- .presupuesto_contratos(operativo, corte(), pub$operacional$tablas)
      req(!is.null(contratos))
      original <- .tabla_fuente(pub, "lineas_pedido")
      margenes <- .margenes_filtrados(pub, operativo$pedidos)
      facturas <- .tabla_fuente(pub, "facturas_exterior_lotes")
      financiero <- .presupuesto_pyg(margenes, contratos, original, facturas, lotes(), corte())
      contratos$Sucursal <- rep(NA_character_, nrow(contratos))
      if (nrow(lotes() %||% data.frame())) {
        llave <- .prod_id(lotes()$pedido_id, lotes()$PdcLin)
        nombres <- .prod_coalesce(.prod_texto(lotes(), "sucursal_nombre"), .prod_texto(lotes(), "sucursal"))
        distintos <- lapply(split(nombres, llave), function(x) unique(stats::na.omit(x)))
        unicos <- vapply(distintos, function(x) if (length(x) == 1L) x else NA_character_, character(1))
        contratos$Sucursal <- unname(unicos[contratos$llave])
      }
      list(contratos = contratos, financiero = financiero)
    })
    anio <- reactive(as.integer(format(.HoyProductos(), "%Y")))
    restantes <- reactive(sum(sprintf("%04d-%02d", anio(), meses) > format(corte(), "%Y-%m")))
    anual <- reactive({
      d <- if (por_factura()) .presupuesto_por_factura(base()) else base()
      recortar <- function(x, a) x[which(substr(x$mes, 1L, 4L) == as.character(a)), , drop = FALSE]
      list(c = recortar(d$contratos, anio()), f = recortar(d$financiero, anio()),
           c_anterior = recortar(d$contratos, anio() - 1L), f_anterior = recortar(d$financiero, anio() - 1L))
    })
    oficial <- reactive({
      d <- .tabla_fuente(publicaciones(), "presupuesto")
      campos <- c("anio", "PerCod", "sacos", "MNFCC", "mcff", "trm")
      if (!all(campos %in% names(d))) return(NULL)
      d <- d[which(d$anio == anio()), , drop = FALSE]
      if (!nrow(d)) return(NULL)
      numericos <- campos[3:6]
      d[numericos] <- lapply(numericos, function(campo) .presupuesto_numero(d, campo))
      if (anyDuplicated(d$PerCod) || anyNA(d$PerCod) || any(!nzchar(d$PerCod))) return(d[FALSE, , drop = FALSE])
      ids <- .tabla_fuente(publicaciones(), "clientes")$PerCod
      d[d$PerCod %in% ids, , drop = FALSE]
    })
    metas <- function(dimension = NULL, grupo = NULL) {
      d <- oficial()
      if (is.null(d)) return(NULL)
      sel <- filtros()
      restringido <- any(lengths(sel[c("estado", "destino", "creador")]))
      if (restringido || (!is.null(dimension) && !dimension %in% c("Cliente", "Segmento", "Asesor"))) {
        return(d[FALSE, , drop = FALSE])
      }
      clientes <- .filtrar_operacional(publicaciones(), list(percod = sel$percod %||% "",
                                                             cliente = sel$cliente, pais = sel$pais))$clientes
      if (!is.null(dimension)) {
        clasificacion <- if (dimension == "Cliente") .cliente_etiqueta(clientes$PerCod, clientes$PerRazSoc) else
          .presupuesto_texto(clientes, dimension)
        if (!is.null(grupo)) clientes <- clientes[which(clasificacion == grupo), , drop = FALSE]
      }
      d[d$PerCod %in% clientes$PerCod, , drop = FALSE]
    }
    series <- reactive({
      d <- anual()
      list(actual = .presupuesto_serie(d$c, d$f, metas(), meses, por_factura()),
           anterior = .presupuesto_serie(d$c_anterior, d$f_anterior, meses = meses, por_factura = por_factura()))
    })
    seguimiento <- reactive(.presupuesto_tablero(series()$actual, series()$anterior))
    datos_dimension <- reactive({
      d <- anual()
      campo <- input$dimension %||% "Producto"
      req(campo %in% .presupuesto_dimensiones)
      claves <- as.character(d$c[[campo]])
      if (campo == "Producto") claves <- .presupuesto_grupos_producto(d$c)
      claves[is.na(claves) | !nzchar(claves)] <- if (campo == "Sucursal") "SIN ASIGNACIÓN" else "SIN CLASIFICAR"
      grupos <- split(seq_len(nrow(d$c)), claves)
      if (campo %in% c("Cliente", "Segmento", "Asesor") && nrow(metas() %||% data.frame())) {
        clientes <- .filtrar_operacional(publicaciones(), list(percod = ""))$clientes
        clientes <- clientes[clientes$PerCod %in% metas()$PerCod, , drop = FALSE]
        grupos_meta <- if (campo == "Cliente") .cliente_etiqueta(clientes$PerCod, clientes$PerRazSoc) else
          .presupuesto_texto(clientes, campo)
        nuevos <- setdiff(unique(stats::na.omit(grupos_meta)), names(grupos))
        grupos[nuevos] <- rep(list(integer()), length(nuevos))
      }
      grupos <- c(grupos[order(names(grupos))], list("TOTAL" = seq_len(nrow(d$c))))
      filas <- lapply(seq_along(grupos), function(i) {
        c <- d$c[grupos[[i]], , drop = FALSE]
        f <- d$f[which(d$f$llave %in% c$llave), , drop = FALSE]
        meta <- if (i == length(grupos)) metas() else metas(campo, names(grupos)[i])
        .presupuesto_fila_dimension(c, f, corte(), restantes(), meta, meses, por_factura())
      })
      list(filas = stats::setNames(filas, names(grupos)), grupos = grupos)
    })
    tabla_dimension <- function(clave) {
      filas <- datos_dimension()$filas
      datos <- lapply(filas, function(fila) switch(clave, sacos = fila$sacos[1:5],
                                                   cop = fila$cop[1:5], unitario = fila$unitario))
      d <- as.data.frame(do.call(rbind, datos))
      if (clave == "sacos") {
        d <- data.frame(d[1L], participacion = .presupuesto_razon(d[[1L]], d[[1L]][nrow(d)]), d[-1L])
      }
      nombres <- .presupuesto_columnas_dimension[[clave]]
      if (clave == "sacos" && por_factura()) nombres[1L] <- "Sacos facturados"
      names(d) <- nombres
      d <- data.frame(Dimensión = names(filas), d, row.names = NULL, check.names = FALSE)
      valor <- if (clave == "unitario") d[[5L]] else d[[2L]]
      filas <- seq_len(nrow(d) - 1L)
      d[c(filas[order(valor[filas], decreasing = TRUE, na.last = TRUE)], nrow(d)), , drop = FALSE]
    }

    fecha_financiera <- reactive({
      d <- base()$financiero
      fechas <- d$corte_archivo
      if (any(!is.na(fechas))) return(.formato_fecha_crm(max(fechas, na.rm = TRUE)))
      if (nrow(d %||% data.frame())) return(paste(.formato_fecha_crm(corte()), "(fecha de actualización)"))
      "Sin cierre disponible"
    })
    contexto <- reactive({
      d <- anual()
      meta <- series()$actual$meta
      tipo <- if (is.null(oficial())) "PRESUPUESTO PROVISIONAL · BASE EJECUCIÓN" else "PRESUPUESTO OFICIAL"
      ctx <- c(Fuente = tipo, `Corte comercial y base` = .formato_fecha_crm(corte()),
               `Corte financiero` = fecha_financiera(),
               Calendario = if (por_factura()) "Factura" else "Embarque",
               Meses = paste(.presupuesto_meses[meses], collapse = ", "),
               `TRM presupuestada ($COP/USD)` = .presupuesto_formato(meta["trm"]))
      filas <- base()$financiero
      sin_fecha <- sum(is.na(base()$contratos$mes))
      sin_peso <- sum(!is.finite(d$c$sacos))
      sin_atribuir <- is.na(filas$mes)
      if (por_factura() && !is.null(filas)) {
        meses_factura <- format(.dp_fecha(as.character(filas$fecha)), "%Y-%m")
        sin_atribuir <- meses_factura %in% sprintf("%04d-%02d", anio(), meses) &
          !filas$llave %in% base()$contratos$llave
      }
      c(ctx, `Líneas sin mes contractual` = sin_fecha, `Registros del período sin peso` = sin_peso,
        `Registros PyG sin atribuir` = sum(sin_atribuir),
        `MNFCC sin atribuir ($COP)` = .presupuesto_formato(.presupuesto_suma(filas$MNFCC[sin_atribuir]),
                                                           "currency"))
    })
    indicadores <- reactive({
      d <- seguimiento()
      a <- tail(d, 1L)
      cierres <- which(is.finite(head(d$m_real, -1L)))
      ultimo <- if (length(cierres)) meses[tail(cierres, 1L)] else 0L
      ratio <- function(x, y, tipo) paste(.presupuesto_formato(x, tipo), "/", .presupuesto_formato(y, tipo))
      ritmo <- function(real, meta, tipo) {
        valor <- .presupuesto_ritmo(real, meta, restantes())
        if (is.finite(real) && is.finite(meta) && real < meta && restantes() == 0) return("NO APLICA")
        .presupuesto_formato(valor, tipo)
      }
      list(valores = c(.presupuesto_formato(a$sa_pct, "percent"), .presupuesto_formato(a$ma_pct, "percent"),
                       ritmo(a$s_real, a$s_meta, "number"),
                       .presupuesto_formato(.presupuesto_ritmo_minimo(a$m_real, a$m_meta, restantes()),
                                            "moneda_entera"),
                       .presupuesto_formato(a$u_real, "unit")),
           detalles = c(paste(ratio(a$sa_real, a$sa_meta, "entero"), "sacos"),
                        ratio(a$ma_real, a$ma_meta, "moneda_entera"),
                        paste(restantes(), "meses restantes"),
                        paste("Mínimo mensual", .presupuesto_formato(a$m_meta / 12, "moneda_entera")),
                        paste("Meta", .presupuesto_formato(a$u_meta, "unit"))),
           pies = list(paste(if (por_factura()) "Facturado" else "Contratado", "/ presupuesto del año"),
                       c("Cerrado / presupuesto del año, en $COP",
                         if (ultimo) paste("Cierres hasta", .presupuesto_meses[ultimo]) else "Sin meses cerrados",
                         if (ultimo) paste("Actualizado al", sub(" [(].*", "", fecha_financiera()))),
                       "Faltante ÷ meses restantes",
                       c("Faltante ÷ meses restantes, en $COP", "Nunca menor que el mínimo mensual"),
                       "Ponderado por sacos y tasa"),
           colores = c(.presupuesto_color_cumplimiento(c(a$sa_pct, a$ma_pct)), NA, NA,
                       .presupuesto_color_cifra(a$u_real, "moneda_unitaria")))
    })
    output$kpis <- renderUI({
      d <- indicadores()
      titulos <- c("Cumplimiento en sacos", "Cumplimiento en MNFCC",
                   "Sacos requeridos al mes", "MNFCC requerido al mes", "Margen US¢/lb")
      iconos <- c("boxes-stacked", "coins", "bullseye", "chart-line", "scale-balanced")
      div(class = "crm-pedido-kpis mb-2", lapply(seq_along(titulos), function(i) {
        .traza_caja(paste0("valor_presupuesto_", i), ns, titulos[i], iconos[i], d$valores[i], d$detalles[i],
                    tagList(lapply(d$pies[[i]], div)))
      }))
    })
    if (.disponible_api("racafeModulos", "cajaValor_ui") && .disponible_api("racafeModulos", "cajaValor_server")) {
      for (i in seq_len(5L)) local({
        fila <- i
        racafeModulos::cajaValor_server(paste0("valor_presupuesto_", fila), reactive(indicadores()$valores[fila]),
                                        formato = NULL, formatear = function(valor) {
                                          color <- indicadores()$colores[fila]
                                          tags$span(style = if (!is.na(color)) paste0("color:", color), valor)
                                        })
      })
    }
    output$convenciones <- renderUI({
      grupos <- .presupuesto_grupos_tabla
      if (!isTRUE(input$tabla_acumulados)) grupos <- grupos[!grepl("_acum$", names(grupos))]
      tagList(.nota_pie_crm(unname(grupos), title = "Columnas", variant = "footnote", inline = TRUE,
                            swatches = unname(.presupuesto_colores_tabla[names(grupos)])),
              .presupuesto_convencion_cumplimiento())
    })
    tabla_visible <- reactive({
      .presupuesto_tabla_principal(seguimiento(), anio(), isTRUE(input$tabla_acumulados), por_factura())
    })
    if (.disponible_api("racafeShiny", "racafeTableVancouver") && requireNamespace("gt", quietly = TRUE)) {
      output$seguimiento <- gt::render_gt(tabla_visible())
    } else output$seguimiento <- renderUI(tabla_visible())

    escribir <- function(clave, contenido) {
      if (requireNamespace("writexl", quietly = TRUE)) output[[clave]] <- downloadHandler(
        filename = function() paste0("presupuesto-", anio(), "-", clave, ".xlsx"),
        content = function(path) {
          ctx <- contexto()
          notas <- data.frame(Atributo = names(ctx), Valor = unname(ctx))
          writexl::write_xlsx(c(contenido(), list(Fuente_y_corte = notas)), path)
        })
    }
    detalle <- function(clave, dimension) {
      d <- anual()
      indices <- datos_dimension()$grupos[[dimension]]
      c <- d$c[indices, , drop = FALSE]
      f <- d$f[which(d$f$llave %in% c$llave), , drop = FALSE]
      if (clave == "sacos" && !por_factura()) {
        cierres <- base()$financiero
        margen <- rep(NA_real_, nrow(c))
        fechas <- list()
        if (nrow(cierres %||% data.frame())) {
          margen <- .dp_agregar(cierres$llave, cierres$MNFCC, c$llave)
          fechas <- split(.dp_fecha(as.character(cierres$fecha)), cierres$llave)
        }
        facturacion <- vapply(c$llave, function(llave) .traza_fechas(fechas[[llave]]), character(1))
        sacos <- c$sacos
      } else {
        if (is.null(f) || !nrow(f)) return(data.frame())
        if (clave == "unitario") f <- f[.presupuesto_convertible(f), , drop = FALSE]
        c <- c[match(f$llave, c$llave), , drop = FALSE]
        facturacion <- .formato_fecha_crm(.dp_fecha(as.character(f$fecha)))
        margen <- f$MNFCC
        sacos <- f$sacos_cierre
      }
      embarque <- .prod_coalesce(.formato_fecha_crm(c$fecha_pactada),
                                 .formato_fecha_crm(c$mes_embarque, mes = TRUE))
      data.frame(Pedido = c$pedido, Referencia = c$referencia,
                 `Fecha de creación` = .formato_fecha_crm(c$creacion), `Fecha de embarque` = embarque,
                 `Fecha de facturación` = facturacion, `Margen ($COP)` = margen, Sacos = sacos, check.names = FALSE)
    }
    abrir_detalle <- function(clave, grupo) {
      d <- detalle(clave, grupo)
      titulo <- paste(.presupuesto_medidas[[clave]], grupo, sep = " · ")
      if (!nrow(d)) {
        showModal(racafeForms::racafeModalDetail(title = titulo, easy_close = TRUE,
                                                 .nota("Sin registros para esta selección.", "muted")))
        return(invisible(NULL))
      }
      id_descarga <- paste0("registros_", clave)
      escribir(id_descarga, function() list(Registros = d))
      visible <- d
      visible[["Margen ($COP)"]] <- vapply(d[["Margen ($COP)"]], .presupuesto_formato,
                                           character(1), "moneda_unitaria")
      visible$Sacos <- vapply(d$Sacos, .presupuesto_formato, character(1), "unit")
      showModal(racafeForms::racafeModalDetail(title = titulo, size = "subventana3", easy_close = TRUE,
        div(class = "d-flex justify-content-end", if (requireNamespace("writexl", quietly = TRUE)) {
          racafeForms::racafeButtonDownload(ns(id_descarga), "Excel", size = "xs")
        }),
        div(style = "max-height:600px;overflow:auto;", .traza_vancouver_completa(visible))))
    }
    for (clave in names(.presupuesto_medidas)) local({
      id_tabla <- clave
      datos <- reactive(tabla_dimension(id_tabla))
      if (!.presupuesto_vancouver()) {
        escribir(paste0("excel_", id_tabla), function() list(Cumplimiento = datos()))
      }
      if (.presupuesto_vancouver()) {
        especificacion <- reactive({
          etiquetas <- names(datos())[-1L]
          stats::setNames(lapply(etiquetas, function(campo) {
            tipo <- .presupuesto_tipo_columna(campo, id_tabla)
            list(cell = function(valor) .presupuesto_formato(valor, tipo))
          }), etiquetas)
        })
        modulo <- racafeModulos::TablaVancouverServer(id_tabla, datos, id_col = "Dimensión",
          modo_seleccion = "fila", page_size = .Machine$integer.max, col_specs = especificacion,
          descargable = requireNamespace("writexl", quietly = TRUE),
          nombre_archivo = reactive(paste("presupuesto", id_tabla, if (por_factura()) "factura" else "embarque",
                                          anio(), sep = "-")),
          tabla_fn = function(d, ...) .presupuesto_tabla_dimension(d, id_tabla, ...))
        observeEvent(modulo$seleccion(), {
          abrir_detalle(id_tabla, modulo$seleccion()$fila[["Dimensión"]])
          modulo$limpiar()
        })
      } else {
        .tabla_server(id_tabla, datos, output)
        grupo <- paste0("grupo_", id_tabla)
        boton <- paste0("abrir_", id_tabla)
        output[[paste0("detalle_", id_tabla)]] <- renderUI(
          div(class = "crm-controles-registro",
              racafeForms::racafeInputSelect(ns(grupo), "Dimensión para consultar", datos()$Dimensión),
              actionButton(ns(boton), "Ver registros")))
        observeEvent(input[[boton]], abrir_detalle(id_tabla, input[[grupo]]))
      }
    })

    if (requireNamespace("plotly", quietly = TRUE)) {
      output$leyenda_graficas <- renderUI({
        acum <- isTRUE(input$acumulado %||% TRUE)
        d <- head(seguimiento(), -1L)
        con_ritmo <- acum && (any(is.finite(.presupuesto_ritmo_pendiente(d, "sacos"))) ||
                              any(is.finite(.presupuesto_ritmo_pendiente(d, "cop"))))
        item <- function(clave, texto, tipo) {
          color <- .presupuesto_colores_grafica[[clave]]
          tags$span(class = "mx-1 text-nowrap",
                    tags$span(class = "d-inline-block align-middle mr-1", `aria-hidden` = "true",
                              style = paste("width:22px;border-top:", tipo, color, ";")), texto)
        }
        div(class = "text-center small",
            item("meta", "Presupuesto", "2px dashed"), item("real", "Real", "2px solid"),
            if (con_ritmo) item("ritmo", "Ritmo requerido", "2px dotted"))
      })
      for (clave in names(.presupuesto_medidas)) local({
        medida <- clave
        output[[medida]] <- plotly::renderPlotly({
          d <- head(seguimiento(), -1L)
          acum <- isTRUE(input$acumulado %||% TRUE) && medida != "unitario"
          prefijo <- switch(medida, sacos = if (acum) "sa" else "s", cop = if (acum) "ma" else "m",
                            unitario = "u")
          .presupuesto_grafica(d, prefijo, medida, acum, series()$actual$mes)
        })
      })
      for (clave in names(.presupuesto_medidas)) local({
        medida <- clave
        output[[paste0("arbol_", medida)]] <- plotly::renderPlotly({
          .presupuesto_arbol(datos_dimension()$filas, medida)
        })
      })
      output$cuadrantes <- plotly::renderPlotly(.presupuesto_cuadrantes(datos_dimension()$filas,
                                                                        input$medida_dimension %||% "sacos"))
      output$ritmo <- plotly::renderPlotly(.presupuesto_bullet(datos_dimension()$filas,
                                                               input$medida_dimension %||% "sacos"))
    }
    reactive(tail(seguimiento()$sa_pct, 1L))
  })
}
