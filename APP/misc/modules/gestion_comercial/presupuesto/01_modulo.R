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
  sacos = c("Sacos contratados", "Presupuesto anual", "Cumplimiento anual", "Brecha anual", "Sacos requeridos al mes"),
  cop = c("MNFCC cerrado acumulado", "Presupuesto anual", "Cumplimiento anual", "Brecha anual",
          "MNFCC requerido al mes"),
  unitario = c("Sacos cerrados", "Tasa ponderada ($COP/USD)", "Presupuesto (US¢/lb)", "Margen cerrado (US¢/lb)"))

# Fondo de cada grupo de columnas y color de su encabezado: grises, rojo y negro corporativos.
.presupuesto_colores_tabla <- c(anterior = "#F1F3F5", sacos_mes = "#FDF1F0", sacos_acum = "#FAE3E1",
                                margen_mes = "#E9ECEF", margen_acum = "#DEE2E6", unitario = "#F8F9FA")
.presupuesto_colores_encabezado <- c(anterior = "#6C757D", sacos_mes = "#DA291C", sacos_acum = "#A71D13",
                                     margen_mes = "#212529", margen_acum = "#000000", unitario = "#495057")
.presupuesto_ayuda <- paste0(
  "<b>Activado:</b> cada operación cuenta en el mes en que se facturó. Solo suman los sacos con cierre financiero.",
  "<br><b>Desactivado:</b> cuenta en el último mes de embarque pactado. Suman todos los sacos contratados.",
  "<br><b>Implicación:</b> cambian los indicadores, las tablas y las gráficas de ambas pestañas. También cambia el ",
  "presupuesto mientras sea provisional. Con mes de factura, lo contratado sin cierre no aparece.")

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
                    racafeForms::racafeInputSwitch(ns("tabla_acumulados"), "Mostrar acumulados", value = FALSE),
                    "Presupuesto, ejecución y cumplimiento de cada mes frente al año anterior."),
    if (.disponible_api("racafeShiny", "racafeTableVancouver") && requireNamespace("gt", quietly = TRUE)) {
      gt::gt_output(ns("seguimiento"))
    } else uiOutput(ns("seguimiento")),
    .titulo_seccion("Gráficas mensuales",
                    racafeForms::racafeInputSwitch(ns("acumulado"), "Vista acumulada", value = TRUE),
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
    .titulo_seccion("Tablas por medida", descripcion = "Seleccione una fila para ver sus registros."),
    lapply(names(.presupuesto_medidas), function(clave) {
      tags$section(class = "mb-3",
                   div(class = "d-flex justify-content-between",
                       .subtitulo(.presupuesto_medidas[[clave]], tags$h3),
                       if (!.presupuesto_vancouver()) descarga(paste0("excel_", clave))),
                   tabla(clave),
                   if (!.presupuesto_vancouver()) uiOutput(ns(paste0("detalle_", clave))))
    }),
    .titulo_seccion("Comparación gráfica"),
    div(class = "col-12 col-md-4 px-0",
        racafeForms::racafeInputSelect(ns("medida_dimension"), "Medida", setNames(names(medidas), medidas),
                                       uppercase = FALSE, empty = FALSE)),
    fluidRow(column(6, .subtitulo("Cumplimiento del año y acumulado", tags$h3), grafica("cuadrantes", "290px")),
             column(6, .subtitulo("Ritmo actual y requerido", tags$h3), grafica("ritmo", "290px"))))
  # Página completa ----
  div(class = "crm-vista",
      div(class = "d-flex flex-wrap align-items-start justify-content-between",
          uiOutput(ns("titulo")),
          bs4Dash::popover(
            div(id = ns("ayuda_calendario"), class = "d-flex align-items-center ml-auto", `data-trigger` = "hover",
                `data-html` = "true",
                racafeForms::racafeInputSwitch(ns("fecha_factura"), "Usar mes de factura", value = TRUE),
                tags$span(class = "ml-2 text-muted", role = "img", icon("circle-info"),
                          `aria-label` = gsub("<[^>]+>", " ", .presupuesto_ayuda))),
            content = .presupuesto_ayuda, title = NULL, placement = "bottom")),
      uiOutput(ns("estado")),
      .titulo_seccion("Indicadores del año"),
      uiOutput(ns("kpis")),
      racafeForms::racafeTabs(id = ns("pestana"), engine = "bs4dash",
                              tabPanel("Seguimiento presupuestal", seguimiento),
                              tabPanel("Cumplimiento presupuestal por dimensión", dimension)),
      tags$details(class = "mt-3", tags$summary("Metodología"),
                   .nota_pie_crm(list(
                     paste("Por embarque, los sacos se cuentan en el último mes pactado.",
                           "Por factura, se cuentan los sacos con cierre financiero en el mes de facturación."),
                     "El margen corresponde a operaciones con cierre financiero.",
                     "Se muestran los doce meses del año y se comparan con los mismos meses del año anterior.",
                     paste("La meta anual de sacos y pesos se reparte en doce partes iguales.",
                           "Las metas de margen por libra y tasa de cambio se mantienen durante el año."),
                     paste("El ritmo de ejecución da más peso a los meses más recientes,",
                           "hasta un máximo de tres meses completos."),
                     paste("Los sacos requeridos al mes reparten lo que falta para cumplir la meta",
                           "entre los meses restantes."),
                     "El MNFCC requerido al mes tiene como mínimo la meta mensual.",
                     tags$span(tags$strong("Tasa ponderada ($COP/USD). "),
                               "Σ(sacos por cierre × tasa de factura del cierre) ÷ Σ(sacos por cierre)."),
                     tags$span(tags$strong("Margen en centavos de dólar por libra (US¢/lb). "),
                               "MNFCC en $COP ÷ [Σ(sacos por cierre) × tasa ponderada × 1,54322].",
                               "El factor 1,54322 equivale a las libras de un saco de 70 kg divididas entre 100."),
                     "Para ambos cálculos se incluyen los cierres con peso y tasa disponibles."))))
}

# Color del encabezado de un grupo de columnas, con texto blanco y una línea que lo separa del anterior.
.presupuesto_encabezado_grupo <- function(tabla, grupo, color) {
  gt::tab_style(tabla, list(gt::cell_fill(color = color), gt::cell_text(color = "#FFFFFF", weight = "bold"),
                            gt::cell_borders(sides = "left", color = "#FFFFFF", weight = gt::px(2))),
                gt::cells_column_spanners(spanners = tidyselect::all_of(grupo)))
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
                               level = nivel, id = grupo)
      tabla <- .presupuesto_encabezado_grupo(tabla, grupo, .presupuesto_colores_encabezado[[grupo]])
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
      lapply(columnas, function(j) tags$td(class = "text-right", style = paste0("background-color:", fondos[j]),
                                           .presupuesto_formato(d[[j]][i], tipos[j]))))))))
}

.presupuesto_grupos_dimension <- function(medida) {
  switch(medida, sacos = list("Sacos realizados" = 2L, "Presupuesto y cumplimiento" = 3:5, "Ritmo requerido" = 6L),
         cop = list("MNFCC cerrado" = 2L, "Presupuesto y cumplimiento" = 3:5, "Ritmo requerido" = 6L),
         unitario = list("Sacos y tasa" = 2:3, "Presupuesto y margen cerrado" = 4:5))
}
.presupuesto_colores_dimension <- c("#E9ECEF", "#FDF1F0", "#F1F3F5")
.presupuesto_encabezado_dimension <- c("#212529", "#DA291C", "#6C757D")

.presupuesto_tabla_dimension <- function(d, medida, ...) {
  tabla <- racafeShiny::racafeTableVancouver(d, header_color = "#6B7280", decimals = NULL,
                                             max_height = "400px", total_columns = FALSE, ...)
  grupos <- .presupuesto_grupos_dimension(medida)
  for (i in seq_along(grupos)) {
    columnas <- names(d)[grupos[[i]]]
    tabla <- gt::tab_spanner(tabla, names(grupos)[i], columns = tidyselect::all_of(columnas))
    tabla <- .presupuesto_encabezado_grupo(tabla, names(grupos)[i], .presupuesto_encabezado_dimension[i])
    tabla <- gt::tab_style(tabla, gt::cell_fill(color = .presupuesto_colores_dimension[i]),
                           gt::cells_body(columns = tidyselect::all_of(columnas)))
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
      nombres <- sub("anual", "del período", .presupuesto_columnas_dimension[[clave]])
      if (clave == "sacos" && por_factura()) nombres[1L] <- "Sacos facturados con cierre"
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
           pies = c("Año completo.",
                    paste0("En $COP. ", if (ultimo) paste("Cierres hasta", .presupuesto_meses[ultimo]) else
                      "Sin meses cerrados", ". Actualizado al ", fecha_financiera(), "."),
                    "Sacos faltantes para alcanzar el presupuesto, divididos entre los meses restantes.",
                    "En $COP. Nunca es menor que la meta mensual.",
                    "Margen de los cierres con peso y tasa disponibles."))
    })
    output$kpis <- renderUI({
      d <- indicadores()
      titulos <- c("Cumplimiento en sacos", "Cumplimiento en MNFCC",
                   "Sacos requeridos al mes", "MNFCC requerido al mes", "Margen US¢/lb")
      iconos <- c("boxes-stacked", "coins", "bullseye", "chart-line", "scale-balanced")
      div(class = "crm-pedido-kpis mb-2", lapply(seq_along(titulos), function(i) {
        .traza_caja(paste0("valor_presupuesto_", i), ns, titulos[i], iconos[i], d$valores[i], d$detalles[i],
                    d$pies[i])
      }))
    })
    if (.disponible_api("racafeModulos", "cajaValor_ui") && .disponible_api("racafeModulos", "cajaValor_server")) {
      for (i in seq_len(5L)) local({
        fila <- i
        racafeModulos::cajaValor_server(paste0("valor_presupuesto_", fila), reactive(indicadores()$valores[fila]),
                                        formato = NULL, formatear = function(valor) tags$span(valor))
      })
    }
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
            tipo <- if (grepl("^%|^Cumplimiento", campo)) "percent" else
              if (id_tabla == "cop" || campo == "MNFCC COP válido") "moneda_entera" else
                if (id_tabla == "unitario" && grepl("US¢|COP/USD", campo)) "moneda_unitaria" else "entero"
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
      output$cuadrantes <- plotly::renderPlotly(.presupuesto_cuadrantes(datos_dimension()$filas,
                                                                        input$medida_dimension %||% "sacos"))
      output$ritmo <- plotly::renderPlotly(.presupuesto_bullet(datos_dimension()$filas,
                                                               input$medida_dimension %||% "sacos"))
    }
    reactive(tail(seguimiento()$sa_pct, 1L))
  })
}
