# Tablero de ejecución presupuestal ----

.presupuesto_dimensiones <- c("Producto", "Cliente", "Asesor", "Segmento", "País", "Puerto", "Marca",
                              "Nombre comercial", "Preparación", "Sucursal")
.presupuesto_medidas <- c(sacos = "Sacos de 70 kg", cop = "$MNFCC (COP)", unitario = "$MN en US¢/lb")
.presupuesto_etiquetas <- c("Mes", "Sacos", "Sacos acum.", "MNFCC", "MNFCC acum.",
  rep(c("Presupuesto", "Ejecución", "Cumplimiento"), 4),
  "Sacos con cierre válidos", "Tasa factura pond.", "Presupuesto", "Ejecución", "Cumplimiento")
.presupuesto_columnas_dimension <- list(
  sacos = c("Eje. mes", "Ppto. mes", "% mes", "Eje. acum.", "Ppto. acum.", "% acum.", "Brecha acum.",
            "Ppto. anual", "Contratado anual", "% anual", "Brecha anual", "Meta mens."),
  cop = c("Eje. mes", "Ppto. mes", "% mes", "Eje. acum.", "Ppto. acum.", "% acum.", "Brecha acum.",
          "Ppto. anual", "Reconocido anual", "% anual", "Meta mens.", "Cobertura financiera"),
  unitario = c("Sacos contratados", "Sacos cerrados", "Cobertura financiera", "TRM ponderada", "MNFCC COP válido",
               "Ppto. US¢/lb", "Eje. US¢/lb", "Cumplimiento", "Brecha US¢/lb", "Cobertura de conversión"))

.presupuesto_vancouver <- function() {
  .disponible_api("racafeModulos", "TablaVancouverUI") && .disponible_api("racafeModulos", "TablaVancouverServer")
}

.presupuesto_formato <- function(x, tipo = "number") {
  if (!length(x) || !is.finite(x)) return("—")
  decimales <- if (tipo == "unit") 2L
  if (tipo == "unit") tipo <- "number"
  if (.disponible_api("racafeShiny", "racafeDetailValue")) {
    return(racafeShiny::racafeDetailValue(x, tipo, digits = decimales))
  }
  if (length(decimales)) return(formatC(x, digits = decimales, format = "f", big.mark = ".", decimal.mark = ","))
  if (tipo == "percent") return(paste0(.formato_cantidad(round(100 * x, 1)), "%"))
  paste0(if (tipo == "currency") "$", .formato_cantidad(round(x, 2)))
}

.PresupuestoCeroUI <- function(id) {
  ns <- NS(id)
  grafica <- function(id, altura) {
    if (requireNamespace("plotly", quietly = TRUE)) plotly::plotlyOutput(ns(id), height = altura)
  }
  tabla <- function(clave) if (.presupuesto_vancouver()) {
    racafeModulos::TablaVancouverUI(ns(clave), descargable = requireNamespace("writexl", quietly = TRUE))
  } else .tabla_ui(ns(clave))
  descarga <- function(clave) {
    if (requireNamespace("writexl", quietly = TRUE)) {
      racafeForms::racafeButtonDownload(ns(clave), "Excel", size = "xs")
    }
  }
  tagList(
    div(class = "crm-vista",
      h1("Ejecución presupuestal"),
      div(class = "crm-indicadores-filtros",
        racafeForms::racafeInputSelect(ns("mes"), "Mes de referencia",
          stats::setNames(seq_len(12), .presupuesto_meses), selected = as.integer(format(.HoyProductos(), "%m")),
          uppercase = FALSE, empty = FALSE)),
      uiOutput(ns("estado")), uiOutput(ns("kpis")),
      racafeForms::racafePanel(title = "Seguimiento mensual", padding = "compact",
        div(class = "d-flex flex-wrap justify-content-between align-items-center",
          racafeForms::racafeInputSwitch(ns("tabla_acumulados"), "Mostrar acumulados", value = FALSE),
          div(class = "d-flex align-items-center", racafeForms::racafeInputText(ns("buscar_mes"), NULL,
            placeholder = "Buscar mes…"), div(class = "ml-2", descarga("excel")))),
        if (.disponible_api("racafeShiny", "racafeTableVancouver") && requireNamespace("gt", quietly = TRUE)) {
          gt::gt_output(ns("seguimiento"))
        } else uiOutput(ns("seguimiento"))),
      div(class = "mt-2", racafeForms::racafeInputSwitch(ns("acumulado"), "Vista acumulada", value = TRUE)),
      fluidRow(lapply(names(.presupuesto_medidas), function(clave) {
        column(4, racafeForms::racafePanel(title = .presupuesto_medidas[[clave]], padding = "compact",
                                        grafica(clave, "370px")))
      })),
      racafeForms::racafeDetailSection(tagList(icon("chart-column", class = "text-danger"),
                                             "Cumplimiento presupuestal por dimensión"),
        racafeForms::racafeInputSelect(ns("dimension"), "Dimensión", .presupuesto_dimensiones,
                                       selected = "Producto", uppercase = FALSE, empty = FALSE),
        lapply(names(.presupuesto_medidas), function(clave) {
          tags$section(class = "mb-2", div(class = "d-flex justify-content-between",
            tags$h6(.presupuesto_medidas[[clave]]), if (!.presupuesto_vancouver()) descarga(paste0("excel_", clave))),
            tabla(clave), if (!.presupuesto_vancouver()) uiOutput(ns(paste0("detalle_", clave))))
        }),
        racafeForms::racafeInputSelect(ns("medida_dimension"), "Medida",
          setNames(names(.presupuesto_medidas)[1:2], .presupuesto_medidas[1:2]), uppercase = FALSE, empty = FALSE),
        fluidRow(
          column(6, tags$h6("Cumplimiento por dimensión"), grafica("cuadrantes", "420px")),
          column(6, tags$h6("Ritmo de ejecución"), grafica("ritmo", "420px")))),
      tags$details(class = "mt-2", tags$summary("Metodología"),
        .nota_pie_crm(c(
          "Se usa el último estado y mes publicado en SysCafe. Los cambios contractuales anteriores no están historizados.",
          "Los sacos se calculan con el total y la unidad de cabecera del pedido activo, por el mes de EXPPEDID.",
          "Los importes y sacos de la base anual se dividen entre doce. El margen unitario y la TRM se mantienen anuales.",
          "El ritmo pondera hasta tres meses completos anteriores al corte, con más peso en el más reciente.",
          "La cobertura contractual se calcula con asignaciones verificables. La cobertura de conversión usa peso del PyG."
        )))))
}

.presupuesto_tabla_principal <- function(d, anio, acumulados = FALSE) {
  etiquetas <- setNames(.presupuesto_etiquetas, names(d))
  grupos <- list(anterior = names(d)[2:5], sacos_mes = names(d)[6:8], sacos_acum = names(d)[9:11],
                 margen_mes = names(d)[12:14], margen_acum = names(d)[15:17], unitario = names(d)[18:22])
  if (!acumulados) {
    grupos$anterior <- setdiff(grupos$anterior, c("ant_sa", "ant_ma"))
    grupos[c("sacos_acum", "margen_acum")] <- NULL
  }
  columnas <- unlist(grupos, use.names = FALSE)
  d <- d[c("Mes", columnas)]
  titulos <- c(anterior = as.character(anio - 1L), sacos_mes = "Sacos de 70 kg · Mes",
               sacos_acum = "Sacos de 70 kg · Acumulado", margen_mes = "$MNFCC (COP) · Mes",
               margen_acum = "$MNFCC (COP) · Acumulado", unitario = "$MN en US¢/lb")
  colores <- c(anterior = "#E8F3EF", sacos_mes = "#FAF2EA", sacos_acum = "#E9EFF8",
               margen_mes = "#F3F4F5", margen_acum = "#E9EFF8", unitario = "#F5F1ED")
  tipos <- setNames(rep("number", ncol(d)), names(d))
  tipos[grepl("_pct$", names(d))] <- "percent"
  tipos[intersect(c("ant_m", "ant_ma", "m_meta", "m_real", "ma_meta", "ma_real"), names(d))] <- "currency"
  tipos[c("u_trm", "u_meta", "u_real")] <- "unit"
  if (.disponible_api("racafeShiny", "racafeTableVancouver") && requireNamespace("gt", quietly = TRUE)) {
    tabla <- racafeShiny::racafeTableVancouver(d, header_color = "#6B7280", font_size = 11, row_padding = 4,
      align = c("left", rep("right", length(columnas))), min_width = if (acumulados) "1550px" else "1050px",
      total_columns = FALSE, total_label = "TOTAL ANUAL")
    tabla <- gt::cols_label(tabla, .list = as.list(etiquetas[names(d)]))
    for (grupo in names(grupos)) {
      nivel <- if (grupo == "anterior") 2L else 1L
      tabla <- gt::tab_spanner(tabla, titulos[[grupo]], columns = tidyselect::all_of(grupos[[grupo]]), level = nivel)
      tabla <- gt::tab_style(tabla, gt::cell_fill(color = colores[[grupo]]),
        gt::cells_body(columns = tidyselect::all_of(grupos[[grupo]])))
    }
    tabla <- gt::tab_spanner(tabla, as.character(anio),
      columns = tidyselect::all_of(setdiff(columnas, grupos$anterior)), level = 2L)
    tabla <- gt::fmt_percent(tabla, columns = tidyselect::all_of(names(tipos)[tipos == "percent"]),
                             decimals = 1L, locale = "es-CO")
    tabla <- gt::fmt_currency(tabla, columns = tidyselect::all_of(names(tipos)[tipos == "currency"]),
                              currency = "COP", decimals = 0L, locale = "es-CO")
    return(gt::sub_missing(tabla, missing_text = "—"))
  }
  fondos <- setNames(rep(colores[names(grupos)], lengths(grupos)), columnas)
  div(class = "table-responsive", tags$table(class = "table table-sm",
    tags$thead(tags$tr(tags$th(rowspan = 3L, "Mes"), tags$th(rowspan = 2L, colspan = length(grupos$anterior), anio - 1L),
      tags$th(colspan = length(columnas) - length(grupos$anterior), anio)),
      tags$tr(lapply(names(grupos)[-1L], function(g) tags$th(colspan = length(grupos[[g]]), titulos[[g]]))),
      tags$tr(lapply(etiquetas[columnas], tags$th))),
    tags$tbody(lapply(seq_len(nrow(d)), function(i) tags$tr(
      class = if (d$Mes[i] == "TOTAL ANUAL") "font-weight-bold", tags$th(d$Mes[i]),
      lapply(columnas, function(j) tags$td(class = "text-right", style = paste0("background-color:", fondos[j]),
                                         .presupuesto_formato(d[[j]][i], tipos[j]))))))))
}

.presupuesto_tabla_dimension <- function(d, medida, ...) {
  tabla <- racafeShiny::racafeTableVancouver(d, header_color = "#6B7280", decimals = NULL,
                                            total_columns = FALSE, ...)
  grupos <- if (medida == "unitario") {
    list("Mes vigente" = 2:6, "Margen unitario" = 7:ncol(d))
  } else list("Mes vigente" = 2:4, "Acumulado" = 5:8, "Anual" = 9:ncol(d))
  colores <- c("#FAF2EA", "#E9EFF8", "#F3F4F5")
  for (i in seq_along(grupos)) {
    columnas <- names(d)[grupos[[i]]]
    tabla <- gt::tab_spanner(tabla, names(grupos)[i], columns = tidyselect::all_of(columnas))
    tabla <- gt::tab_style(tabla, gt::cell_fill(color = colores[i]),
                          gt::cells_body(columns = tidyselect::all_of(columnas)))
  }
  tabla
}

# Datos compartidos por tablas, métricas, gráficos y descargas ----

.PresupuestoCeroServer <- function(id, publicaciones, filtros, abrir_pedido = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    pedido_por_abrir <- reactiveVal(NULL)
    corte <- reactive({
      d <- .dp_fecha(as.character(publicaciones()$operacional$manifiesto$procedencia$corte))
      if (length(d) && !is.na(d[1L])) min(d[1L], .HoyProductos()) else .HoyProductos()
    })
    output$estado <- renderUI({
      fuentes <- c("pedidos", "lineas_pedido")
      estados <- vapply(fuentes, function(fuente) .estado_fuente(publicaciones(), fuente), character(1))
      if (any(!estados %in% c("Disponible", "Sin información"))) {
        .nota("La publicación de pedidos y líneas no está disponible para el tablero.", "muted")
      } else if (!nrow(anual()$c)) .nota("Sin contratos vigentes para el año y los filtros activos.", "muted")
    })
    lotes <- reactive(.tabla_fuente(publicaciones(), "lotes"))
    base <- reactive({
      pub <- publicaciones()
      seleccion <- filtros()
      seleccion$embarque <- NULL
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
    mes <- reactive({
      valor <- as.integer(input$mes %||% format(.HoyProductos(), "%m"))
      req(valor %in% 1:12)
      valor
    })
    restantes <- reactive(max(0L, (anio() - as.integer(format(corte(), "%Y"))) * 12L +
                                12L - as.integer(format(corte(), "%m"))))
    anual <- reactive({
      d <- base()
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
      restringido <- any(lengths(sel[c("periodo", "estado", "destino", "creador")]))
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
      list(actual = .presupuesto_serie(d$c, d$f, metas(), lotes()),
           anterior = .presupuesto_serie(d$c_anterior, d$f_anterior))
    })
    seguimiento <- reactive(.presupuesto_tablero(series()$actual, series()$anterior))
    datos_dimension <- reactive({
      d <- anual()
      campo <- input$dimension %||% "Producto"
      req(campo %in% .presupuesto_dimensiones)
      claves <- as.character(d$c[[campo]])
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
        .presupuesto_fila_dimension(c, f, mes(), corte(), restantes(), lotes(), meta)
      })
      list(filas = stats::setNames(filas, names(grupos)), grupos = grupos)
    })
    tabla_dimension <- function(clave) {
      filas <- datos_dimension()$filas
      datos <- lapply(filas, function(fila) switch(clave, sacos = fila$sacos,
        cop = c(fila$cop, fila$cobertura), unitario = c(fila$unitario, fila$conversion)))
      d <- as.data.frame(do.call(rbind, datos))
      names(d) <- .presupuesto_columnas_dimension[[clave]]
      data.frame(Dimensión = names(filas), d, row.names = NULL, check.names = FALSE)
    }

    fecha_financiera <- reactive({
      d <- base()$financiero
      fechas <- d$corte_archivo
      if (any(!is.na(fechas))) return(.formato_fecha_crm(max(fechas, na.rm = TRUE)))
      if (nrow(d %||% data.frame())) return(paste(.formato_fecha_crm(corte()), "(corte de publicación)"))
      "Sin cierre disponible"
    })
    contexto <- reactive({
      d <- anual()
      meta <- series()$actual$meta
      tipo <- if (is.null(oficial())) "PRESUPUESTO PROVISIONAL · BASE EJECUCIÓN" else "PRESUPUESTO OFICIAL"
      ctx <- c(Fuente = tipo, `Corte comercial y base` = .formato_fecha_crm(corte()),
               `Corte financiero` = fecha_financiera(), `Mes de referencia` = .presupuesto_meses[mes()],
               `TRM presupuestada (COP/USD)` = .presupuesto_formato(meta["trm"]))
      filas <- base()$financiero
      sin_fecha <- sum(is.na(base()$contratos$mes))
      sin_peso <- sum(!is.finite(d$c$sacos))
      sin_vinculo <- sum(is.na(filas$mes))
      c(ctx, `Líneas sin mes contractual` = sin_fecha, `Líneas del año sin peso pactado` = sin_peso,
        `Registros PyG sin mes atribuible en la selección` = sin_vinculo,
        `MNFCC sin mes atribuible (COP)` = .presupuesto_formato(.presupuesto_suma(filas$MNFCC[is.na(filas$mes)]),
                                                               "currency"))
    })
    indicadores <- reactive({
      d <- seguimiento()
      t <- d[mes(), ]
      a <- d[13L, ]
      ultimo <- max(c(0L, which(is.finite(d$m_real[seq_len(mes())]))))
      m <- if (ultimo) d[ultimo, ] else d[FALSE, , drop = FALSE]
      ratio <- function(x, y, tipo) paste(.presupuesto_formato(x, tipo), "/", .presupuesto_formato(y, tipo))
      ritmo <- function(real, meta, tipo) {
        valor <- .presupuesto_ritmo(real, meta, restantes())
        if (is.finite(real) && is.finite(meta) && real < meta && restantes() == 0) return("NO APLICA")
        .presupuesto_formato(valor, tipo)
      }
      fin <- series()$actual$mes[mes(), ]
      d_anual <- anual()
      c_mes <- d_anual$c[which(substr(d_anual$c$mes, 6L, 7L) == sprintf("%02d", mes())), , drop = FALSE]
      f_mes <- d_anual$f[which(substr(d_anual$f$mes, 6L, 7L) == sprintf("%02d", mes())), , drop = FALSE]
      cobertura <- .presupuesto_cobertura(c_mes, f_mes, lotes())
      list(valores = c(.presupuesto_formato(t$sa_pct, "percent"), .presupuesto_formato(m$ma_pct, "percent"),
        ritmo(a$s_real, a$s_meta, "number"), ritmo(a$m_real, a$m_meta, "currency"),
        .presupuesto_formato(t$u_real, "unit")),
        notas = c(paste(ratio(t$sa_real, t$sa_meta, "number"), "sacos ·", .presupuesto_meses[mes()]),
          paste(ratio(m$ma_real, m$ma_meta, "currency"), "COP ·",
                if (ultimo) .presupuesto_meses[ultimo] else "Sin meses cerrados",
                "· Corte PyG", fecha_financiera()),
          paste("Brecha", .presupuesto_formato(a$s_real - a$s_meta), "sacos ·", restantes(), "meses"),
          paste("Brecha", .presupuesto_formato(a$m_real - a$m_meta, "currency"), "COP ·", restantes(), "meses"),
          paste("US¢/lb · Meta", .presupuesto_formato(t$u_meta, "unit"), "· Cierre", .presupuesto_formato(cobertura, "percent"),
                "· Conversión", .presupuesto_formato(fin$cobertura_conversion, "percent"))))
    })
    output$kpis <- renderUI({
      d <- indicadores()
      titulos <- c("Cumplimiento sacos acumulado", "Cumplimiento MNFCC acumulado",
                   "Sacos/mes requeridos", "MNFCC/mes requerido", "Margen unitario")
      iconos <- c("boxes-stacked", "coins", "bullseye", "chart-line", "scale-balanced")
      div(class = "crm-pedido-kpis mb-2", lapply(seq_along(titulos), function(i) {
        nota <- if (i <= 2L && is.null(oficial())) paste("Provisional ·", d$notas[i]) else d$notas[i]
        .traza_caja(paste0("valor_presupuesto_", i), ns, titulos[i], iconos[i], d$valores[i], nota)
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
      d <- seguimiento()
      consulta <- trimws(input$buscar_mes %||% "")
      if (nzchar(consulta)) d <- d[grepl(toupper(consulta), d$Mes, fixed = TRUE), , drop = FALSE]
      validate(need(nrow(d) > 0L, "Sin meses para la búsqueda."))
      .presupuesto_tabla_principal(d, anio(), isTRUE(input$tabla_acumulados))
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
    escribir("excel", function() {
      tablero <- seguimiento()
      actual <- series()$actual
      global <- as.data.frame(as.list(actual$meta))
      global$anio <- anio()
      d <- anual()
      por_cliente <- if (is.null(oficial())) {
        grupos <- split(seq_len(nrow(d$c)), d$c$PerCod)
        do.call(rbind, lapply(names(grupos), function(cliente) {
          c <- d$c[grupos[[cliente]], , drop = FALSE]
          f <- d$f[which(d$f$llave %in% c$llave), , drop = FALSE]
          data.frame(PerCod = cliente, anio = anio(), as.list(.presupuesto_meta(c, f)))
        }))
      } else metas()
      list(Seguimiento = tablero, Meta_consolidada = global, Meta_por_cliente = por_cliente %||% data.frame(),
           Conversion_mensual = data.frame(Mes = .presupuesto_meses, actual$mes))
    })

    detalle <- function(clave, dimension) {
      d <- anual()
      indices <- datos_dimension()$grupos[[dimension]]
      c <- d$c[indices, , drop = FALSE]
      f <- d$f[which(d$f$llave %in% c$llave), , drop = FALSE]
      if (clave == "sacos") {
        cols <- c("compania", "pedido", "linea", "PerCod", "Cliente", "mes", "creacion", "fecha_pactada", "sacos",
                  "peso_pactado", "cantidad", "unidad")
        return(c[cols])
      }
      if (clave == "unitario") f <- f[which(substr(f$mes, 6L, 7L) == sprintf("%02d", mes())), , drop = FALSE]
      if (is.null(f)) return(data.frame())
      cols <- c("compania", "pedido_id", "linea", "sucursal", "lote", "factura", "fecha", "periodo_financiero",
                "corte_archivo",
                "mes", "kilos_pyg", "sacos_cierre", "tasa_factura", "MNFCC")
      f[intersect(cols, names(f))]
    }
    abrir_detalle <- function(clave, grupo) {
      d <- detalle(clave, grupo)
      if (!nrow(d)) {
        showModal(modalDialog(title = grupo, "Sin registros para esta selección.", easyClose = TRUE))
        return(invisible(NULL))
      }
      id_descarga <- paste0("registros_", clave)
      escribir(id_descarga, function() list(Registros = d))
      opciones <- NULL
      if (clave == "sacos" && is.function(abrir_pedido)) {
        a <- anual()$c
        a <- a[datos_dimension()$grupos[[grupo]], , drop = FALSE]
        a <- a[!duplicated(a$pedido_id), , drop = FALSE]
        opciones <- setNames(a$pedido_id, paste(a$compania, a$pedido, sep = " · "))
      }
      pedido_por_abrir(opciones)
      showModal(modalDialog(title = paste(.presupuesto_medidas[[clave]], grupo, sep = " · "),
        div(class = "d-flex justify-content-end", if (requireNamespace("writexl", quietly = TRUE)) {
          racafeForms::racafeButtonDownload(ns(id_descarga), "Excel", size = "xs")
        }),
        if (length(opciones)) div(class = "crm-controles-registro",
          racafeForms::racafeInputSelect(ns("pedido_detalle"), "Pedido", opciones), actionButton(ns("ir_pedido"), "Abrir pedido")),
        .traza_vancouver_completa(d), size = "l", easyClose = TRUE))
    }
    if (is.function(abrir_pedido)) observeEvent(input$ir_pedido, {
      if (input$pedido_detalle %in% pedido_por_abrir()) {
        removeModal()
        abrir_pedido(input$pedido_detalle)
      }
    })
    for (clave in names(.presupuesto_medidas)) local({
      id_tabla <- clave
      datos <- reactive(tabla_dimension(id_tabla))
      if (!.presupuesto_vancouver()) {
        escribir(paste0("excel_", id_tabla), function() list(Cumplimiento = datos()))
      }
      if (.presupuesto_vancouver()) {
        especificacion <- lapply(.presupuesto_columnas_dimension[[id_tabla]], function(campo) {
          tipo <- if (grepl("^%|Cobertura|^Cumplimiento$", campo)) "percent" else
            if (id_tabla == "cop" || campo == "MNFCC COP válido") "currency" else
              if (id_tabla == "unitario" && grepl("US¢|TRM", campo)) "unit" else "number"
          list(cell = function(valor) .presupuesto_formato(valor, tipo))
        })
        names(especificacion) <- .presupuesto_columnas_dimension[[id_tabla]]
        modulo <- racafeModulos::TablaVancouverServer(id_tabla, datos, id_col = "Dimensión",
          modo_seleccion = "fila", col_specs = especificacion, descargable = requireNamespace("writexl", quietly = TRUE),
          nombre_archivo = paste0("presupuesto-", id_tabla),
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
          div(class = "crm-controles-registro", racafeForms::racafeInputSelect(ns(grupo), "Dimensión para consultar", datos()$Dimensión),
              actionButton(ns(boton), "Ver registros")))
        observeEvent(input[[boton]], abrir_detalle(id_tabla, input[[grupo]]))
      }
    })

    if (requireNamespace("plotly", quietly = TRUE)) {
      for (clave in names(.presupuesto_medidas)) local({
        medida <- clave
        output[[medida]] <- plotly::renderPlotly({
          d <- seguimiento()[1:12, ]
          acum <- isTRUE(input$acumulado %||% TRUE) && medida != "unitario"
          prefijo <- switch(medida, sacos = if (acum) "sa" else "s", cop = if (acum) "ma" else "m",
                            unitario = "u")
          .presupuesto_grafica(d, prefijo, medida, acum, series()$actual$mes)
        })
      })
      output$cuadrantes <- plotly::renderPlotly(.presupuesto_cuadrantes(datos_dimension()$filas,
                                                                        input$medida_dimension %||% "sacos"))
      output$ritmo <- plotly::renderPlotly(.presupuesto_bullet(datos_dimension()$filas, input$medida_dimension %||% "sacos"))
    }
    reactive(seguimiento()$sa_pct[mes()])
  })
}
