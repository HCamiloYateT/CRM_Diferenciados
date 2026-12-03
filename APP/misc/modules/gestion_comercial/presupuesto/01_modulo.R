# Datos del presupuesto de embarques ----

.presupuesto_meses <- c("Enero", "Febrero", "Marzo", "Abril", "Mayo", "Junio",
                       "Julio", "Agosto", "Septiembre", "Octubre", "Noviembre", "Diciembre")

.presupuesto_lineas <- function(operativo) {
  pedidos <- operativo$pedidos
  lineas <- operativo$lineas_pedido
  if (is.null(pedidos) || is.null(lineas)) return(NULL)

  indice <- match(lineas$pedido_id, pedidos$pedido_id)
  fecha <- if ("fecha_embarque_linea" %in% names(lineas)) .dp_fecha(as.character(lineas$fecha_embarque_linea))
  else rep(as.Date(NA_character_), nrow(lineas))
  mes <- format(fecha, "%Y-%m")
  faltantes <- is.na(mes)
  mes[faltantes] <- pedidos$periodo_cabecera[indice[faltantes]]
  mes[!grepl("^[0-9]{4}-(0[1-9]|1[0-2])$", mes)] <- NA_character_
  kg <- lineas$kg
  kg[!is.finite(kg) | kg < 0] <- NA_real_
  cliente <- pedidos$PerCod[indice]
  nombre <- rep(NA_character_, length(cliente))
  if ("PerRazSoc" %in% names(operativo$clientes)) {
    nombre <- operativo$clientes$PerRazSoc[match(cliente, operativo$clientes$PerCod)]
  }
  tomar <- function(datos, campo, filas) {
    if (campo %in% names(datos)) datos[[campo]][filas] else rep(NA_character_, length(filas))
  }
  filas <- seq_len(nrow(lineas))
  data.frame(Pedido = lineas$pedido_id, Línea = lineas$PdcLin, `Código de cliente` = cliente,
             Cliente = .cliente_etiqueta(cliente, nombre),
             Asesor = tomar(pedidos, "Asesor", indice), Creador = tomar(pedidos, "UsuarioCreacion", indice),
             Categoría = tomar(lineas, "categoria_homologada", filas),
             Producto = tomar(lineas, "producto_homologado", filas),
             `Nombre comercial` = tomar(lineas, "MCNom", filas), Marca = tomar(lineas, "MrcNom", filas),
             Destino = tomar(lineas, "PaisDtn", filas), Creación = pedidos$fecha_creacion[indice],
             `Fecha programada` = fecha, `Mes programado` = mes, Estado = pedidos$estado_original[indice],
             `Cantidad original` = lineas$cantidad, Unidad = lineas$UMeCod, `Kg por unidad` = lineas$factor_kg,
             `Peso neto (kg)` = kg, `Sacos registrados` = kg / 70, check.names = FALSE)
}

.presupuesto_provisional <- function(ejecucion) {
  acumulado <- cumsum(replace(ejecucion, is.na(ejecucion), 0))
  acumulado[cumsum(!is.na(ejecucion)) == 0L] <- NA_real_
  list(mensual = ejecucion, acumulado = acumulado,
       anual = if (any(is.finite(ejecucion))) sum(ejecucion, na.rm = TRUE) else NA_real_)
}

.presupuesto_programacion <- function(lineas, meses) {
  if (is.null(lineas)) return(rep(NA_real_, length(meses)))
  grupo <- split(lineas[["Sacos registrados"]], lineas[["Mes programado"]])
  vapply(meses, function(mes) {
    volumen <- grupo[[mes]]
    if (length(volumen)) .dp_suma(volumen) else NA_real_
  }, numeric(1), USE.NAMES = FALSE)
}

.presupuesto_tabla <- function(ejecucion, presupuesto, anterior = rep(NA_real_, 12L)) {
  vacio <- rep(NA_real_, 13L)
  anual <- function(x) c(x, .presupuesto_provisional(x)$anual)
  razon <- function(a, b) a / replace(b, !is.finite(b) | b <= 0, NA_real_)
  real <- .presupuesto_provisional(ejecucion)
  previo <- .presupuesto_provisional(anterior)
  real_acum <- c(real$acumulado, real$anual)
  variacion <- anual(ejecucion) - anual(anterior)
  data.frame(
    Mes = c(toupper(.presupuesto_meses), "TOTAL ANUAL"),
    anterior = anual(anterior), anterior_acum = c(previo$acumulado, previo$anual),
    meta = anual(presupuesto$mensual), real = anual(ejecucion), pendiente = vacio, proyectado = vacio,
    real_pct = razon(anual(ejecucion), anual(presupuesto$mensual)), proy_pct = vacio,
    meta_acum = c(presupuesto$acumulado, presupuesto$anual), real_acum = real_acum,
    pendiente_acum = vacio, proy_acum = vacio, real_acum_pct = razon(real_acum,
      c(presupuesto$acumulado, presupuesto$anual)), proy_acum_pct = vacio, variacion = variacion, variacion_pct = razon(variacion, anual(anterior))
  )
}

.presupuesto_etiquetas <- c(Mes = "Mes", anterior = "Embarcados", anterior_acum = "Acumulados",
  meta = "Sacos a embarcar", real = "Sacos ejecutados", pendiente = "Pendientes", proyectado = "Proyectados",
  real_pct = "Cumplimiento real", proy_pct = "Cumplimiento proyectado", meta_acum = "Sacos a embarcar",
  real_acum = "Embarcados", pendiente_acum = "Pendientes", proy_acum = "Proyectados",
  real_acum_pct = "Cumplimiento real", proy_acum_pct = "Cumplimiento proyectado",
  variacion = "Variación en sacos", variacion_pct = "Variación %")

.presupuesto_kpis <- c(
  "Presupuesto anual" = "Meta provisional basada en la ejecución conciliada o en la programación disponible.",
  "Sacos embarcados acumulados" = "Volumen efectivamente embarcado hasta el corte.",
  "Cumplimiento presupuestal acumulado" = "Embarques efectivos frente al presupuesto acumulado.",
  "Brecha frente al presupuesto anual" = "Sacos faltantes para llegar a la meta anual.",
  "Sacos pendientes de embarque" = "Saldo vigente de los pedidos del año.",
  "Proyección de cierre anual" = "Embarques efectivos más los pendientes incluidos.",
  "Cumplimiento proyectado anual" = "Proyección frente al presupuesto anual.",
  "Sacos adicionales requeridos" = "Sacos por gestionar después de incluir la proyección."
)

.presupuesto_seccion <- function(id, titulo, ..., icono) {
  if (.disponible_api("racafeShiny", "racafeCollapsible")) {
    return(racafeShiny::racafeCollapsible(id, titulo, open = FALSE, ..., icon = icono, class = "mb-2"))
  }
  tags$details(id = id, class = "border rounded p-2 mb-2", tags$summary(class = "font-weight-bold", titulo), ...)
}

.presupuesto_vancouver <- function() {
  .disponible_api("racafeModulos", "TablaVancouverUI") && .disponible_api("racafeModulos", "TablaVancouverServer")
}

.presupuesto_colores <- function(alternativos) {
  if (.disponible_api("racafeGraph", "ColoresRacafe") && .disponible_api("racafeCore", "colores_corporativos")) {
    return(racafeGraph::ColoresRacafe(length(alternativos)))
  }
  alternativos
}

.presupuesto_tabla_ui <- function(id, ns, buscar = TRUE) {
  if (.presupuesto_vancouver()) {
    return(racafeModulos::TablaVancouverUI(ns(id), searchable = buscar, sortable = buscar,
                                          descargable = requireNamespace("writexl", quietly = TRUE)))
  }
  tagList(div(class = "d-flex justify-content-end", uiOutput(ns(paste0("descarga_", id)))), .tabla_ui(ns(id)))
}


.PresupuestoCeroUI <- function(id) {
  ns <- NS(id)
  tiene_gt <- .disponible_api("racafeShiny", "racafeTableVancouver") && requireNamespace("gt", quietly = TRUE)
  grafica <- requireNamespace("plotly", quietly = TRUE)
  tagList(
    lapply(split(seq_along(.presupuesto_kpis), rep(1:2, each = 4)), function(fila) {
      fluidRow(class = "mb-2", lapply(fila, function(i) {
        column(3, div(title = .presupuesto_kpis[[i]],
                      .kpi_ui(ns(paste0("kpi", i)), names(.presupuesto_kpis)[i],
                              c("bullseye", "ship", "check", "chart-line")[1L + (i - 1L) %% 4L]),
                      tags$small(.presupuesto_kpis[[i]])))
      }))
    }),
    racafeForms::racafePanel(title = "Presupuesto", padding = "compact",
      uiOutput(ns("contexto")),
      div(class = "d-flex flex-wrap align-items-center justify-content-between",
        div(class = "d-flex flex-wrap align-items-center",
          div(class = "mr-3", title = "Disponible al integrar los saldos vigentes de embarque.",
            racafeForms::racafeInputSwitch(ns("pendientes"), tags$small("Incluir pedidos pendientes de embarque"),
                                           value = FALSE, disabled = TRUE)),
          div(title = "Disponible al identificar fechas estimadas de embarque.",
            racafeForms::racafeInputSwitch(ns("estimados"), tags$small("Incluir embarques con fecha estimada"),
                                           value = FALSE, disabled = TRUE))),
        div(class = "ml-auto", uiOutput(ns("descarga_seguimiento")))),
      if (tiene_gt) gt::gt_output(ns("seguimiento")) else uiOutput(ns("seguimiento")),
      uiOutput(ns("convenciones")),
      .nota_pie_crm(c(
        "Los subtotales suman los meses con datos de la fuente indicada para el presupuesto.",
        "El calendario muestra el volumen registrado con fecha programada. El saldo pendiente requiere conciliación."
      ))),
    .presupuesto_seccion(ns("panel_auditoria"), "Auditoría de presupuesto",
      uiOutput(ns("auditoria")), .presupuesto_tabla_ui("incidencias", ns), icono = "clipboard-check"),
    fluidRow(class = "mb-2",
      column(6, racafeForms::racafePanel(title = "Presupuesto provisional mensual", padding = "compact",
        uiOutput(ns("estado_ejecucion")),
        if (grafica) plotly::plotlyOutput(ns("ejecutados"), height = "260px"))),
      column(6, racafeForms::racafePanel(title = "Presupuesto provisional acumulado", padding = "compact",
        if (grafica) plotly::plotlyOutput(ns("acumulados"), height = "260px")))),
    .presupuesto_seccion(ns("panel_proyeccion"), "Cumplimiento y proyección por dimensión",
      .nota("La proyección de cierre y el ritmo requerido dependen de los embarques verificados y sus saldos."),
      icono = "chart-line"),
    .presupuesto_seccion(ns("panel_calendario"), "Calendario de embarques",
      tags$h6("Programación registrada por mes"), .presupuesto_tabla_ui("calendario", ns, buscar = FALSE),
      tags$h6("Programación registrada por dimensión"), uiOutput(ns("selector_dimension")),
      .presupuesto_tabla_ui("dimensiones", ns), icono = "calendar-days"),
    .presupuesto_seccion(ns("panel_alertas"), "Alertas de programación", uiOutput(ns("alertas")),
      .nota("Las alertas de vencimiento, embarque próximo, saldos parciales y reprogramación requieren confirmación."),
      icono = "triangle-exclamation"),
    .presupuesto_seccion(ns("panel_detalle"), "Detalle de pedidos y embarques",
      uiOutput(ns("selector_estado")), .presupuesto_tabla_ui("detalle", ns), icono = "ship"),
    .presupuesto_seccion(ns("panel_metodologia"), "Metodología", .nota_pie_crm(c(
      "Cada línea se expresa en sacos equivalentes de 70 kg dividiendo su peso neto en kilogramos entre 70.",
      "La programación usa la fecha de la línea. Si falta, se utiliza el mes consignado en la cabecera.",
      "Las líneas sin mes se conservan en auditoría y quedan fuera del calendario.",
      "La ejecución usa la fecha efectiva de embarque. Si falta en toda la selección, la meta usa los sacos programados.",
      "La proyección suma la ejecución y el saldo vigente de pedidos. Los porcentajes requieren un presupuesto positivo.",
      "Las celdas vacías representan datos faltantes o indicadores que aún no pueden calcularse."
    )), icono = "book-open")
  )
}

# Presentación y descargas ----

.presupuesto_grupos <- function(anio) {
  setNames(list(2:3, 4:9, 10:15, 16:17),
           c(anio - 1L, paste(anio, "· Sacos mensual"), paste(anio, "· Sacos acumulado"), "Comparativo interanual"))
}

.presupuesto_excel <- function(id, datos, output, anio, ns) {
  output[[paste0("descarga_", id)]] <- renderUI({
    req(!is.null(datos()))
    racafeForms::racafeButtonDownload(ns(paste0("excel_", id)), "Excel", size = "xs")
  })
  output[[paste0("excel_", id)]] <- downloadHandler(
    filename = function() sprintf("presupuesto-%s-%s.xlsx", id, anio()),
    content = function(ruta) writexl::write_xlsx(datos(), path = ruta)
  )
}

.PresupuestoCeroServer <- function(id, publicaciones, filtros, abrir_pedido = NULL) {
  moduleServer(id, function(input, output, session) {
    corte <- reactive({
      fecha <- .dp_fecha(as.character(publicaciones()$operacional$manifiesto$procedencia$corte))
      if (length(fecha) == 1L) fecha else as.Date(NA_character_)
    })
    anio <- reactive({
      meses <- filtros()$embarque
      referencia <- if (length(meses)) max(meses) else format(corte(), "%Y-%m")
      if (is.na(referencia)) referencia <- format(.HoyProductos(), "%Y-%m")
      as.integer(substr(referencia, 1L, 4L))
    })
    meses <- reactive(sprintf("%04d-%02d", anio(), 1:12))
    lineas <- reactive({
      seleccion <- filtros()
      seleccion$embarque <- NULL
      d <- .presupuesto_lineas(.filtrar_operacional(publicaciones(), seleccion))
      if (is.null(d)) return(NULL)
      incluidos <- intersect(meses(), filtros()$embarque %||% meses())
      d[d[["Mes programado"]] %in% incluidos | is.na(d[["Mes programado"]]), , drop = FALSE]
    })
    calendarizadas <- reactive({
      d <- lineas()
      if (!is.null(d)) d[!is.na(d[["Mes programado"]]), , drop = FALSE]
    })
    embarques <- reactive({
      seleccion <- filtros()
      seleccion$embarque <- NULL
      lineas <- .filtrar_operacional(publicaciones(), seleccion)$lineas_pedido
      pub <- publicaciones()$operacional
      hechos <- pub$tablas$hechos_productos
      d <- .prod_embarques(hechos, lineas)
      if (is.null(d)) return(NULL)
      d[which(d$fecha_embarque <= corte()), , drop = FALSE]
    })
    volumen_mensual <- function(periodos, seleccionados) {
      d <- embarques()
      if (is.null(d)) return(rep(NA_real_, length(periodos)))
      valores <- .dp_agregar(format(d$fecha_embarque, "%Y-%m"), d$embarcado, periodos)
      valores[!seleccionados] <- NA_real_
      valores
    }
    seleccionados <- reactive(meses() %in% (filtros()$embarque %||% meses()))
    ejecucion <- reactive(volumen_mensual(meses(), seleccionados()))
    anterior <- reactive(volumen_mensual(sprintf("%04d-%02d", anio() - 1L, 1:12), seleccionados()))
    hay_ejecucion <- reactive(any(is.finite(ejecucion())))
    presupuesto <- reactive(.presupuesto_provisional(if (hay_ejecucion()) ejecucion() else programacion()))
    seguimiento <- reactive(.presupuesto_tabla(ejecucion(), presupuesto(), anterior()))
    cumplimiento <- reactive(tail(seguimiento()$real_pct, 1L))
    programacion <- reactive({
      valores <- .presupuesto_programacion(calendarizadas(), meses())
      valores[!meses() %in% (filtros()$embarque %||% meses())] <- NA_real_
      valores
    })
    dimensiones <- reactive({
      campos <- c("Asesor", "Creador", "Cliente", "Categoría", "Producto", "Nombre comercial", "Marca", "Destino")
      d <- lineas()
      campos[vapply(campos, function(x) any(!is.na(d[[x]]) & nzchar(trimws(d[[x]]))), logical(1))]
    })
    incidencias <- reactive({
      d <- lineas()
      if (is.null(d)) return(NULL)
      sin_mes <- is.na(d[["Mes programado"]])
      sin_peso <- is.na(d[["Sacos registrados"]])
      d$Observación <- ifelse(sin_mes & sin_peso, "Sin mes ni peso neto válido",
                             ifelse(sin_mes, "Sin mes programado", ifelse(sin_peso, "Sin peso neto válido", "")))
      d[sin_mes | sin_peso, , drop = FALSE]
    })
    detalle <- reactive({
      d <- lineas()
      if (is.null(d)) return(NULL)
      if (length(input$estado) && nzchar(input$estado)) d <- d[d$Estado %in% input$estado, , drop = FALSE]
      d
    })
    matriz <- function(etiqueta, valores) {
      total <- .presupuesto_provisional(valores)$anual
      setNames(data.frame(etiqueta, as.list(valores), total, check.names = FALSE),
               c("Programación", .presupuesto_meses, "Total"))
    }
    calendario <- reactive(matriz("Sacos registrados", programacion()))
    por_dimension <- reactive({
      d <- calendarizadas()
      campo <- input$dimension
      if (is.null(d) || !nrow(d) || !length(campo) || !campo %in% dimensiones()) return(NULL)
      grupos <- d[[campo]]
      grupos[is.na(grupos) | !nzchar(trimws(grupos))] <- "SIN CLASIFICAR"
      filas <- lapply(split(d, grupos), function(x) {
        valores <- .presupuesto_programacion(x, meses())
        valores[!meses() %in% (filtros()$embarque %||% meses())] <- NA_real_
        matriz("", valores)
      })
      tabla <- do.call(rbind, filas)
      tabla[[1L]] <- names(filas)
      rbind(tabla[order(tabla$Total, decreasing = TRUE), ], matriz("TOTAL", programacion()))
    })

    output$contexto <- renderUI(tagList(
      tags$h5(sprintf("Seguimiento de presupuesto %s", anio())),
      tags$p(sprintf("Fecha de corte · %s  |  Unidad · sacos equivalentes de 70 kg",
                     if (is.na(corte())) "Sin información" else .formato_fecha_crm(corte()))),
      .nota(if (hay_ejecucion()) "Presupuesto provisional igual a la ejecución" else
        "Presupuesto provisional basado en sacos programados. El corte no tiene ejecución conciliada para los filtros.")
    ))
    output$estado_ejecucion <- renderUI({
      if (!any(is.finite(ejecucion()))) .nota("Sin embarques efectivos conciliados para el período y los filtros.")
    })
    for (i in seq_along(.presupuesto_kpis)) local({
      clave <- i
      valor <- reactive({
        total <- presupuesto()$anual
        if (clave == 1L && is.finite(total)) return(.formato_cantidad(round(total, 2)))
        ejecutado <- tail(seguimiento()$real, 1L)
        if (clave == 2L && is.finite(ejecutado)) return(.formato_cantidad(round(ejecutado, 2)))
        if (clave == 3L && is.finite(cumplimiento())) return(paste0(100 * cumplimiento(), " %"))
        if (clave == 4L && is.finite(ejecutado) && is.finite(total)) {
          return(.formato_cantidad(round(max(0, total - ejecutado), 2)))
        }
        "Pendiente"
      })
      .kpi_server(paste0("kpi", clave), valor, output)
    })

    paleta <- .presupuesto_colores(c("#198754", "#6C757D", "#0D6EFD", "#B86D17"))
    colores <- grDevices::adjustcolor(paleta, alpha.f = 0.09)
    output$convenciones <- renderUI(
      .nota_pie_crm(names(.presupuesto_grupos(anio())), title = "Convenciones", swatches = colores, inline = TRUE)
    )
    if (.disponible_api("racafeShiny", "racafeTableVancouver") && requireNamespace("gt", quietly = TRUE)) {
      output$seguimiento <- gt::render_gt({
        d <- seguimiento()
        tabla <- racafeShiny::racafeTableVancouver(d, header_color = "#495057", font_size = 11, row_padding = 4,
                                                   align = c("left", rep("right", 16L)), min_width = "1280px")
        tabla <- gt::cols_label(tabla, .list = as.list(.presupuesto_etiquetas))
        grupos <- .presupuesto_grupos(anio())
        for (i in seq_along(grupos)) {
          columnas <- names(d)[grupos[[i]]]
          tabla <- gt::tab_spanner(tabla, names(grupos)[i], columns = tidyselect::all_of(columnas))
          tabla <- gt::tab_style(tabla, gt::cell_fill(color = colores[i]),
                                  gt::cells_body(columns = tidyselect::all_of(columnas)))
        }
        porcentajes <- names(d)[endsWith(names(d), "_pct")]
        tabla <- gt::fmt_percent(tabla, columns = tidyselect::all_of(porcentajes), decimals = 1)
        tabla <- gt::sub_missing(tabla, missing_text = "")
        gt::tab_style(tabla, gt::cell_text(weight = "bold"), gt::cells_body(rows = 13L))
      })
    } else {
      output$seguimiento <- renderUI({
        d <- seguimiento()
        grupos <- .presupuesto_grupos(anio())
        fondos <- c("transparent", rep(colores, lengths(grupos)))
        div(class = "table-responsive", tags$table(class = "table table-sm",
          tags$thead(tags$tr(tags$th(rowspan = 2, "Mes"), lapply(names(grupos), function(x) {
            tags$th(colspan = length(grupos[[x]]), class = "text-center", x)
          })), tags$tr(lapply(.presupuesto_etiquetas[-1L], tags$th))),
          tags$tbody(lapply(seq_len(nrow(d)), function(i) {
            tags$tr(class = if (i == nrow(d)) "font-weight-bold",
                    lapply(seq_along(d), function(j) {
                      valor <- d[[j]][i]
                      etiqueta <- if (is.na(valor)) NULL else if (endsWith(names(d)[j], "_pct")) {
                        paste0(.formato_cantidad(round(100 * valor, 1)), " %")
                      } else if (is.numeric(valor)) .formato_cantidad(round(valor, 2)) else valor
                      tags$td(style = paste0("background-color:", fondos[j]), etiqueta)
                    }))
          }))))
      })
    }
    output$selector_dimension <- renderUI({
      req(length(dimensiones()))
      racafeForms::racafeInputSelect(session$ns("dimension"), "Dimensión", dimensiones(), uppercase = FALSE)
    })
    output$selector_estado <- renderUI({
      estados <- sort(unique(lineas()$Estado))
      racafeForms::racafeInputSelect(session$ns("estado"), "Estado registrado", estados,
                                    empty_label = "Todos", uppercase = FALSE)
    })
    output$auditoria <- renderUI({
      d <- lineas()
      if (is.null(d)) return(.nota("La publicación de pedidos no está disponible."))
      total <- sum(d[["Sacos registrados"]])
      .nota_pie_crm(c(
        if (hay_ejecucion()) "Fuente del presupuesto · Embarques efectivos conciliados por lote." else
          "Fuente del presupuesto · Sacos programados en las líneas de pedido.",
        sprintf("%s pedidos y %s líneas en el año o sin mes programado.", length(unique(d$Pedido)), nrow(d)),
        sprintf("Sacos registrados · %s", if (is.na(total)) "Pendiente por pesos faltantes" else format(round(total, 2))),
        sprintf("Líneas sin mes · %s. Líneas sin peso válido · %s.",
                sum(is.na(d[["Mes programado"]])), sum(is.na(d[["Sacos registrados"]]))),
        "La publicación valida que el identificador del pedido y la línea sean únicos."
      ))
    })
    output$alertas <- renderUI({
      d <- incidencias()
      req(!is.null(d))
      .nota(sprintf("%s líneas sin mes programado y %s sin peso neto válido. El detalle se descarga en Auditoría.",
                    sum(is.na(d[["Mes programado"]])), sum(is.na(d[["Sacos registrados"]]))))
    })
    tablas <- list(incidencias = incidencias, calendario = calendario, dimensiones = por_dimension, detalle = detalle)
    for (clave in names(tablas)) local({
      id_tabla <- clave
      datos <- tablas[[id_tabla]]
      if (.presupuesto_vancouver()) {
        modulo <- racafeModulos::TablaVancouverServer(id_tabla, data = reactive(datos() %||% data.frame()),
          id_col = if (id_tabla == "dimensiones") "Programación",
          modo_seleccion = if (id_tabla == "detalle" && is.function(abrir_pedido)) "fila" else "ninguno",
          searchable = id_tabla != "calendario", sortable = id_tabla != "calendario",
          descargable = requireNamespace("writexl", quietly = TRUE),
          nombre_archivo = reactive(sprintf("presupuesto-%s-%s", id_tabla, anio())))
        if (id_tabla == "detalle" && is.function(abrir_pedido)) observeEvent(modulo$seleccion(), {
          abrir_pedido(modulo$seleccion()$fila$Pedido)
          modulo$limpiar()
        })
      } else {
        .tabla_server(id_tabla, datos, output)
        if (requireNamespace("writexl", quietly = TRUE)) {
          .presupuesto_excel(id_tabla, datos, output, anio, session$ns)
        }
      }
    })
    if (requireNamespace("writexl", quietly = TRUE)) {
      excel_seguimiento <- reactive({
        tabla <- seguimiento()
        for (grupo in names(.presupuesto_grupos(anio()))) {
          columnas <- .presupuesto_grupos(anio())[[grupo]]
          names(tabla)[columnas] <- paste(grupo, .presupuesto_etiquetas[columnas], sep = " · ")
        }
        tabla
      })
      .presupuesto_excel("seguimiento", excel_seguimiento, output, anio, session$ns)
    }
    if (requireNamespace("plotly", quietly = TRUE)) {
      grafico <- function(volumen, etiqueta) {
        validate(need(any(is.finite(volumen)), "Sin sacos disponibles para graficar."))
        visibles <- is.finite(volumen)
        color <- .presupuesto_colores("#DA291C")
        p <- plotly::plot_ly(x = .presupuesto_meses[visibles], y = volumen[visibles], type = "bar",
                             name = etiqueta, marker = list(color = color),
                             hovertemplate = .plotly_hover_crm("%{x}", etiqueta, "%{y:,.0f}"))
        tema <- if (.disponible_api("racafeGraph", "tema_racafe_plotly")) racafeGraph::tema_racafe_plotly()
        ejes <- list(xaxis = list(title = "", type = "category", categoryorder = "array",
                                      categoryarray = .presupuesto_meses, tickvals = .presupuesto_meses,
                                      ticktext = .meses_abreviados_crm, range = c(-0.5, 11.5)),
                       yaxis = list(title = "Sacos de 70 kg", rangemode = "tozero"))
        p <- do.call(plotly::layout, c(list(p = p), utils::modifyList(tema %||% list(), ejes)))
        plotly::config(p, displayModeBar = FALSE)
      }
      etiqueta <- reactive(if (hay_ejecucion()) "Sacos ejecutados" else "Sacos programados")
      output$ejecutados <- plotly::renderPlotly(grafico(presupuesto()$mensual, etiqueta()))
      output$acumulados <- plotly::renderPlotly({
        valores <- presupuesto()$acumulado
        valores[!is.finite(presupuesto()$mensual)] <- NA_real_
        grafico(valores, paste(etiqueta(), "acumulados"))
      })
    }
    cumplimiento
  })
}
