# Presupuesto en sacos por fecha programada de embarque ----

.presupuesto_lineas <- function(operativo) {
  pedidos <- operativo$pedidos
  lineas <- operativo$lineas_pedido
  if (is.null(pedidos) || is.null(lineas)) return(NULL)

  indice <- match(lineas$pedido_id, pedidos$pedido_id)
  mes <- if ("fecha_embarque_linea" %in% names(lineas)) {
    format(lineas$fecha_embarque_linea, "%Y-%m")
  } else rep(NA_character_, nrow(lineas))
  if ("periodo_cabecera" %in% names(pedidos)) {
    faltantes <- is.na(mes)
    mes[faltantes] <- pedidos$periodo_cabecera[indice[faltantes]]
  }
  mes[!grepl("^[0-9]{4}-(0[1-9]|1[0-2])$", mes)] <- NA_character_
  data.frame(pedido_id = lineas$pedido_id, PerCod = pedidos$PerCod[indice], mes = mes, sacos = lineas$sacos)
}

.presupuesto_mensual <- function(lineas, meses, meses_activos = character()) {
  sacos <- rep(NA_real_, length(meses))
  incluidos <- !length(meses_activos) | meses %in% meses_activos
  if (!is.null(lineas)) {
    sacos[incluidos] <- .dp_agregar(lineas$mes, lineas$sacos, meses[incluidos])
    sacos[incluidos & !meses %in% lineas$mes] <- 0
  }
  data.frame(mes = meses, presupuesto = ifelse(incluidos, 0, NA_real_), sacos = sacos)
}

.PresupuestoCeroUI <- function(id) {
  ns <- NS(id)
  shiny::tagList(
    shiny::fluidRow(lapply(c("meta", "programados", "brecha"), function(clave) {
      shiny::column(4, shiny::uiOutput(ns(clave)))
    })),
    racafeForms::racafePanel(
      title = "Presupuesto mensual de sacos", padding = "compact",
      shiny::div(style = "max-width:180px;",
        racafeForms::racafeInputNumeric("anio", "Año de embarque", value = as.integer(format(.HoyProductos(), "%Y")),
                                        format = "integer", thousand = "", min = 1900, max = 9999, ns = ns)),
      .tabla_ui(ns("mensual")),
      shiny::uiOutput(ns("estado"))
    ),
    if (requireNamespace("plotly", quietly = TRUE)) racafeForms::racafePanel(
      title = "Evolución de los embarques programados", padding = "compact",
      racafeForms::racafeInputSwitch("acumulado", "Vista acumulada", value = FALSE, ns = ns),
      plotly::plotlyOutput(ns("serie_sacos"), height = "300px")
    ),
    shiny::tags$details(class = "mt-3 mb-2",
      shiny::tags$summary("Presupuesto por cliente"), .tabla_ui(ns("clientes"))),
    shiny::tags$details(class = "mt-2",
      shiny::tags$summary("Metodología del presupuesto"),
      racafeForms::racafeNoticeList(c(
        "Los sacos se agrupan por el mes de embarque programado en cada línea del pedido.",
        "Si falta la fecha de una línea, se usa el mes de embarque indicado en la cabecera del pedido.",
        "Los sacos sin mes asignado quedan fuera de la programación mensual.",
        "La programación incluye los pedidos del corte, aunque se hayan creado en un período anterior.",
        "El presupuesto provisional es de cero sacos. La brecha es lo programado menos la meta.",
        "Una meta de cero no permite calcular un porcentaje de cumplimiento."
      ), font_size = 11, text_color = "#495057", accent_color = "#DA291C"))
  )
}

.PresupuestoCeroServer <- function(id, publicaciones, filtros) {
  moduleServer(id, function(input, output, session) {
    datos <- reactive({
      seleccion <- filtros()
      seleccion$periodo <- NULL
      seleccion$embarque <- NULL
      .filtrar_operacional(publicaciones(), seleccion)
    })
    lineas <- reactive(.presupuesto_lineas(datos()))
    mensual <- reactive({
      anio <- input$anio
      req(length(anio) == 1L, is.finite(anio), anio == trunc(anio), anio >= 1900, anio <= 9999)
      meses <- sprintf("%04d-%02d", as.integer(anio), seq_len(12L))
      .presupuesto_mensual(lineas(), meses, filtros()$embarque)
    })
    total <- reactive(.dp_suma(mensual()$sacos[!is.na(mensual()$presupuesto)]))
    .tabla_server("mensual", reactive({
      d <- mensual()
      valores <- rbind(d$presupuesto, d$sacos, d$sacos - d$presupuesto)
      colnames(valores) <- format(as.Date(paste0(d$mes, "-01")), "%m/%Y")
      data.frame(Indicador = c("Presupuesto de sacos", "Sacos programados", "Brecha en sacos"),
                 valores, Total = c(.dp_suma(stats::na.omit(d$presupuesto)), total(), total()), check.names = FALSE)
    }), output)
    .tabla_server("clientes", reactive({
      d <- lineas()
      req(!is.null(d))
      m <- mensual()
      d <- d[d$mes %in% m$mes[!is.na(m$presupuesto)], , drop = FALSE]
      clientes <- unique(d$PerCod)
      sacos <- .dp_agregar(d$PerCod, d$sacos, clientes)
      .etiquetar_clientes(data.frame(PerCod = clientes, Presupuesto = rep(0, length(clientes)),
                                     Programados = sacos, Brecha = sacos), datos()$clientes)
    }), output)
    output$estado <- renderUI({
      d <- lineas()
      if (is.null(d)) return(.nota("No hay datos publicados para consultar la programación.", "muted"))
      m <- mensual()
      if (!any(!is.na(m$presupuesto))) return(.nota("El filtro de embarque no incluye meses de este año.", "muted"))
      sin_fecha <- sum(is.na(d$mes))
      sin_sacos <- sum(d$mes %in% m$mes[!is.na(m$presupuesto)] & is.na(d$sacos))
      tagList(
        if (sin_fecha) .nota(sprintf("Líneas del corte sin mes de embarque asignado: %s.", .formato_cantidad(sin_fecha))),
        if (sin_sacos) .nota("Hay líneas sin conversión a sacos. Los totales correspondientes quedan pendientes.")
      )
    })
    for (clave in c("meta", "programados", "brecha")) local({
      actual <- clave
      titulos <- c(meta = "Presupuesto de sacos", programados = "Sacos programados", brecha = "Brecha en sacos")
      iconos <- c(meta = "bullseye", programados = "ship", brecha = "chart-line")
      if (.disponible_api("racafeModulos", "cajaValor_ui") && .disponible_api("racafeModulos", "cajaValor_server")) {
        output[[actual]] <- renderUI(racafeModulos::cajaValor_ui(session$ns(paste0(actual, "_kpi")),
          texto = titulos[[actual]], icono = iconos[[actual]], mostrar_boton = FALSE, compact = TRUE))
        racafeModulos::cajaValor_server(paste0(actual, "_kpi"), formato = "entero",
          valor_r = reactive(if (actual == "meta") 0 else total()), empty = "—")
      } else {
        output[[actual]] <- renderUI(shiny::div(class = "crm-kpi", shiny::span(titulos[[actual]]),
          shiny::strong(.formato_cantidad(if (actual == "meta") 0 else total()))))
      }
    })
    if (requireNamespace("plotly", quietly = TRUE)) output$serie_sacos <- plotly::renderPlotly({
      d <- mensual()
      validate(need(any(is.finite(d$sacos)), "Sin sacos programados disponibles para graficar."))
      if (isTRUE(input$acumulado)) {
        incluidos <- which(!is.na(d$presupuesto))
        d$sacos[incluidos] <- cumsum(d$sacos[incluidos])
        d$presupuesto[incluidos] <- cumsum(d$presupuesto[incluidos])
      }
      meses <- .formato_fecha_crm(d$mes, mes = TRUE)
      programados <- is.finite(d$sacos)
      previstos <- is.finite(d$presupuesto)
      p <- plotly::plot_ly(x = meses[programados], y = d$sacos[programados], type = "bar",
                           name = "Sacos programados", marker = list(color = "#DA291C"))
      p <- plotly::add_lines(p, x = meses[previstos], y = d$presupuesto[previstos],
                            name = "Presupuesto", line = list(color = "#495057"), inherit = FALSE)
      plotly::layout(p, xaxis = list(title = "", type = "category", categoryorder = "array", categoryarray = meses),
                    yaxis = list(title = "Sacos", rangemode = "tozero"))
    })
  })
}
