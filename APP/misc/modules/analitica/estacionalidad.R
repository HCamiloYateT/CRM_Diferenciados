# Estacionalidad y pronóstico de sacos: vista ----

.sea_matrices <- c("Sacos, promedio por mes" = "sacos", "Participación del mes en el año" = "parte",
                   "Índice estacional" = "indice")
.sea_fechas <- c("Fecha de factura" = "factura", "Fecha de creación del pedido" = "creacion",
                 "Fecha de embarque" = "embarque")
.sea_filas <- c("Región" = "region", "Cliente" = "Cliente", "Asesor" = "Responsable", "Año" = "anio")
.sea_cajas <- c(`Sacos del año` = "weight-hanging", `Pronóstico restante` = "chart-line",
                `Cierre anual esperado` = "flag-checkered", Presupuesto = "bullseye",
                `Cumplimiento a la fecha` = "percent", `Brecha esperada` = "arrows-left-right",
                `Fuerza estacional` = "calendar-days", `Error del pronóstico` = "ruler")
.sea_metodologia <- list(
  .concepto("Sacos según", "La fecha de factura usa los sacos cerrados del PyG. La de creación y la de embarque usan",
            "los sacos de los pedidos vigentes: en el día en que se crearon o en su mes de embarque pactado. Los",
            "embarques posteriores a la fecha de corte no entran en la historia."),
  .concepto("Historia", "Sacos de 70 kg por mes, solo con meses terminados. Un mes sin registros vale cero desde la",
            "primera compra."),
  .concepto("Índice estacional", "12 × sacos del mes ÷ total del año, promediado entre los años completos con total",
            "positivo."),
  .concepto("Fuerza estacional", "1 − varianza del residuo ÷ varianza de (estacionalidad + residuo), con",
            "descomposición STL. Necesita 36 meses."),
  .concepto("Modelos", "Último mes, promedios, mismo mes del año anterior, demanda intermitente (TSB), suavizado",
            "exponencial (ETS), descomposición (STL) y autorregresivo (ARIMA), según los meses de historia y los",
            "meses sin compras."),
  .concepto("Selección", "Se repite el pronóstico en hasta 8 fechas pasadas, solo con lo conocido entonces, y gana el",
            "de menor error medio."),
  .concepto("Banda del 80 %", "± 1,28 × error típico de esas pruebas en cada mes. La del cierre usa errores",
            "acumulados; no se suman los límites de cada mes."),
  .concepto("Clientes y regiones", "Cada cliente tiene su pronóstico, con modelos simples, y se ajusta en proporción",
            "para que la suma sea la del total. Las regiones suman a sus clientes."),
  .concepto("Cierre anual", "Meses terminados + mes en curso y restantes. En el mes en curso se usa lo mayor entre lo",
            "ya registrado y el pronóstico."),
  .concepto("Brecha", "Cierre anual esperado − presupuesto oficial del año."),
  .concepto("Error ponderado", "Suma de errores absolutos ÷ suma de sacos reales."),
  .concepto("Error relativo", "Error medio ÷ error de repetir el mismo mes del año anterior. Menor que 1, lo mejora."))
.sea_glosario <- list(
  .concepto("Índice de 1", "El mes vende lo mismo que un mes promedio del año. 1,3 es 30 % más; 0,7, 30 % menos."),
  .concepto("Estacionalidad", "Patrón que se repite cada año. Crecer o comprar una sola vez no es estacionalidad."),
  .concepto("Calidad del pronóstico", "Buena: error ponderado menor de 30 %. Aceptable: menor de 60 %. Baja: desde",
            "60 %. Sin validar: no hay historia para probarlo."),
  .concepto("Clientes nuevos", "Con menos de 12 meses se usa un promedio reciente; no se les inventa un patrón."),
  .concepto("Presupuesto", "El oficial, por cliente y año. No se reparte por meses porque no viene así."))

# Interfaz: patrón del año, pronóstico y regiones, con el detalle por cliente en un modal.
EstacionalidadUI <- function(id) {
  ns <- NS(id)
  hoy <- .HoyProductos()
  patron <- tagList(
    .titulo_seccion("Sacos por mes del año", div(class = "d-flex flex-wrap", style = "gap:8px;",
      .ana_control(ns, "filas", NULL, .sea_filas, empty = FALSE),
      .ana_control(ns, "matriz", NULL, .sea_matrices, empty = FALSE)),
      "Promedio de los años completos; en clientes, los 20 de más sacos. Haga clic en una fila para ver sus clientes.",
      lectura = list(
        .concepto("Participación", "Qué parte de las compras del año cae en ese mes; lo parejo es 8,3 %."),
        .concepto("Índice", "En rojo, meses por encima del promedio; en gris oscuro, por debajo."),
        .concepto("Cuidado", "Con uno o dos años, o pocas compras, el patrón puede ser casualidad."),
        .concepto("Al pasar el cursor", "La fila, el mes y la medida elegida."))),
    .prosp_grafica_ui(ns("mapa"), 460),
    fluidRow(
      .ana_mitad(.titulo_seccion("Año típico", lectura = list(
        .concepto("Línea roja", "Índice promedio de cada mes."),
        .concepto("Líneas grises", "El menor y el mayor índice de los años. Muy separadas: el patrón no es estable."),
        .concepto("Línea de 1", "Mes promedio."),
        .concepto("Al pasar el cursor", "El mes y sus índices: promedio, menor y mayor."))),
        .prosp_grafica_ui(ns("perfil"), 340)),
      .ana_mitad(.titulo_seccion("Detalle del año típico", metodologia = list(
        .concepto("Para qué sirve", "Muestra cuánto se vende en cada mes de un año normal, con los años completos."),
        .concepto("Promedio", "Sacos del mes, en promedio entre los años."),
        .concepto("Mediana", "El valor central entre los años. Si se aleja del promedio, hubo un año atípico."),
        .concepto("Desviación", "Cuánto cambia ese mes de un año a otro, en sacos. Entre más alta, menos confiable."),
        .concepto("% del año", "Parte de los sacos del año que cae en ese mes. Un mes parejo tiene 8,3 %."),
        .concepto("Frente a mes promedio", "Sacos del mes ÷ sacos de un mes promedio (índice estacional). 1,30 es",
                  "30 % más que un mes promedio; 0,70 es 30 % menos; 1 es igual."),
        .concepto("Años sobre promedio", "En cuántos años el mes superó al mes promedio. Si son casi todos, el",
                  "patrón se repite."))), .prosp_tabla_ui(ns("tabla_perfil"), searchable = FALSE))))
  pronostico <- tagList(
    .titulo_seccion("Historia y pronóstico", descripcion = "Últimos 36 meses. La zona sombreada es la banda del 80 %."),
    .prosp_grafica_ui(ns("serie"), 340),
    fluidRow(
      .ana_mitad(.titulo_seccion("Acumulado del año", lectura = list(
        .concepto("Grafito", "Lo ya registrado en meses terminados."), .concepto("Rojo", "Lo que falta, pronosticado."),
        .concepto("Líneas punteadas", "Año anterior y, si está publicado, el presupuesto del año."),
        .concepto("Al pasar el cursor", "El mes y los sacos acumulados hasta ese mes."))),
        .prosp_grafica_ui(ns("acumulado"), 320)),
      .ana_mitad(.titulo_seccion("Pronóstico por mes"), .prosp_tabla_ui(ns("tabla_meses"), searchable = FALSE))),
    .titulo_seccion("Comparación de modelos", descripcion = "Error en fechas pasadas. Se usa el primero."),
    .prosp_tabla_ui(ns("modelos"), searchable = FALSE), uiOutput(ns("nota_modelos")))
  div(class = "crm-vista", .ana_encabezado(ns, .vistas[[id]]$titulo),
      fluidRow(.ana_elegir(ns, "fuente", "Sacos según", .sea_fechas, empty = FALSE),
               .ana_columna(racafeForms::racafeInputDate("corte", "Fecha de corte", value = hoy, max = hoy, ns = ns)),
               .ana_elegir(ns, "historia", "Historia", c("Toda" = "0", "24 meses" = "24", "36 meses" = "36",
                                                         "60 meses" = "60"), empty = FALSE),
               .ana_elegir(ns, "horizonte", "Horizonte", c("3 meses" = "3", "6 meses" = "6", "12 meses" = "12"),
                           selected = "6", empty = FALSE)),
      uiOutput(ns("estado")),
      .titulo_seccion("Indicadores", .boton(ns("ver_todos"), "Ver clientes", "table-list"),
                      metodologia = .sea_metodologia, glosario = .sea_glosario), uiOutput(ns("kpis")),
      racafeForms::racafeTabs(id = ns("seccion"), engine = "bs4dash", tabPanel("Estacionalidad", patron),
                              tabPanel("Pronóstico", pronostico),
                              tabPanel("Regiones", tagList(
                                .titulo_seccion("Por región", descripcion = "Haga clic para ver sus clientes."),
                                .prosp_tabla_ui(ns("regiones"), searchable = FALSE)))))
}

# Servidor: el total se pronostica con todos los modelos y los clientes se ajustan a él.
Estacionalidad <- function(id, datos, publicaciones, consultar) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    elegido <- .ana_modal(session)
    clientes <- reactive({
      d <- datos$clientes()
      d$Segmento <- datos$segmento(d$PerCod)
      d
    })
    corte <- reactive({
      fecha <- .dp_fecha(as.character(input$corte))
      validate(need(length(fecha) == 1L && !is.na(fecha), "Elija la fecha de corte."))
      min(fecha, datos$corte())
    })
    observeEvent(input$restablecer, {
      racafeForms::racafeUpdateDate(session, "corte", value = .HoyProductos())
      iniciales <- c(fuente = "factura", historia = "0", horizonte = "6")
      for (campo in names(iniciales)) racafeForms::racafeUpdateSelect(session, campo, selected = iniciales[[campo]])
    })
    # Series ----
    sacos <- reactive({
      x <- if (req(input$fuente) == "factura") datos$ventas()[c("PerCod", "fecha", "sacos")] else {
        d <- datos$base()$contratos
        fecha <- if (input$fuente == "creacion") d$creacion else .dp_fecha(paste0(d$mes_embarque, "-01"))
        data.frame(PerCod = d$PerCod, fecha = fecha, sacos = d$sacos)
      }
      x <- x[which(x$PerCod %in% clientes()$PerCod & x$fecha <= corte() & is.finite(x$sacos)), , drop = FALSE]
      validate(need(nrow(x) > 0L, "Sin sacos registrados para los filtros activos."))
      x
    })
    cerrado <- reactive(.sea_cerrado(corte()))
    matriz <- reactive({
      x <- sacos()
      x$mes <- format(x$fecha, "%Y-%m")
      x <- x[x$mes <= format(cerrado(), "%Y-%m"), , drop = FALSE]
      if (req(input$historia) != "0") {
        x <- x[x$fecha >= lubridate::add_with_rollback(cerrado(), -lubridate::period(as.integer(input$historia) - 1L,
                                                                                    "months")), , drop = FALSE]
      }
      validate(need(nrow(x) > 0L && min(x$mes) < format(cerrado(), "%Y-%m"), "Se necesitan dos meses terminados."))
      m <- .sea_matriz(x$PerCod, x$mes, x$sacos, .sea_calendario(as.Date(paste0(min(x$mes), "-01")), cerrado()))
      m[rowSums(m != 0) > 0, , drop = FALSE]
    })
    total <- reactive(colSums(matriz()))
    # El pronóstico llega siempre a diciembre para poder calcular el cierre del año.
    futuros <- reactive({
      primero <- seq(cerrado(), by = "month", length.out = 2L)[2L]
      n <- max(as.integer(req(input$horizonte)), 13L - as.integer(format(primero, "%m")))
      format(seq(primero, by = "month", length.out = n), "%Y-%m")
    })
    anio <- reactive(substr(futuros()[1L], 1L, 4L))
    del_anio <- reactive(substr(futuros(), 1L, 4L) == anio())
    # Ajustar los modelos toma unos segundos: el resultado se guarda y lo comparten las sesiones con la misma serie.
    pronostico <- bindCache(reactive(.sea_pronosticar(total(), length(futuros()))), total(), length(futuros()))
    # Lo ya registrado del mes en curso es un mínimo para su pronóstico.
    en_curso <- function(codigos) {
      x <- sacos()[format(sacos()$fecha, "%Y-%m") == futuros()[1L], , drop = FALSE]
      .ana_sumar(x$PerCod, x$sacos, codigos)
    }
    previsto <- reactive({
      x <- pronostico()$punto
      x[1L] <- max(x[1L], sum(en_curso(unique(sacos()$PerCod))))
      x
    })
    presupuesto <- reactive({
      d <- .tabla_fuente(publicaciones(), "presupuesto")
      if (!all(c("anio", "PerCod", "sacos") %in% names(d))) return(NULL)
      d <- d[which(d$anio == as.integer(anio()) & d$PerCod %in% clientes()$PerCod), , drop = FALSE]
      if (nrow(d)) data.frame(PerCod = d$PerCod, sacos = .presupuesto_numero(d, "sacos"))
    })
    meta <- reactive(if (is.null(presupuesto())) NA_real_ else .presupuesto_suma(presupuesto()$sacos))
    acumulado_anio <- function(m, a) rowSums(m[, substr(colnames(m), 1L, 4L) == a, drop = FALSE])
    real_anio <- reactive(sum(acumulado_anio(matriz(), anio())))
    cierre <- reactive(real_anio() + sum(previsto()[del_anio()]))
    output$estado <- renderUI({
      tags$small(class = "text-muted", paste0(ncol(matriz()), " meses de historia, hasta ",
        .etiquetas_mes_crm(c(format(cerrado(), "%Y-%m"), "2000-01"))[1L], " · ", nrow(matriz()),
        " clientes con compras · Modelo del total: ", pronostico()$modelo))
    })
    # Indicadores ----
    .ana_cajas(output, ns, "kpis", .sea_cajas, reactive({
      n <- function(v) .presupuesto_formato(v, "entero")
      p <- function(v) .presupuesto_formato(v, "percent")
      anterior <- sum(acumulado_anio(matriz(), as.character(as.integer(anio()) - 1L)))
      restantes <- sum(del_anio())
      banda <- pronostico()$banda_acumulada[restantes]
      fuerza <- .sea_fuerza(total())
      con_meta <- is.finite(meta()) && meta() > 0
      calidad <- pronostico()$error
      list(c(n(real_anio()), n(sum(previsto()[del_anio()])), n(cierre()), if (con_meta) n(meta()) else "N/D",
             if (con_meta) p(real_anio() / meta()) else "N/D", if (con_meta) n(cierre() - meta()) else "N/D",
             .presupuesto_formato(fuerza, "unit"), p(calidad)),
           c(paste(anio(), "· meses terminados"),
             paste(restantes, if (restantes == 1L) "mes" else "meses", "por cerrar"),
             if (is.finite(banda)) paste("Entre", n(max(real_anio(), cierre() - banda)), "y", n(cierre() + banda)) else
               "Sin historia para la banda",
             if (con_meta) paste("Oficial de", anio()) else paste("Sin presupuesto oficial de", anio()),
             if (con_meta) "Sacos del año ÷ presupuesto" else paste("Año anterior:", n(anterior)),
             if (con_meta) "Cierre esperado − presupuesto" else
               paste("Frente al año anterior:", n(cierre() - anterior)),
             if (is.na(fuerza)) "Se necesitan 36 meses" else
               c("Débil", "Media", "Fuerte: el patrón se repite")[findInterval(fuerza, c(0, 0.3, 0.6))],
             paste0(.sea_calidad(calidad), " · error ponderado en ", pronostico()$cortes, " pruebas")))
    }))
    observeEvent(input$ver_todos, elegido$fijar("Clientes", por_cliente()$PerCod))
    # Estacionalidad ----
    grupo <- reactive({
      campo <- req(input$filas)
      if (campo == "anio") return(NULL)
      x <- clientes()[[campo]][match(rownames(matriz()), clientes()$PerCod)]
      replace(x, is.na(x), "Sin registrar")
    })
    por_mes <- reactive({
      m <- matriz()
      if (input$filas == "anio") {
        x <- .sea_matriz(substr(colnames(m), 1L, 4L), substr(colnames(m), 6L, 7L), total(), sprintf("%02d", 1:12))
        # Un mes fuera de la historia no es un cero.
        existe <- outer(rownames(x), sprintf("%02d", 1:12), paste, sep = "-") %in% colnames(m)
        x[!existe] <- NA
        x <- x[rev(seq_len(nrow(x))), , drop = FALSE]
        colnames(x) <- .sea_meses
        return(x)
      }
      anios <- .sea_completos(colnames(m))
      validate(need(length(anios) > 0L, "Se necesita un año completo de historia."))
      grupos <- rowsum(m, grupo())
      grupos <- grupos[order(-rowSums(grupos)), , drop = FALSE]
      grupos <- grupos[seq_len(min(20L, nrow(grupos))), , drop = FALSE]
      t(apply(grupos, 1L, function(y) {
        p <- .sea_perfil(y, colnames(m))
        if (is.null(p)) return(rep(NA_real_, 12L))
        switch(req(input$matriz), sacos = p$Promedio, parte = p$Participacion, indice = p$Indice)
      }))
    })
    output$mapa <- plotly::renderPlotly({
      m <- por_mes()
      medida <- req(input$matriz)
      if (input$filas == "anio" && medida != "sacos") {
        parte <- m / rowSums(m)
        m <- if (medida == "indice") 12 * parte else parte
      }
      m <- m[rowSums(!is.na(m)) > 0, , drop = FALSE]
      validate(need(nrow(m) > 0L, "Se necesita un año completo de historia."))
      dimnames(m) <- list(htmltools::htmlEscape(strtrim(rownames(m), 26L)), .sea_meses)
      .ana_clicable(.ana_mapa(m, c(x = "Mes", y = names(.sea_filas)[.sea_filas == input$filas]),
                              c(sacos = "entero", parte = "percent", indice = "unit")[[medida]],
                              paste0(names(.sea_matrices)[.sea_matrices == medida], ":"), 460,
                              centro = if (medida == "indice") 1), ns("mapa"))
    })
    .ana_clic(session, "mapa", function(punto) {
      if (input$filas == "anio") return(invisible(NULL))
      m <- por_mes()
      nombre <- rownames(m)[rowSums(!is.na(m)) > 0][unlist(punto$pointNumber)[1L] + 1L]
      elegido$fijar(nombre, rownames(matriz())[grupo() == nombre])
    })
    perfil <- reactive({
      x <- .sea_perfil(total(), colnames(matriz()))
      validate(need(!is.null(x), "Se necesita un año completo de historia."))
      x
    })
    output$perfil <- plotly::renderPlotly({
      m <- as.matrix(perfil()[c("Indice", "Minimo", "Maximo")])
      dimnames(m) <- list(.sea_meses, c("Índice promedio", "Menor de los años", "Mayor de los años"))
      p <- .ana_lineas(m, c(`Índice promedio` = .ana_colores[["rojo"]], `Menor de los años` = .ana_colores[["claro"]],
                            `Mayor de los años` = .ana_colores[["gris"]]), "unit", alto = 340)
      plotly::layout(p, shapes = list(list(type = "line", x0 = 0, x1 = 1, xref = "paper", y0 = 1, y1 = 1,
                                           line = list(color = "#6B7280", dash = "dot"))))
    })
    .ana_tabla("tabla_perfil", reactive({
      x <- perfil()
      x$Estable <- paste(x$Altos, "de", x$Anios)
      x
    }), c(Mes = "Mes", Promedio = "Promedio", Participacion = "% del año", Indice = "Frente a mes promedio",
          Estable = "Años sobre promedio", Mediana = "Mediana", Desviacion = "Desviación"),
      c(Promedio = "entero", Mediana = "entero", Desviacion = "entero", Participacion = "percent", Indice = "unit"),
      id_col = "Mes", searchable = FALSE, nombre_archivo = "estacionalidad_perfil")
    # Pronóstico ----
    visibles <- reactive(seq_len(as.integer(req(input$horizonte))))
    output$serie <- plotly::renderPlotly({
      y <- utils::tail(total(), 36L)
      i <- visibles()
      meses <- as.Date(paste0(c(names(y), futuros()[i]), "-01"))
      pasado <- meses[seq_along(y)]
      # El pronóstico arranca en el último mes real para que la línea no se corte.
      x <- c(utils::tail(pasado, 1L), meses[-seq_along(y)])
      valor <- c(utils::tail(y, 1L), previsto()[i])
      banda <- c(0, pronostico()$banda[i])
      n <- function(v) vapply(v, .presupuesto_formato, character(1), "entero")
      p <- plotly::plot_ly(height = 340)
      if (all(is.finite(banda))) {
        p <- plotly::add_ribbons(p, x = x, ymin = pmax(0, valor - banda), ymax = valor + banda, name = "Banda del 80 %",
          line = list(width = 0), fillcolor = plotly::toRGB(.ana_colores[["rojo"]], 0.12), hoverinfo = "skip")
      }
      p <- plotly::add_trace(p, x = pasado, y = as.numeric(y), name = "Real", type = "scatter", mode = "lines+markers",
        line = list(color = .ana_colores[["grafito"]], width = 2), marker = list(color = .ana_colores[["grafito"]],
        size = 5), text = n(y), hovertemplate = "%{x|%B %Y}<br><b>Real</b> %{text}<extra></extra>")
      p <- plotly::add_trace(p, x = x, y = valor, name = "Pronóstico", type = "scatter", mode = "lines+markers",
        line = list(color = .ana_colores[["rojo"]], width = 2, dash = "dash"),
        marker = list(color = .ana_colores[["rojo"]], size = c(0, rep(6, length(i)))),
        text = paste0(n(valor), " (", n(pmax(0, valor - banda)), " a ", n(valor + banda), ")"),
        hovertemplate = "%{x|%B %Y}<br><b>Pronóstico</b> %{text}<extra></extra>")
      .presupuesto_plot(p, list(hovermode = "closest", showlegend = TRUE, margin = list(l = 60, b = 70),
        legend = list(orientation = "h", y = -0.2), xaxis = list(title = "", tickformat = "%b %Y"),
        yaxis = list(title = "Sacos", rangemode = "tozero")))
    })
    output$acumulado <- plotly::renderPlotly({
      real <- total()[substr(names(total()), 1L, 4L) == anio()]
      anterior <- total()[substr(names(total()), 1L, 4L) == as.character(as.integer(anio()) - 1L)]
      # Si la historia empieza a mitad del año, los meses anteriores no aparecen.
      meses <- c(names(real), futuros()[del_anio()])
      m <- cbind(Real = c(cumsum(real), 0 * previsto()[del_anio()]),
                 Pronóstico = c(0 * real, real_anio() + cumsum(previsto()[del_anio()])))
      rownames(m) <- .etiquetas_mes_crm(meses)
      p <- .ana_apiladas(m, c(Real = .ana_colores[["grafito"]], Pronóstico = .ana_colores[["rojo"]]), alto = 320)
      niveles <- c(if (length(anterior) == 12L) c(`Año anterior` = sum(anterior)), if (is.finite(meta())) c(
        Presupuesto = meta()))
      plotly::layout(p, yaxis = list(range = c(0, 1.12 * max(m, niveles))),
        shapes = lapply(unname(niveles), function(v) {
          list(type = "line", x0 = 0, x1 = 1, xref = "paper", y0 = v, y1 = v,
               line = list(color = "#6B7280", dash = "dot"))
        }), annotations = lapply(names(niveles), function(nombre) {
          list(x = 0, xref = "paper", xanchor = "left", y = niveles[[nombre]], yshift = 9, showarrow = FALSE,
               text = paste0(nombre, ": ", .presupuesto_formato(niveles[[nombre]], "entero")),
               font = list(size = 11, color = "#6B7280"))
        }))
    })
    .ana_tabla("tabla_meses", reactive({
      i <- visibles()
      previo <- total()[match(paste0(as.integer(substr(futuros()[i], 1L, 4L)) - 1L, substr(futuros()[i], 5L, 7L)),
                              names(total()))]
      x <- data.frame(Grupo = .etiquetas_mes_crm(futuros()[i]), Pronostico = previsto()[i],
                      Minimo = pmax(0, previsto()[i] - pronostico()$banda[i]),
                      Maximo = previsto()[i] + pronostico()$banda[i], Anterior = unname(previo))
      suma <- sum(x$Pronostico)
      ancho <- pronostico()$banda_acumulada[length(i)]
      rbind(x, data.frame(Grupo = "TOTAL", Pronostico = suma, Minimo = max(0, suma - ancho), Maximo = suma + ancho,
                          Anterior = sum(x$Anterior)))
    }), c(Grupo = "Mes", Pronostico = "Pronóstico", Minimo = "Mínimo probable", Maximo = "Máximo probable",
          Anterior = "Un año antes"),
      c(Pronostico = "entero", Minimo = "entero", Maximo = "entero", Anterior = "entero"), searchable = FALSE,
      nombre_archivo = "pronostico_mensual")
    .ana_tabla("modelos", reactive(pronostico()$comparacion),
      c(Modelo = "Modelo", MAE = "Error medio (sacos)", WAPE = "Error ponderado", MASE = "Error relativo",
        Sesgo = "Sesgo"),
      c(MAE = "entero", WAPE = "percent", MASE = "unit", Sesgo = "percent"), id_col = "Modelo", searchable = FALSE,
      nombre_archivo = "pronostico_modelos")
    output$nota_modelos <- renderUI({
      p <- pronostico()
      .nota_pie_crm(if (p$cortes) paste0("Probados en ", p$cortes, " fechas pasadas con ", length(futuros()),
        " meses de horizonte. La banda del 80 % cubrió el ", .presupuesto_formato(p$cobertura, "percent"),
        " de los meses de prueba.") else "Todavía no hay historia suficiente para probar los modelos.")
    })
    # Clientes ----
    por_cliente <- reactive({
      h <- length(futuros())
      x <- .sea_por_cliente(matriz(), pronostico()$punto, h, clientes()$PerCod[clientes()$descartado])
      m <- matriz()[x$PerCod, , drop = FALSE]
      # Quien compró por primera vez en el mes en curso todavía no tiene historia y no aparece.
      x$Total <- rowSums(x$Previsto[, visibles(), drop = FALSE])
      x$Minimo <- pmax(0, x$Total - x$Banda)
      x$Maximo <- x$Total + x$Banda
      x$Sacos <- rowSums(m)
      x$Ultimo <- colnames(m)[apply(m > 0, 1L, function(v) if (any(v)) max(which(v)) else NA_integer_)]
      x$Real <- acumulado_anio(m, anio())
      restante <- x$Previsto[, del_anio(), drop = FALSE]
      restante[, 1L] <- pmax(restante[, 1L], en_curso(x$PerCod))
      x$Cierre <- x$Real + rowSums(restante)
      x$Presupuesto <- if (is.null(presupuesto())) NA_real_ else
        presupuesto()$sacos[match(x$PerCod, presupuesto()$PerCod)]
      x$Brecha <- x$Cierre - x$Presupuesto
      x$Calidad <- ifelse(x$Modelo == "Descartado", "No aplica", .sea_calidad(x$Error))
      x$Pico <- apply(m, 1L, function(y) {
        p <- .sea_perfil(y, colnames(m))
        if (is.null(p)) NA_character_ else paste0(p$Mes[which.max(p$Indice)], " (",
                                                 .presupuesto_formato(max(p$Indice), "unit"), ")")
      })
      cbind(x, clientes()[match(x$PerCod, clientes()$PerCod), setdiff(names(clientes()), "PerCod")])
    })
    regiones <- .ana_tabla("regiones", reactive({
      x <- .prosp_agrupar(por_cliente(), por_cliente()$region, function(x) {
        metas <- if (any(is.finite(x$Presupuesto))) sum(x$Presupuesto, na.rm = TRUE) else NA_real_
        data.frame(Clientes = nrow(x), Sacos = sum(x$Sacos), Total = sum(x$Total), Real = sum(x$Real),
                   Cierre = sum(x$Cierre), Presupuesto = metas, Brecha = sum(x$Cierre) - metas)
      })
      x[order(x$Grupo == "TOTAL", -x$Total), , drop = FALSE]
    }), reactive(c(Grupo = "Región", Clientes = "Clientes", Sacos = "Sacos de la historia",
                   Total = paste("Pronóstico,", input$horizonte, "meses"), Real = paste("Sacos", anio()),
                   Cierre = "Cierre anual esperado", Presupuesto = "Presupuesto", Brecha = "Brecha esperada")),
      c(Clientes = "entero", Sacos = "entero", Total = "entero", Real = "entero", Cierre = "entero",
        Presupuesto = "entero", Brecha = "entero"), modo_seleccion = "fila", searchable = FALSE,
      nombre_archivo = "pronostico_regiones")
    observeEvent(regiones$seleccion(), {
      region <- regiones$seleccion()$fila$Grupo
      regiones$limpiar()
      x <- replace(por_cliente()$region, is.na(por_cliente()$region), "Sin registrar")
      elegido$fijar(if (region == "TOTAL") "Clientes" else region,
                    por_cliente()$PerCod[region == "TOTAL" | x == region])
    })
    # Una columna por mes del horizonte, para exportar el detalle mensual.
    detalle <- reactive({
      x <- elegido$aplicar(por_cliente())
      x[paste0("m", visibles())] <- as.data.frame(unclass(x$Previsto)[, visibles(), drop = FALSE])
      x$Previsto <- NULL
      x[order(-x$Total, -x$Sacos), , drop = FALSE]
    })
    tabla <- .ana_tabla("detalle", detalle, reactive(c(PerCod = "Código", Cliente = "Cliente", region = "Región",
      Responsable = "Asesor", Segmento = "Segmento RFMV", Historia = "Meses de historia",
      ConVentas = "Meses con ventas", Ultimo = "Último mes con ventas", Sacos = "Sacos de la historia",
      Pico = "Mes más alto (índice)", Modelo = "Modelo", Calidad = "Calidad", Total = "Pronóstico total",
      Minimo = "Mínimo probable", Maximo = "Máximo probable",
      stats::setNames(.etiquetas_mes_crm(futuros()[visibles()]), paste0("m", visibles())),
      Real = paste("Sacos", anio()), Cierre = "Cierre anual esperado", Presupuesto = "Presupuesto",
      Brecha = "Brecha esperada")),
      reactive({
        numeros <- c("Historia", "ConVentas", "Sacos", "Total", "Minimo", "Maximo", paste0("m", visibles()), "Real",
                     "Cierre", "Presupuesto", "Brecha")
        stats::setNames(rep("entero", length(numeros)), numeros)
      }), id_col = "PerCod", modo_seleccion = "fila", nombre_archivo = "pronostico_clientes")
    observeEvent(tabla$seleccion(), {
      codigo <- tabla$seleccion()$fila$PerCod
      tabla$limpiar()
      x <- por_cliente()[por_cliente()$PerCod == codigo, , drop = FALSE]
      abierto(codigo)
      dato <- function(etiqueta, valor) racafeForms::racafeInfoItem(etiqueta, valor, empty = "Sin dato")
      showModal(racafeForms::racafeModalDetail(title = "Pronóstico del cliente", size = "subventana1",
        easy_close = TRUE, .titulo_dato(.cliente_etiqueta(codigo, x$Cliente)),
        racafeForms::racafeInfoGrid(columns = 4, dato("Modelo", x$Modelo), dato("Calidad", x$Calidad),
          dato("Meses con ventas", paste(x$ConVentas, "de", x$Historia)), dato("Mes más alto (índice)", x$Pico),
          dato(paste("Pronóstico,", input$horizonte, "meses"), .ana_texto(x$Total, "entero")),
          dato("Rango del 80 %", if (is.finite(x$Banda)) paste(.ana_texto(x$Minimo, "entero"), "a",
                                                               .ana_texto(x$Maximo, "entero"))),
          dato("Cierre anual esperado", .ana_texto(x$Cierre, "entero")),
          dato("Presupuesto", if (is.finite(x$Presupuesto)) .ana_texto(x$Presupuesto, "entero") else "N/D")),
        .titulo_seccion("Sacos por mes"), .prosp_grafica_ui(ns("ficha"), 280),
        .titulo_seccion("Año típico", descripcion = "Índice estacional: 1 es un mes promedio."),
        .prosp_grafica_ui(ns("ficha_perfil"), 220),
        div(class = "d-flex flex-wrap", style = "gap:8px;", elegido$boton(),
            .boton(ns("consultar"), "Consulta por cliente", "user"))))
    })
    abierto <- reactiveVal(NULL)
    output$ficha <- plotly::renderPlotly({
      y <- utils::tail(matriz()[req(abierto()), ], 24L)
      p <- por_cliente()$Previsto[por_cliente()$PerCod == abierto(), visibles()]
      m <- cbind(Real = c(y, rep(0, length(p))), Pronóstico = c(rep(0, length(y)), p))
      rownames(m) <- .etiquetas_mes_crm(c(names(y), futuros()[visibles()]))
      plotly::layout(.ana_apiladas(m, c(Real = .ana_colores[["grafito"]], Pronóstico = .ana_colores[["rojo"]]),
                                   alto = 280), xaxis = list(nticks = 10L), legend = list(y = -0.3))
    })
    output$ficha_perfil <- plotly::renderPlotly({
      x <- .sea_perfil(matriz()[req(abierto()), ], colnames(matriz()))
      validate(need(!is.null(x), "Se necesita un año completo de historia."))
      .ana_lineas(matrix(x$Indice, dimnames = list(x$Mes, "Índice")), c(`Índice` = .ana_colores[["rojo"]]), "unit",
                  alto = 220)
    })
    observeEvent(input$consultar, {
      removeModal()
      consultar(abierto())
    })
  })
}
