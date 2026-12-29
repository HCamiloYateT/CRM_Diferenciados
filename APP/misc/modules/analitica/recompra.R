# Ciclo de compra y riesgo de abandono ----

.rec_colores <- c(`En ritmo` = "#C3C9CF", Vigilancia = "#D8A145", Atrasado = "#97702E", Crítico = "#DA291C")
.rec_sin_historia <- "Historia insuficiente"
.rec_acciones <- c(`En ritmo` = "Mantener el contacto habitual", Vigilancia = "Confirmar la próxima compra",
                   Atrasado = "Contactar y conocer el motivo", Crítico = "Contactar con prioridad",
                   `Historia insuficiente` = "Buscar la siguiente compra")
# Grupos de la curva de recompra.
.rec_dimensiones <- c(.ana_dimensiones, "Segmento RFMV" = "Segmento")
.rec_medidas <- c("Clientes" = "clientes", "Sacos, 12 meses" = "sacos", "Margen, 12 meses (COP millones)" = "margen")
.rec_plazos <- c("Vencida hace más de 90 días", "Vencida hace 31 a 90 días", "Vencida hace 1 a 30 días",
                 "En 0 a 30 días", "En 31 a 60 días", "En 61 a 90 días", "En más de 90 días")
.rec_cajas <- c(`Clientes evaluables` = "users", `Historia insuficiente` = "circle-question",
                Atrasados = "user-clock", `Riesgo alto` = "triangle-exclamation",
                `Atraso relativo, mediana` = "stopwatch", `Próximos pedidos` = "calendar-day",
                `Sacos expuestos` = "weight-hanging", `Margen expuesto` = "coins")
.rec_metodologia <- list(
  .concepto("Ciclo de compra", "Mediana de los días entre fechas de pedido seguidas, dentro de la ventana histórica.",
            "Varios pedidos del mismo día cuentan como una fecha."),
  .concepto("Dispersión", "Mediana de las distancias de cada intervalo al ciclo (MAD)."),
  .concepto("Atraso relativo", "Días sin comprar ÷ ciclo de compra."),
  .concepto("Próxima compra", "Última fecha + ciclo. Si ya pasó se muestra vencida, sin correrla."),
  .concepto("Rango esperado", "Última fecha + los intervalos que dejan por fuera al 10 % más corto y al 10 % más",
            "largo."),
  .concepto("Probabilidad de recompra", "1 − S(r + h) ÷ S(r), donde r son los días sin comprar, h el horizonte y S la",
            "parte de los intervalos que duran más que ese tiempo. S reúne los intervalos de todos los clientes de la",
            "vista, medidos en ciclos de cada uno, y cuenta los que siguen abiertos (Kaplan-Meier)."),
  .concepto("Expuestos", "Sacos y margen de los últimos 12 meses de los clientes atrasados y críticos."),
  .concepto("Error de la probabilidad", "Promedio de (probabilidad − resultado)². Entre más cerca de cero, mejor."))
.rec_glosario <- list(
  .concepto("En ritmo", "Atraso relativo de 1 o menos."), .concepto("Vigilancia", "Mayor que 1 y hasta 1,5."),
  .concepto("Atrasado", "Mayor que 1,5 y hasta 2."), .concepto("Crítico", "Mayor que 2."),
  .concepto(.rec_sin_historia, "Menos de tres fechas de pedido en la ventana: no hay ciclo que medir."),
  .concepto("Baja evidencia", "Tres fechas solo dan dos intervalos."),
  .concepto("Probabilidad de recompra", "Posibilidad de un pedido en los próximos días. No dice si el cliente se fue",
            "para siempre."),
  .concepto("Alerta", "Compara al cliente con su propio ritmo. No es un descarte ni una pérdida segura; los límites",
            "son provisionales."))

# Cálculo ----

# Un renglón por cliente y fecha de pedido vigente.
.rec_fechas <- function(pedidos, corte) {
  d <- pedidos[which(pedidos$estado_original == "A" & !is.na(pedidos$PerCod) & pedidos$fecha_creacion <= corte), ,
               drop = FALSE]
  as.data.frame(dplyr::summarise(dplyr::group_by(d, PerCod, fecha = fecha_creacion), sacos = sum(sacos, na.rm = TRUE),
                                 .groups = "drop"))
}

.rec_alerta <- function(relativo) {
  x <- names(.rec_colores)[1L + findInterval(relativo, c(1, 1.5, 2), left.open = TRUE)]
  ifelse(is.na(x), .rec_sin_historia, x)
}

# Ciclo y atraso de cada cliente a una fecha, solo con lo que se conocía entonces.
.rec_medir <- function(fechas, corte, desde = as.Date(-Inf)) {
  d <- fechas[fechas$fecha <= corte, , drop = FALSE]
  grupos <- split(d$fecha, d$PerCod)
  filas <- lapply(names(grupos), function(cliente) {
    todas <- sort(grupos[[cliente]])
    dentro <- todas[todas > desde]
    x <- if (length(dentro) > 2L) as.numeric(diff(dentro)) else NA_real_
    limites <- stats::quantile(x, c(0.1, 0.9), na.rm = TRUE, names = FALSE)
    data.frame(PerCod = cliente, Ultima = max(todas), Fechas = length(dentro), Ciclo = stats::median(x),
               Media = mean(x), Dispersion = stats::median(abs(x - stats::median(x))), Corto = limites[1L],
               Largo = limites[2L])
  })
  vacia <- data.frame(PerCod = character(), Ultima = as.Date(character()), Fechas = integer(), Ciclo = numeric(),
                      Media = numeric(), Dispersion = numeric(), Corto = numeric(), Largo = numeric())
  x <- do.call(rbind, c(list(vacia), filas))
  x$Recencia <- as.numeric(corte - x$Ultima)
  x$Atraso <- x$Recencia - x$Ciclo
  x$Relativo <- .presupuesto_razon(x$Recencia, x$Ciclo)
  x$Proxima <- x$Ultima + round(x$Ciclo)
  x$Alerta <- .rec_alerta(x$Relativo)
  x
}

# Tiempos entre pedidos en ciclos de cada cliente; el último sigue abierto hasta el corte.
.rec_tiempos <- function(fechas, medidas, corte, desde = as.Date(-Inf)) {
  m <- medidas[which(medidas$Ciclo > 0), , drop = FALSE]
  d <- fechas[fechas$PerCod %in% m$PerCod & fechas$fecha <= corte & fechas$fecha > desde, , drop = FALSE]
  filas <- lapply(split(d$fecha, d$PerCod), function(x) as.numeric(diff(sort(x))))
  i <- match(names(filas), m$PerCod)
  cerrados <- data.frame(PerCod = rep(names(filas), lengths(filas)),
                         tiempo = as.numeric(unlist(filas)) / rep(m$Ciclo[i], lengths(filas)))
  rbind(cbind(cerrados, convertido = rep(TRUE, nrow(cerrados))),
        data.frame(PerCod = m$PerCod, tiempo = m$Relativo, convertido = rep(FALSE, nrow(m))))
}

# Probabilidad de comprar en los próximos `dias`, dado que aún no ha comprado.
.rec_probabilidad <- function(medidas, tiempos, dias) {
  if (!any(tiempos$convertido)) return(rep(NA_real_, nrow(medidas)))
  curva <- .prosp_curva(tiempos)
  siguen <- function(x) 1 - curva$conversion[pmax(1L, findInterval(x, curva$dias))]
  ahora <- siguen(medidas$Relativo)
  p <- 1 - siguen(medidas$Relativo + .presupuesto_razon(dias, medidas$Ciclo)) / ahora
  ifelse(is.finite(p), p, NA_real_)
}

.rec_plazo <- function(medidas, corte) {
  factor(.rec_plazos[findInterval(as.numeric(medidas$Proxima - corte), c(-Inf, -90, -30, 0, 31, 61, 91))], .rec_plazos)
}

# Compara lo que se habría calculado en cada corte pasado con lo que ocurrió en los días siguientes.
.rec_validar <- function(fechas, corte, dias, ventana, cortes = 12L) {
  primero <- corte - dias
  filas <- lapply(seq_len(cortes) - 1L, function(i) {
    fecha <- lubridate::add_with_rollback(primero, -lubridate::period(i, "months"))
    desde <- if (is.null(ventana)) as.Date(-Inf) else .ana_ventana(ventana)(fecha)
    m <- .rec_medir(fechas, fecha, desde)
    m <- m[which(m$Ciclo > 0), , drop = FALSE]
    if (!nrow(m)) return(NULL)
    m$Probabilidad <- .rec_probabilidad(m, .rec_tiempos(fechas, m, fecha, desde), dias)
    despues <- fechas[fechas$fecha > fecha & fechas$PerCod %in% m$PerCod, , drop = FALSE]
    siguiente <- despues[!duplicated(despues$PerCod), , drop = FALSE]
    m$Siguiente <- siguiente$fecha[match(m$PerCod, siguiente$PerCod)]
    m$Compro <- !is.na(m$Siguiente) & m$Siguiente <= fecha + dias
    # Referencia simple: la parte que compró en el lapso anterior de igual duración.
    previos <- fechas$PerCod[fechas$fecha <= fecha - dias]
    recientes <- fechas$PerCod[fechas$fecha > fecha - dias & fechas$fecha <= fecha]
    m$Referencia <- mean(m$PerCod[m$PerCod %in% previos] %in% recientes)
    cbind(Corte = fecha, m)
  })
  do.call(rbind, filas)
}

# Resumen de la validación, con la forma de leer cada prueba.
.rec_validacion <- function(v) {
  x <- v[!is.na(v$Probabilidad), , drop = FALSE]
  alerta <- v$Alerta %in% c("Atrasado", "Crítico")
  error <- abs(as.numeric(v$Siguiente - v$Proxima))
  p <- function(a) .presupuesto_formato(a, "percent")
  data.frame(
    Prueba = c("Error de la probabilidad", "Error de la referencia simple", "Error de la fecha, mediana",
               "Error de la fecha, promedio", "Cobertura del rango esperado", "Precisión de las alertas",
               "Recobrado de las alertas"),
    Resultado = c(.presupuesto_formato(mean((x$Probabilidad - x$Compro)^2), "unit"),
                  .presupuesto_formato(mean((x$Referencia - x$Compro)^2), "unit"),
                  paste(.ana_texto(stats::median(error, na.rm = TRUE), "entero"), "días"),
                  paste(.ana_texto(mean(error, na.rm = TRUE), "entero"), "días"),
                  p(mean(v$Siguiente >= v$Ultima + v$Corto & v$Siguiente <= v$Ultima + v$Largo, na.rm = TRUE)),
                  p(mean(!v$Compro[alerta])), p(mean(alerta[!v$Compro]))),
    Lectura = c("Más cerca de cero es mejor.", "La probabilidad sirve si su error es menor que este.",
                "Diferencia entre la compra real y la esperada.", "Sube con unos pocos casos muy lejanos.",
                "Compras reales dentro del rango; se espera cerca del 80 %.",
                "Atrasados y críticos que no compraron en el horizonte.",
                "De quienes no compraron, los que tenían alerta."))
}

# Vista ----

RecompraUI <- function(id) {
  ns <- NS(id)
  alertas <- tagList(
    fluidRow(
      .ana_mitad(.titulo_seccion("Alertas por segmento RFMV",
                                 .ana_control(ns, "medida", NULL, .rec_medidas, empty = FALSE),
                                 "Haga clic en una celda para ver sus clientes."),
                 .prosp_grafica_ui(ns("mapa"), 420)),
      .ana_mitad(.titulo_seccion("Ciclo y días sin comprar", descripcion = "Clientes con ciclo medible.",
        lectura = list(
          .concepto("Horizontal", "Cada cuántos días suele comprar."),
          .concepto("Vertical", "Cuántos días lleva sin comprar."),
          .concepto("Color", "La alerta: compara al cliente con su propio ritmo."),
          .concepto("Cuadrantes", "Los separan el ciclo y los días sin comprar promedio de los clientes."),
          .concepto("Tamaño", "Sacos de los últimos 12 meses."),
          .concepto("Al pasar el cursor", "El cliente y su alerta, cada cuántos días compra, cuántos lleva sin",
                    "comprar y cuántos ciclos completos representa ese tiempo."))),
        .prosp_grafica_ui(ns("dispersion"), 420))),
    .titulo_seccion("Próxima compra de referencia",
                    descripcion = "Clientes según la fecha en que se esperaría su compra. Haga clic para verlos."),
    .prosp_grafica_ui(ns("calendario"), 280))
  probabilidad <- tagList(
    .titulo_seccion("Tiempo hasta la recompra",
                    .ana_control(ns, "desglose", NULL, c("Solo total" = "total", .rec_dimensiones), empty = FALSE),
                    lectura = list(
                      .concepto("Horizontal", "Tiempo desde la última compra, en ciclos del cliente: 1 es su ritmo",
                                "habitual."),
                      .concepto("Vertical", "Parte de las compras que ya habrían ocurrido."),
                      .concepto("Curva lenta", "Un grupo cuya curva sube más despacio se atrasa más."),
                      .concepto("Grupos", "Hasta tres, los de más intervalos."),
                      .concepto("Al pasar el cursor", "El grupo, los ciclos transcurridos y la parte de las compras",
                                "que ya habría ocurrido."))),
    .prosp_grafica_ui(ns("curva"), 340),
    fluidRow(
      .ana_mitad(.titulo_seccion("Validación histórica", descripcion = paste("Doce cortes mensuales pasados: lo que se",
        "habría calculado y lo que ocurrió después.")), .prosp_tabla_ui(ns("validacion"), searchable = FALSE)),
      .ana_mitad(.titulo_seccion("Calibración", descripcion = paste("Con una probabilidad confiable, los puntos quedan",
        "cerca de la línea.")), .prosp_grafica_ui(ns("calibracion"), 300))))
  dinamica <- tagList(
    .titulo_seccion("Evolución de las alertas", .interruptor_titulo(ns("parte"), "Ver al 100%", FALSE),
                    "Al cierre de cada mes, solo con los pedidos conocidos entonces."),
    .prosp_grafica_ui(ns("evolucion"), 320),
    .titulo_seccion("Transición de las alertas",
                    .ana_control(ns, "meses", NULL, c("Hace 1 mes" = "1", "Hace 3 meses" = "3",
                                                               "Hace 6 meses" = "6"),
                                    selected = "3", empty = FALSE),
                    "Filas: alerta anterior. Columnas: alerta actual. Haga clic en una celda para ver sus clientes."),
    .prosp_grafica_ui(ns("transicion"), 320))
  div(class = "crm-vista", .ana_encabezado(ns, .vistas[[id]]$titulo),
      fluidRow(.ana_columna(racafeForms::racafeInputDate("corte", "Fecha de corte", value = .HoyProductos(),
                                                         max = .HoyProductos(), ns = ns)),
               .ana_elegir(ns, "ventana", "Ventana histórica", c("12 meses" = "12", "24 meses" = "24",
                                                                 "36 meses" = "36", "Toda" = "0"), selected = "36",
                           empty = FALSE),
               .ana_elegir(ns, "horizonte", "Horizonte", c("30 días" = "30", "60 días" = "60", "90 días" = "90"),
                           empty = FALSE),
               .ana_elegir(ns, "poblacion", "Población", c("Sin descartados" = "activos", "Todos" = "todos"),
                           empty = FALSE)),
      uiOutput(ns("estado")),
      .titulo_seccion("Indicadores", .boton(ns("ver_todos"), "Ver clientes", "table-list"),
                      metodologia = .rec_metodologia, glosario = .rec_glosario), uiOutput(ns("kpis")),
      racafeForms::racafeTabs(id = ns("seccion"), engine = "bs4dash", tabPanel("Alertas", alertas),
                              tabPanel("Probabilidad", probabilidad), tabPanel("Dinámica", dinamica)))
}

# Servidor: todo se calcula a la fecha de corte elegida.
Recompra <- function(id, datos, operativo, consultar) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    elegido <- .ana_modal(session)
    clientes <- reactive({
      d <- datos$clientes()
      d$Segmento <- datos$segmento(d$PerCod)
      if (req(input$poblacion) == "activos") d[!d$descartado, , drop = FALSE] else d
    })
    corte <- reactive({
      fecha <- .dp_fecha(as.character(input$corte))
      validate(need(length(fecha) == 1L && !is.na(fecha), "Elija la fecha de corte."))
      min(fecha, datos$corte())
    })
    ventana <- reactive(if (req(input$ventana) != "0") as.integer(input$ventana))
    desde <- function(fecha) if (is.null(ventana())) as.Date(-Inf) else .ana_ventana(ventana())(fecha)
    horizonte <- reactive(as.integer(req(input$horizonte)))
    observeEvent(input$restablecer, {
      racafeForms::racafeUpdateDate(session, "corte", value = .HoyProductos())
      iniciales <- c(ventana = "36", horizonte = "30", poblacion = "activos")
      for (campo in names(iniciales)) racafeForms::racafeUpdateSelect(session, campo, selected = iniciales[[campo]])
    })
    # Medidas ----
    fechas <- reactive({
      x <- .rec_fechas(req(operativo()$pedidos), datos$corte())
      x <- x[x$PerCod %in% clientes()$PerCod, , drop = FALSE]
      validate(need(any(x$fecha <= corte()), "Sin pedidos vigentes para los filtros activos."))
      x
    })
    medidas <- reactive(.rec_medir(fechas(), corte(), desde(corte())))
    tiempos <- reactive(.rec_tiempos(fechas(), medidas(), corte(), desde(corte())))
    d <- reactive({
      x <- medidas()
      x$Probabilidad <- .rec_probabilidad(x, tiempos(), horizonte())
      x$Plazo <- .rec_plazo(x, corte())
      anio <- function(y) y[y$fecha > .ana_ventana(12L)(corte()) & y$fecha <= corte(), , drop = FALSE]
      f <- anio(fechas())
      v <- anio(datos$ventas())
      x$Sacos <- .ana_sumar(f$PerCod, f$sacos, x$PerCod)
      x$Margen <- .ana_sumar(v$PerCod, v$margen, x$PerCod)
      x$Accion <- unname(.rec_acciones[x$Alerta])
      cbind(x, clientes()[match(x$PerCod, clientes()$PerCod), setdiff(names(clientes()), "PerCod")])
    })
    output$estado <- renderUI({
      baja <- sum(d()$Fechas == 3L)
      tags$small(class = "text-muted", paste0("Pedidos vigentes hasta el ", .formato_fecha_crm(corte()), " · ", baja,
                                              " con baja evidencia (solo tres fechas)"))
    })
    valor <- function(x, medida) switch(medida, sacos = x$Sacos, margen = x$Margen / 1e6, rep(1, nrow(x)))
    # Indicadores ----
    .ana_cajas(output, ns, "kpis", .rec_cajas, reactive({
      x <- d()
      n <- function(v) .presupuesto_formato(v, "entero")
      evaluables <- x$Alerta != .rec_sin_historia
      expuestos <- x$Alerta %in% c("Atrasado", "Crítico")
      proximos <- which(x$Proxima > corte() & x$Proxima <= corte() + horizonte())
      p <- function(a, b) .presupuesto_formato(.presupuesto_razon(a, b), "percent")
      list(c(n(sum(evaluables)), n(sum(!evaluables)), n(sum(x$Alerta == "Atrasado")), n(sum(x$Alerta == "Crítico")),
             if (any(evaluables)) .prosp_decimal(stats::median(x$Relativo, na.rm = TRUE)) else "—",
             n(length(proximos)), n(sum(x$Sacos[expuestos])),
             .ana_millones(sum(x$Margen[expuestos]))),
           c("Con tres fechas de pedido o más",
             paste("Sin pedidos:", n(sum(!clientes()$PerCod %in% x$PerCod))),
             paste(p(sum(x$Alerta == "Atrasado"), sum(evaluables)), "de los evaluables"),
             paste(p(sum(x$Alerta == "Crítico"), sum(evaluables)), "de los evaluables, en alerta crítica"),
             "Veces su ciclo de compra", paste("Con fecha esperada en los próximos", horizonte(), "días"),
             paste(p(sum(x$Sacos[expuestos]), sum(x$Sacos)), "de los últimos 12 meses"),
             "Últimos 12 meses; no es una pérdida esperada"))
    }), c("Historia insuficiente", "Atrasados", "Riesgo alto", "Próximos pedidos", "Sacos expuestos"),
    function(caja) {
      x <- d()
      elegido$fijar(caja, x$PerCod[switch(caja, `Historia insuficiente` = x$Alerta == .rec_sin_historia,
        Atrasados = x$Alerta == "Atrasado", `Riesgo alto` = x$Alerta == "Crítico",
        `Próximos pedidos` = which(x$Proxima > corte() & x$Proxima <= corte() + horizonte()),
        x$Alerta %in% c("Atrasado", "Crítico"))])
    })
    observeEvent(input$ver_todos, elegido$fijar("Clientes", d()$PerCod))
    # Alertas ----
    niveles <- c(names(.rec_colores), .rec_sin_historia)
    cortas <- function(x) sub("Historia insuficiente", "Sin historia", x)
    output$mapa <- plotly::renderPlotly({
      segmentos <- intersect(c(.rfmv_segmentos$Segmento, .rfmv_sin_compras), d()$Segmento)
      m <- tapply(valor(d(), req(input$medida)), list(factor(d()$Segmento, segmentos), factor(d()$Alerta, niveles)),
                  sum)
      m[is.na(m)] <- 0
      colnames(m) <- cortas(niveles)
      .ana_clicable(.ana_mapa(m, c(x = "Alerta", y = "Segmento"), "entero",
                              paste0(names(.rec_medidas)[.rec_medidas == input$medida], ":"), 420), ns("mapa"))
    })
    .ana_clic(session, "mapa", function(punto) {
      elegido$fijar(paste(punto$y, "·", punto$x), d()$PerCod[d()$Segmento == punto$y & cortas(d()$Alerta) == punto$x])
    })
    output$dispersion <- plotly::renderPlotly({
      x <- d()[d()$Alerta != .rec_sin_historia, , drop = FALSE]
      validate(need(nrow(x) > 0L, "Ningún cliente tiene tres fechas de pedido en la ventana."))
      tope <- max(x$Ciclo)
      texto <- paste0("<b>", htmltools::htmlEscape(x$Cliente), "</b><br>", x$Alerta, "<br>Ciclo: ",
                      vapply(x$Ciclo, .ana_texto, character(1), "entero"), " días<br>Sin comprar: ", x$Recencia,
                      " días<br>Atraso relativo: ", vapply(x$Relativo, .ana_texto, character(1), "unit"))
      # Unos pocos clientes con años sin comprar aplanarían la gráfica: el eje llega hasta el 95 %.
      alto <- max(2.2 * tope, stats::quantile(x$Recencia, 0.95, names = FALSE))
      p <- .ana_dispersion(x, "Ciclo", "Recencia", "Sacos", "Alerta", .rec_colores,
                           c("Ciclo de compra (días)", "Días sin comprar"), texto,
        .ana_cuadrantes(x$Ciclo, x$Recencia, c("Compra seguido, lleva más tiempo", "Compra espaciado, lleva más tiempo",
          "Compra seguido, reciente", "Compra espaciado, reciente"), c("entero", "entero"), c(0, alto)), alto = 420)
      .ana_clicable(p, ns("dispersion"))
    })
    .ana_clic(session, "dispersion", function(punto) {
      elegido$limpiar()
      ficha(unlist(punto$customdata)[1L])
    })
    output$calendario <- plotly::renderPlotly({
      n <- table(d()$Plazo)
      .ana_clicable(.ana_barras(stats::setNames(as.integer(n), names(n)), "Clientes", alto = 280), ns("calendario"))
    })
    .ana_clic(session, "calendario", function(punto) elegido$fijar(punto$y, d()$PerCod[which(d()$Plazo == punto$y)]))
    # Probabilidad ----
    output$curva <- plotly::renderPlotly({
      validate(need(any(tiempos()$convertido), "Sin intervalos entre pedidos para medir."))
      grupo <- if (req(input$desglose) == "total") NULL else
        clientes()[[input$desglose]][match(tiempos()$PerCod, clientes()$PerCod)]
      principales <- utils::head(names(sort(table(grupo[tiempos()$convertido]), decreasing = TRUE)), 3L)
      p <- plotly::plot_ly(height = 340)
      trazar <- function(p, x, nombre, color, ancho = 2) {
        curva <- .prosp_curva(x)
        plotly::add_trace(p, x = curva$dias, y = curva$conversion, name = nombre, type = "scatter", mode = "lines",
          line = list(shape = "hv", color = color, width = ancho),
          hovertemplate = paste0("<b>", htmltools::htmlEscape(nombre), "</b><br>%{x:.1f} ciclos: %{y:.0%}",
                                 "<extra></extra>"))
      }
      tonos <- unname(.ana_colores[c("grafito", "dorado", "bronce")])
      for (i in seq_along(principales)) {
        p <- trazar(p, tiempos()[which(grupo == principales[i]), , drop = FALSE], principales[i], tonos[i])
      }
      p <- trazar(p, tiempos(), "Total", .ana_colores[["rojo"]], 3)
      .presupuesto_plot(p, list(hovermode = "closest", showlegend = length(principales) > 0L,
        margin = list(l = 60, b = 90), legend = list(orientation = "h", y = -0.25),
        xaxis = list(title = list(text = "Ciclos desde la última compra", standoff = 12), range = c(0, 5)),
        yaxis = list(title = "", range = c(0, 1.02), tickformat = ".0%")))
    })
    validacion <- reactive({
      v <- .rec_validar(fechas(), corte(), horizonte(), ventana())
      validate(need(NROW(v) >= 30L, "Se necesitan más clientes con ciclo en los cortes pasados para validar."))
      v
    })
    .ana_tabla("validacion", reactive(.rec_validacion(validacion())),
               c(Prueba = "Prueba", Resultado = "Resultado", Lectura = "Cómo leerla"), id_col = "Prueba",
               searchable = FALSE, nombre_archivo = "recompra_validacion")
    output$calibracion <- plotly::renderPlotly({
      v <- validacion()[!is.na(validacion()$Probabilidad), , drop = FALSE]
      grupo <- cut(v$Probabilidad, seq(0, 1, 0.2), include.lowest = TRUE)
      x <- data.frame(p = as.vector(tapply(v$Probabilidad, grupo, mean)), o = as.vector(tapply(v$Compro, grupo, mean)),
                      n = as.vector(table(grupo)))
      x <- x[x$n > 0, , drop = FALSE]
      p <- plotly::plot_ly(x = as.list(x$p), y = as.list(x$o), type = "scatter", mode = "lines+markers", height = 300,
        customdata = as.list(x$n), line = list(color = .ana_colores[["rojo"]], width = 2),
        marker = list(size = 9, color = .ana_colores[["rojo"]]),
        hovertemplate = "Calculada: %{x:.0%}<br>Compraron: %{y:.0%}<br>Casos: %{customdata}<extra></extra>")
      eje <- function(titulo) list(title = list(text = titulo, standoff = 12), range = c(0, 1.02), tickformat = ".0%")
      .presupuesto_plot(p, list(hovermode = "closest", showlegend = FALSE, margin = list(l = 70, b = 60),
        shapes = list(list(type = "line", x0 = 0, y0 = 0, x1 = 1, y1 = 1,
                           line = list(color = "#8A949E", dash = "dot"))),
        xaxis = eje("Probabilidad calculada"), yaxis = eje("Compraron")))
    })
    # Dinámica ----
    output$evolucion <- plotly::renderPlotly({
      primero <- as.Date(format(corte(), "%Y-%m-01"))
      cierres <- c(rev(seq(primero, by = "-1 month", length.out = 11L)) - 1, corte())
      m <- t(vapply(as.list(cierres), function(fecha) {
        as.numeric(table(factor(.rec_medir(fechas(), fecha, desde(fecha))$Alerta, names(.rec_colores))))
      }, numeric(length(.rec_colores))))
      dimnames(m) <- list(.etiquetas_mes_crm(format(cierres, "%Y-%m")), names(.rec_colores))
      .ana_apiladas(m, .rec_colores, "entero", isTRUE(input$parte), 320)
    })
    anterior <- reactive(.ana_ventana(as.integer(req(input$meses)))(corte()))
    cambios <- reactive({
      fecha <- anterior()
      antes <- .rec_medir(fechas(), fecha, desde(fecha))
      x <- cortas(antes$Alerta[match(d()$PerCod, antes$PerCod)])
      data.frame(PerCod = d()$PerCod, antes = ifelse(is.na(x), "Sin pedidos", x), hoy = cortas(d()$Alerta))
    })
    output$transicion <- plotly::renderPlotly({
      m <- unclass(table(factor(cambios()$antes, c(cortas(niveles), "Sin pedidos")),
                         factor(cambios()$hoy, cortas(niveles))))
      m <- matrix(as.numeric(m), nrow(m), dimnames = unname(dimnames(m)))
      .ana_clicable(.ana_mapa(m, .ana_ejes_cambio(corte(), anterior()), "entero", "Clientes:", 320), ns("transicion"))
    })
    .ana_clic(session, "transicion", function(punto) {
      elegido$fijar(paste(punto$y, "→", punto$x),
                    cambios()$PerCod[cambios()$antes == punto$y & cambios()$hoy == punto$x])
    })
    # Detalle ----
    detalle <- reactive({
      x <- elegido$aplicar(d())
      x[order(match(x$Alerta, c(rev(names(.rec_colores)), .rec_sin_historia)), -x$Margen), , drop = FALSE]
    })
    tabla <- .ana_tabla("detalle", detalle, reactive(c(PerCod = "Código", Cliente = "Cliente",
      Responsable = "Asesor", region = "Región", Segmento = "Segmento RFMV", Alerta = "Alerta",
      Ultima = "Última compra", Fechas = "Fechas de pedido", Ciclo = "Ciclo (días)", Dispersion = "Dispersión (días)",
      Proxima = "Próxima compra", Recencia = "Días sin comprar", Atraso = "Atraso (días)",
      Relativo = "Atraso relativo", Probabilidad = paste("Recompra en", horizonte(), "días"),
      Sacos = "Sacos, 12 meses", Margen = "Margen, 12 meses", Accion = "Acción sugerida")),
      c(Ultima = "fecha", Fechas = "entero", Ciclo = "entero", Dispersion = "entero", Proxima = "fecha",
        Recencia = "entero", Atraso = "entero", Relativo = "unit", Probabilidad = "percent", Sacos = "entero",
        Margen = "moneda_entera"), id_col = "PerCod", modo_seleccion = "fila", nombre_archivo = "recompra_clientes")
    observeEvent(tabla$seleccion(), {
      codigo <- tabla$seleccion()$fila$PerCod
      tabla$limpiar()
      ficha(codigo)
    })
    abierto <- reactiveVal(NULL)
    ficha <- function(codigo) {
      x <- d()[d()$PerCod == codigo, , drop = FALSE]
      if (!nrow(x)) return(invisible(NULL))
      abierto(codigo)
      dato <- function(etiqueta, valor) racafeForms::racafeInfoItem(etiqueta, valor, empty = "Sin dato")
      dias <- function(v) if (is.finite(v)) paste(.ana_texto(v, "entero"), "días") else NA
      rango <- if (is.finite(x$Corto)) paste(.formato_fecha_crm(x$Ultima + round(x$Corto)), "a",
                                             .formato_fecha_crm(x$Ultima + round(x$Largo))) else NA
      showModal(racafeForms::racafeModalDetail(title = "Ciclo de compra", size = "subventana1", easy_close = TRUE,
        .titulo_dato(.cliente_etiqueta(x$PerCod, x$Cliente)),
        racafeForms::racafeInfoGrid(columns = 4, dato("Alerta", x$Alerta), dato("Acción sugerida", x$Accion),
          dato("Última compra", .formato_fecha_crm(x$Ultima)), dato("Días sin comprar", x$Recencia),
          dato("Ciclo de compra", dias(x$Ciclo)), dato("Promedio de los intervalos", dias(x$Media)),
          dato("Próxima compra", if (is.na(x$Proxima)) NA else paste(.formato_fecha_crm(x$Proxima),
                                                                    if (x$Proxima < corte()) "(vencida)")),
          dato("Rango esperado", rango)),
        .titulo_seccion("Pedidos", descripcion = "Fechas y sacos; la línea marca la próxima compra de referencia."),
        .prosp_grafica_ui(ns("ficha_linea"), 240),
        .titulo_seccion("Días entre pedidos"), .prosp_grafica_ui(ns("ficha_intervalos"), 220),
        div(class = "d-flex flex-wrap", style = "gap:8px;", elegido$boton(),
            .boton(ns("consultar"), "Consulta por cliente", "user"))))
    }
    propias <- reactive(fechas()[fechas()$PerCod == req(abierto()) & fechas()$fecha <= corte(), , drop = FALSE])
    output$ficha_linea <- plotly::renderPlotly({
      x <- propias()
      proxima <- d()$Proxima[d()$PerCod == abierto()]
      p <- plotly::add_bars(plotly::plot_ly(height = 240), x = as.list(as.character(x$fecha)), y = as.list(x$sacos),
        marker = list(color = .ana_colores[["rojo"]]), width = 86400000 * 5,
        hovertemplate = "%{x|%-d de %B de %Y}<br><b>Sacos</b> %{y}<extra></extra>")
      .presupuesto_plot(p, list(hovermode = "closest", showlegend = FALSE, margin = list(b = 40),
        shapes = if (!is.na(proxima)) list(list(type = "line", x0 = as.character(proxima), x1 = as.character(proxima),
          y0 = 0, y1 = 1, yref = "paper", line = list(color = .ana_colores[["grafito"]], dash = "dash"))),
        xaxis = list(title = "", type = "date", tickformat = "%b %Y",
                     range = as.character(c(min(x$fecha) - 15, max(corte(), proxima, na.rm = TRUE) + 15))),
        yaxis = c(list(title = "Sacos"), .presupuesto_marcas_eje(x$sacos))))
    })
    output$ficha_intervalos <- plotly::renderPlotly({
      x <- propias()
      validate(need(nrow(x) > 1L, "Solo tiene una fecha de pedido."))
      m <- matrix(as.numeric(diff(x$fecha)), dimnames = list(.formato_fecha_crm(x$fecha[-1L]), "Días"))
      .ana_lineas(utils::tail(m, 24L), c(`Días` = .ana_colores[["grafito"]]), "entero", "Días", 220,
                  eje_x = list(nticks = 6L))
    })
    observeEvent(input$consultar, {
      removeModal()
      consultar(abierto())
    })
  })
}
