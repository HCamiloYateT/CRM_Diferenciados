# Valor histórico y esperado del cliente (CLV) ----

# Grupos de la pestaña Comparación.
.val_dimensiones <- c(.ana_dimensiones, "Origen" = "origen", "Estado" = "Estado", "Segmento RFMV" = "Segmento")
.val_medidas <- c("CLV total" = "CLV", "CLV promedio" = "Promedio", "CLV mediano" = "Mediana", "Clientes" = "Clientes",
                  "Margen histórico (US¢/lb)" = "MargenLibra")
.val_cajas <- c(`Margen histórico US¢/lb` = "clock-rotate-left", `Sacos históricos` = "weight-hanging",
                `CLV futuro` = "sack-dollar", `CLV por cliente` = "user-tag", `Sacos futuros` = "truck-fast",
                Concentración = "chart-pie", `CLV negativo` = "arrow-trend-down", `CLV ÷ CAC` = "scale-balanced")
.val_metodologia <- list(
  .concepto("Margen histórico (US¢/lb)", "MNFCC ÷ (sacos × tasa promedio × 1,54322), en centavos de dólar por libra,",
            "con los cierres del PyG de la ventana elegida que tienen peso y tasa."),
  .concepto("Tasa promedio", "Σ(sacos × tasa de la factura) ÷ Σ(sacos), en COP por dólar."),
  .concepto("Compras esperadas", "Modelo BG/NBD de racafeForecast, con todas las compras hasta el corte. Ya incluye la",
            "probabilidad de que el cliente siga activo; no se descuenta otra vez."),
  .concepto("CLV futuro", "Suma, mes a mes, de compras esperadas × margen medio por día de compra ÷ (1 + tasa",
            "anual)^(mes ÷ 12). Con 12 meses y tasa del 12 % es el mismo de Consulta por cliente."),
  .concepto("Sacos futuros", "Compras esperadas × promedio de sacos por día de compra."),
  .concepto("Rango probable", "Se simulan 1.000 futuros por cliente, con compras y márgenes al azar según el modelo y",
            "su historia; el rango deja por fuera el 10 % más bajo y el 10 % más alto. Si es casi seguro que el",
            "cliente no vuelva, el rango es $0 y su CLV, que es un promedio, puede quedar por fuera."),
  .concepto("Concentración", "CLV de los 10 clientes de mayor valor ÷ suma de los CLV positivos."),
  .concepto("CAC", "N/D: no hay costos de adquisición registrados por canal."),
  .concepto("Filtros", "Limitan los clientes que se muestran; el modelo siempre se ajusta con todos."))
.val_glosario <- list(
  .concepto("CLV", "Margen que se espera de un cliente en el horizonte, en pesos de hoy. No suma lo que ya dejó."),
  .concepto("CLV negativo", "El cliente dejaría pérdida si repite su margen medio. Se muestra aparte."),
  .concepto("Margen", "Contribución del PyG (MNFCC). No descuenta los costos comerciales de atender al cliente."),
  .concepto("Baja evidencia", "Con una o dos compras el resultado depende casi todo del promedio de los demás."),
  .concepto("Origen", "«Carga inicial» reúne a los clientes que ya compraban antes de registrar la prospección."))

# Cálculo ----

# Modelo de compras a un corte: medidas por cliente, compras esperadas de cada mes y futuros simulados.
.val_modelo <- function(margenes, corte, meses, simulaciones = 1000L) {
  x <- as.data.frame(.comercial_compras(margenes, corte))
  x <- x[is.finite(x$MargenPorCompra), , drop = FALSE]
  ajuste <- racafeForecast::AjustarBGNBD(x)
  acumuladas <- .clv_compras(x, corte, meses, ajuste)
  x$ComprasFuturas <- acumuladas[, meses]
  x$ProbActivo <- racafeForecast::PredecirBGNBD(x, ajuste, 1)$ProbActivo
  x$SacosFuturos <- x$ComprasFuturas * x$SacosTotal / x$Compras
  list(clientes = x, acumuladas = acumuladas, meses = meses,
       simuladas = if (simulaciones) .val_simular(x, ajuste, margenes, corte, meses, simulaciones))
}

# Margen sin descontar de cada cliente (filas) en cada futuro simulado (columnas).
.val_simular <- function(x, ajuste, margenes, corte, meses, simulaciones) {
  ventas <- .ana_ventas(margenes)
  ventas <- ventas[which(ventas$fecha <= corte & ventas$sacos > 0), , drop = FALSE]
  desvio <- vapply(split(ventas$margen, ventas$PerCod), function(m) {
    if (sum(is.finite(m)) > 2L) stats::sd(m, na.rm = TRUE) else NA_real_
  }, numeric(1))[x$PerCod]
  # Con menos de tres compras se usa la variación típica de los demás clientes.
  tipico <- stats::median(.presupuesto_razon(desvio, abs(x$MargenPorCompra)), na.rm = TRUE)
  desvio <- ifelse(is.na(desvio), abs(x$MargenPorCompra) * if (is.na(tipico)) 1 else tipico, desvio)
  p <- ajuste$parametros
  n <- nrow(x) * simulaciones
  semanas <- as.numeric(lubridate::add_with_rollback(corte, lubridate::period(meses, "months")) - corte) / 7
  shiny::repeatable(function() {
    activo <- stats::runif(n) < x$ProbActivo
    ritmo <- stats::rgamma(n, p[["r"]] + x$Frecuencia, p[["alpha"]] + x$T)
    abandono <- pmax(stats::rbeta(n, p[["a"]], p[["b"]] + x$Frecuencia), 1e-9)
    # Puede irse después de cualquier compra: no pasan de la compra en la que se va.
    compras <- activo * pmin(stats::rpois(n, ritmo * semanas), stats::rgeom(n, abandono) + 1)
    medio <- stats::rnorm(n, x$MargenPorCompra, desvio / sqrt(x$Compras))
    matrix(compras * medio + sqrt(compras) * desvio * stats::rnorm(n), nrow(x))
  }, seed = 7L)()
}

# CLV y su rango con una tasa. El descuento de cada simulación es el del flujo esperado del cliente.
.val_estimar <- function(modelo, tasa) {
  x <- modelo$clientes
  x$CLV <- .clv_valor(modelo$acumuladas, x$MargenPorCompra, tasa)
  factor <- .presupuesto_razon(.clv_valor(modelo$acumuladas, 1, tasa), x$ComprasFuturas)
  x$Factor <- replace(factor, is.na(factor), 1)
  limites <- apply(modelo$simuladas * x$Factor, 1L, stats::quantile, c(0.1, 0.9), names = FALSE)
  x$Bajo <- limites[1L, ]
  x$Alto <- limites[2L, ]
  x
}

.val_agrupar <- function(d, campo) {
  .prosp_agrupar(d, d[[campo]], function(x) {
    data.frame(Clientes = nrow(x), CLV = sum(x$CLV), Promedio = mean(x$CLV), Mediana = stats::median(x$CLV),
               Margen = sum(x$Margen), .ana_total_libra(x), Sacos = sum(x$Sacos), SacosFuturos = sum(x$SacosFuturos),
               Negativos = sum(x$CLV < 0))
  })
}

# Margen de los 12 meses siguientes a varios cortes pasados, frente a lo que se habría estimado entonces.
.val_validar <- function(margenes, corte) {
  ventas <- .ana_ventas(margenes)
  filas <- lapply(c(12L, 15L, 18L), function(atras) {
    fecha <- .ana_ventana(atras)(corte)
    modelo <- tryCatch(.val_modelo(margenes, fecha, 12L, 0L), error = function(e) NULL)
    if (is.null(modelo)) return(NULL)
    x <- modelo$clientes
    entre <- function(desde, hasta) {
      v <- ventas[ventas$fecha > desde & ventas$fecha <= hasta, , drop = FALSE]
      .ana_sumar(v$PerCod, v$margen, x$PerCod)
    }
    data.frame(Corte = fecha, PerCod = x$PerCod, Estimado = x$ComprasFuturas * x$MargenPorCompra,
               Real = entre(fecha, lubridate::add_with_rollback(fecha, lubridate::period(12L, "months"))),
               Referencia = entre(.ana_ventana(12L)(fecha), fecha))
  })
  do.call(rbind, filas)
}

# Vista ----

ValorUI <- function(id) {
  ns <- NS(id)
  general <- tagList(
    fluidRow(
      .ana_mitad(.titulo_seccion("Distribución del CLV", descripcion = paste("Clientes por rango de valor, en millones",
        "de pesos. En gris, los de valor negativo.")), .prosp_grafica_ui(ns("distribucion"), 300),
        uiOutput(ns("percentiles"))),
      .ana_mitad(.titulo_seccion("Concentración del valor", descripcion = "Solo clientes con CLV positivo.",
        lectura = list(
          .concepto("Horizontal", "Parte de los clientes, del de mayor valor al de menor."),
          .concepto("Vertical", "Parte del CLV que reúnen."),
          .concepto("Curva pegada a la izquierda", "Pocos clientes sostienen casi todo el valor."),
          .concepto("Al pasar el cursor", "Cuántos clientes van hasta ese punto, qué parte son del total y qué parte",
                    "del valor reúnen."))),
        .prosp_grafica_ui(ns("concentracion"), 300))),
    .titulo_seccion("Margen histórico y CLV futuro", descripcion = "Haga clic en un cliente para ver su ficha.",
      lectura = list(
        .concepto("Abajo a la derecha", "Deja buen margen por libra y se espera poco de él: averigüe por qué."),
        .concepto("Arriba a la izquierda", "Se espera mucho valor con poco margen por libra: depende del volumen."),
        .concepto("Cuadrantes", "Los separan el margen histórico y el CLV promedio de los clientes."),
        .concepto("Tamaño", "Sacos de la ventana histórica."),
        .concepto("Quiénes no aparecen", "Los clientes sin cierres con peso y tasa en la ventana."),
        .concepto("Al pasar el cursor", "El margen en US¢/lb con los sacos, el MNFCC y la tasa promedio que lo",
                  "producen, y el CLV con su rango probable."))),
    .prosp_grafica_ui(ns("dispersion"), 780),
    .titulo_seccion("Clientes con CLV negativo", descripcion = "Los 10 de mayor pérdida esperada."),
    .prosp_grafica_ui(ns("negativos"), 300))
  comparar <- tagList(
    fluidRow(.ana_elegir(ns, "dimension", "Agrupar por", rev(.val_dimensiones), empty = FALSE),
             .ana_elegir(ns, "medida", "Medida de la gráfica", .val_medidas, empty = FALSE)),
    .prosp_grafica_ui(ns("grupos"), 398), .prosp_tabla_ui(ns("tabla_grupos"), searchable = FALSE),
    .titulo_seccion("Evolución del valor esperado", descripcion = paste("CLV total de estos clientes en ocho cierres",
      "de trimestre, con el mismo horizonte y solo con lo conocido a cada fecha.")),
    .prosp_grafica_ui(ns("evolucion"), 300))
  inversion <- tagList(
    .titulo_seccion("Simulador de inversión", metodologia = list(
      .concepto("Aumento del valor (ΔCLV)", "CLV × efecto supuesto. Con CLV negativo es cero."),
      .concepto("Inversión de equilibrio", "ΔCLV: gastar más que eso perdería dinero."),
      .concepto("Inversión máxima", "ΔCLV ÷ (1 + retorno mínimo).")),
      descripcion = paste("Escenarios, no una recomendación de gasto: todavía no hay evidencia de cuánto cambia el",
                          "valor con una intervención.")),
    fluidRow(
      .ana_columna(racafeForms::racafeInputNumeric("efecto", "Efecto supuesto en el CLV", 10, min = 0, suffix = "%",
                                                   ns = ns)),
      .ana_columna(racafeForms::racafeInputNumeric("retorno", "Retorno mínimo", 20, min = 0, suffix = "%", ns = ns))),
    .prosp_tabla_ui(ns("inversion"), searchable = FALSE),
    .titulo_seccion("Validación del modelo", descripcion = paste("Margen de los 12 meses siguientes a tres cortes",
      "pasados, sin descuento, frente a lo que se habría estimado."), metodologia = list(
        .concepto("Error medio", "Promedio de |estimado − real| por cliente."),
        .concepto("Referencia", "Suponer que cada cliente repite el margen de sus 12 meses anteriores."),
        .concepto("Sesgo", "(Suma estimada − suma real) ÷ suma real."))),
    .prosp_tabla_ui(ns("validacion"), searchable = FALSE))
  div(class = "crm-vista", .ana_encabezado(ns, .vistas[[id]]$titulo),
      fluidRow(.ana_columna(racafeForms::racafeInputDate("corte", "Fecha de corte", value = .HoyProductos(),
                                                         max = .HoyProductos(), ns = ns)),
               .ana_elegir(ns, "ventana", "Ventana histórica", c("12 meses" = "12", "24 meses" = "24",
                                                                 "36 meses" = "36", "Toda" = "0"), empty = FALSE),
               .ana_elegir(ns, "horizonte", "Horizonte futuro", c("12 meses" = "12", "24 meses" = "24",
                                                                  "36 meses" = "36"), empty = FALSE),
               .ana_columna(racafeForms::racafeInputNumeric("tasa", "Tasa de descuento anual", 12, min = 0, max = 100,
                                                            suffix = "%", ns = ns))),
      uiOutput(ns("estado")),
      .titulo_seccion("Indicadores", .boton(ns("ver_todos"), "Ver clientes", "table-list"),
                      metodologia = .val_metodologia, glosario = .val_glosario), uiOutput(ns("kpis")),
      racafeForms::racafeTabs(id = ns("seccion"), engine = "bs4dash", tabPanel("Valor", general),
                              tabPanel("Comparación", comparar), tabPanel("Inversión y validación", inversion)))
}

# Servidor: el modelo se ajusta con todas las compras y los filtros solo limitan lo que se muestra.
Valor <- function(id, datos, publicaciones, consultar) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    elegido <- .ana_modal(session)
    clientes <- reactive({
      d <- datos$clientes()
      d$Segmento <- datos$segmento(d$PerCod)
      d
    })
    porcentaje <- function(campo, maximo = Inf) {
      x <- suppressWarnings(as.numeric(input[[campo]]))
      validate(need(length(x) == 1L && is.finite(x) && x >= 0 && x <= maximo, "Revise los porcentajes elegidos."))
      x / 100
    }
    corte <- reactive({
      fecha <- .dp_fecha(as.character(input$corte))
      validate(need(length(fecha) == 1L && !is.na(fecha), "Elija la fecha de corte."))
      min(fecha, datos$corte())
    })
    horizonte <- reactive(as.integer(req(input$horizonte)))
    observeEvent(input$restablecer, {
      racafeForms::racafeUpdateDate(session, "corte", value = .HoyProductos())
      racafeForms::racafeUpdateSelect(session, "ventana", selected = "12")
      racafeForms::racafeUpdateSelect(session, "horizonte", selected = "12")
      racafeForms::racafeUpdateNumeric(session, "tasa", value = 12)
    })
    margenes <- reactive({
      m <- .tabla_fuente(publicaciones(), "margenes")
      validate(need(!is.null(.ana_ventas(m)), "Pendiente de compras y margen conciliados en el PyG."))
      m
    })
    # Estimación ----
    modelo <- reactive({
      tryCatch(.val_modelo(margenes(), corte(), horizonte()), error = function(e) {
        validate(need(FALSE, paste("CLV no disponible.", conditionMessage(e))))
      })
    })
    estimado <- reactive(.val_estimar(modelo(), porcentaje("tasa", 100)))
    d <- reactive({
      x <- estimado()[estimado()$PerCod %in% clientes()$PerCod, , drop = FALSE]
      validate(need(nrow(x) > 0L, "Sin compras en el PyG para los filtros activos."))
      v <- datos$ventas()
      desde <- if (req(input$ventana) == "0") as.Date(-Inf) else .ana_ventana(as.integer(input$ventana))(corte())
      v <- v[v$fecha <= corte() & v$fecha > desde, , drop = FALSE]
      x$Margen <- .ana_sumar(v$PerCod, v$margen, x$PerCod)
      x$Sacos <- .ana_sumar(v$PerCod, v$sacos, x$PerCod)
      x[.ana_partes] <- lapply(v[.ana_partes], function(parte) .ana_sumar(v$PerCod, parte, x$PerCod))
      x <- cbind(x, .ana_libra(x$cop, x$base, x$usados))
      x$Antiguedad <- as.numeric(corte() - x$Primera) / 365.25
      x$Aumento <- pmax(0, x$CLV * porcentaje("efecto"))
      x$Inversion <- x$Aumento / (1 + porcentaje("retorno"))
      x$Familia <- .rfmv_segmentos$Familia[match(datos$segmento(x$PerCod), .rfmv_segmentos$Segmento)]
      cbind(x, clientes()[match(x$PerCod, clientes()$PerCod), setdiff(names(clientes()), "PerCod")])
    })
    output$estado <- renderUI({
      tags$small(class = "text-muted", paste("Compras del PyG hasta el", .formato_fecha_crm(corte()), "·",
        sum(d()$Compras < 3L), "clientes con baja evidencia (una o dos compras)"))
    })
    # Indicadores ----
    .ana_cajas(output, ns, "kpis", .val_cajas, reactive({
      x <- d()
      libra <- .ana_total_libra(x)
      n <- function(v) .presupuesto_formato(v, "entero")
      # El rango del total sale de sumar los clientes en cada futuro simulado, no de sumar sus límites.
      i <- match(x$PerCod, modelo()$clientes$PerCod)
      total <- stats::quantile(colSums(modelo()$simuladas[i, , drop = FALSE] * x$Factor), c(0.1, 0.9), names = FALSE)
      positivos <- sort(x$CLV[x$CLV > 0], decreasing = TRUE)
      negativos <- x$CLV[x$CLV < 0]
      list(c(.presupuesto_formato(libra$MargenLibra, "unit"), n(sum(x$Sacos)), .ana_millones(sum(x$CLV)),
             .ana_millones(mean(x$CLV)),
             n(sum(x$SacosFuturos)), .presupuesto_formato(.presupuesto_razon(sum(utils::head(positivos, 10L)),
                                                                             sum(positivos)), "percent"),
             n(length(negativos)), "N/D"),
           c(.ana_calculo(libra), "Dentro de la ventana elegida",
             paste("Rango probable:", .ana_millones(total[1L]), "a", .ana_millones(total[2L])),
             paste("Promedio. Mediana:", .ana_millones(stats::median(x$CLV))), paste("En", horizonte(), "meses"),
             "Los 10 clientes de mayor valor", paste("Suman", .ana_millones(sum(negativos))),
             "Falta registrar el costo por canal"))
    }), "CLV negativo", function(caja) elegido$fijar(caja, d()$PerCod[d()$CLV < 0]))
    observeEvent(input$ver_todos, elegido$fijar("Clientes", d()$PerCod))
    # Valor ----
    output$distribucion <- plotly::renderPlotly({
      x <- d()$CLV / 1e6
      # Los valores muy altos quedan en la última barra para que se vean los demás.
      tope <- stats::quantile(x, 0.97, names = FALSE)
      marcas <- pretty(c(min(x, 0), max(tope, 0.01)), 14L)
      grupo <- cut(pmin(x, max(marcas)), marcas, include.lowest = TRUE)
      n <- as.integer(table(grupo))
      inicio <- utils::head(marcas, -1L)
      ultima <- seq_along(inicio) == length(inicio) & max(x) > max(marcas)
      texto <- ifelse(ultima, paste("Más de", .formato_cantidad(max(inicio))),
                      paste(vapply(inicio, .formato_cantidad, character(1)), "a",
                            vapply(marcas[-1L], .formato_cantidad, character(1))))
      p <- plotly::plot_ly(x = inicio + diff(marcas) / 2, y = n, type = "bar", height = 300, text = texto,
        textposition = "none", marker = list(color = ifelse(inicio < 0, .ana_colores[["gris"]],
                                                            .ana_colores[["rojo"]])),
        hovertemplate = .plotly_hover_crm("$%{text} MM", "Clientes", "%{y}"))
      .presupuesto_plot(p, list(hovermode = "closest", bargap = 0.08, showlegend = FALSE, margin = list(b = 50),
        xaxis = list(title = list(text = "CLV por cliente (COP millones)", standoff = 12)), yaxis = list(title = "")))
    })
    output$percentiles <- renderUI({
      q <- stats::quantile(d()$CLV, c(0.1, 0.25, 0.5, 0.75, 0.9), names = FALSE)
      tags$small(class = "text-muted", paste(paste0("Percentil ", c(10, 25, 50, 75, 90), ": ",
                                                    vapply(q, .ana_millones, character(1))), collapse = " · "))
    })
    output$concentracion <- plotly::renderPlotly({
      x <- sort(d()$CLV[d()$CLV > 0], decreasing = TRUE)
      validate(need(length(x) > 1L, "Se necesitan dos clientes con CLV positivo."))
      parte <- c(0, seq_along(x) / length(x))
      acumulado <- c(0, cumsum(x) / sum(x))
      p <- plotly::plot_ly(x = parte, y = acumulado, type = "scatter", mode = "lines", height = 300,
        fill = "tozeroy", fillcolor = plotly::toRGB(.ana_colores[["rojo"]], 0.1),
        line = list(color = .ana_colores[["rojo"]], width = 2), text = c(0, seq_along(x)),
        hovertemplate = "%{text} clientes (%{x:.0%})<br><b>Del valor</b> %{y:.0%}<extra></extra>")
      eje <- function(titulo) list(title = list(text = titulo, standoff = 12), range = c(0, 1.02), tickformat = ".0%")
      .presupuesto_plot(p, list(hovermode = "closest", showlegend = FALSE, margin = list(l = 60, b = 50),
                                xaxis = eje("Clientes"), yaxis = eje("CLV")))
    })
    output$dispersion <- plotly::renderPlotly({
      x <- d()[is.finite(d()$MargenLibra), , drop = FALSE]
      validate(need(nrow(x) > 0L, "Sin cierres con peso y tasa en la ventana elegida."))
      x$y <- x$CLV / 1e6
      texto <- paste0("<b>", htmltools::htmlEscape(x$Cliente), "</b><br>", x$Segmento, "<br>Margen histórico: ",
        vapply(x$MargenLibra, .ana_texto, character(1), "unit"), " US¢/lb<br>", .ana_calculo(x), "<br>CLV: ",
        vapply(x$CLV, .ana_millones, character(1)), " (",
        vapply(x$Bajo, .ana_millones, character(1)), " a ", vapply(x$Alto, .ana_millones, character(1)), ")")
      .ana_clicable(.ana_dispersion(x, "MargenLibra", "y", "Sacos", "Familia", .rfmv_familias,
        c("Margen histórico (US¢/lb)", "CLV futuro (COP millones)"), texto, alto = 780,
        cuadrantes = .ana_cuadrantes(x$MargenLibra, x$y, c("Bajo margen, se espera más", "Buen margen, se espera más",
          "Bajo margen, se espera poco", "Buen margen, se espera poco"), c("unit", "unit"))), ns("dispersion"))
    })
    .ana_clic(session, "dispersion", function(punto) {
      elegido$limpiar()
      ficha(unlist(punto$customdata)[1L])
    })
    output$negativos <- plotly::renderPlotly({
      x <- d()[d()$CLV < 0, , drop = FALSE]
      validate(need(nrow(x) > 0L, "Ningún cliente tiene CLV negativo."))
      x <- utils::head(x[order(x$CLV), , drop = FALSE], 10L)
      .ana_barras(stats::setNames(x$CLV / 1e6, x$Cliente), "CLV (COP millones)", "unit", 300)
    })
    # Comparación ----
    agrupado <- reactive({
      x <- .val_agrupar(d(), req(input$dimension))
      x[order(x$Grupo == "TOTAL", -x$CLV), , drop = FALSE]
    })
    output$grupos <- plotly::renderPlotly({
      medida <- req(input$medida)
      x <- utils::head(agrupado()[agrupado()$Grupo != "TOTAL", , drop = FALSE], 13L)
      dinero <- !medida %in% c("Clientes", "MargenLibra")
      .ana_barras(stats::setNames(if (dinero) x[[medida]] / 1e6 else x[[medida]], x$Grupo),
                  paste0(names(.val_medidas)[.val_medidas == medida], if (dinero) " (COP millones)"),
                  if (medida == "Clientes") "entero" else "unit", 398, if (medida == "MargenLibra") .ana_calculo(x))
    })
    grupos <- .ana_tabla("tabla_grupos", agrupado, reactive(c(
      Grupo = names(.val_dimensiones)[.val_dimensiones == input$dimension], Clientes = "Clientes", CLV = "CLV total",
      Promedio = "CLV promedio", Mediana = "CLV mediano", MargenLibra = "Margen histórico (US¢/lb)",
      Sacos = "Sacos históricos", Margen = "MNFCC histórico", Tasa = "Tasa promedio",
      SacosFuturos = "Sacos futuros", Negativos = "Con CLV negativo")),
      c(Clientes = "entero", CLV = "moneda_entera", Promedio = "moneda_entera", Mediana = "moneda_entera",
        MargenLibra = "unit", Sacos = "entero", Margen = "moneda_entera", Tasa = "moneda_unitaria",
        SacosFuturos = "entero", Negativos = "entero"),
      modo_seleccion = "fila", searchable = FALSE, nombre_archivo = "clv_grupos")
    observeEvent(grupos$seleccion(), {
      grupo <- grupos$seleccion()$fila$Grupo
      grupos$limpiar()
      x <- d()[[input$dimension]]
      x[is.na(x)] <- "Sin registrar"
      elegido$fijar(if (grupo == "TOTAL") "Clientes" else grupo, d()$PerCod[grupo == "TOTAL" | x == grupo])
    })
    output$evolucion <- plotly::renderPlotly({
      primero <- lubridate::floor_date(corte(), "quarter")
      cierres <- c(rev(seq(primero, by = "-3 months", length.out = 7L)) - 1, corte())
      tasa <- porcentaje("tasa", 100)
      total <- vapply(as.list(cierres), function(fecha) {
        # Un corte con poca historia no permite ajustar el modelo: queda vacío.
        m <- tryCatch(.val_modelo(margenes(), fecha, horizonte(), 0L), error = function(e) NULL)
        if (is.null(m)) return(NA_real_)
        x <- .clv_valor(m$acumuladas, m$clientes$MargenPorCompra, tasa)
        sum(x[m$clientes$PerCod %in% clientes()$PerCod]) / 1e6
      }, numeric(1))
      m <- matrix(total, dimnames = list(.formato_fecha_crm(cierres), "CLV total (COP millones)"))
      .ana_lineas(m, c("CLV total (COP millones)" = .ana_colores[["rojo"]]), "entero", "COP millones")
    })
    # Inversión y validación ----
    .ana_tabla("inversion", reactive({
      x <- .prosp_agrupar(d(), d()$Segmento, function(x) {
        data.frame(Clientes = nrow(x), CLV = sum(x$CLV), Aumento = sum(x$Aumento), Inversion = sum(x$Inversion),
                   PorCliente = mean(x$Inversion))
      })
      x[order(match(x$Grupo, c(.rfmv_segmentos$Segmento, "TOTAL"))), , drop = FALSE]
    }), c(Grupo = "Segmento RFMV", Clientes = "Clientes", CLV = "CLV", Aumento = "Aumento del valor (equilibrio)",
          Inversion = "Inversión máxima", PorCliente = "Inversión máxima por cliente"),
      c(Clientes = "entero", CLV = "moneda_entera", Aumento = "moneda_entera", Inversion = "moneda_entera",
        PorCliente = "moneda_entera"), searchable = FALSE, nombre_archivo = "clv_inversion")
    .ana_tabla("validacion", reactive({
      v <- .val_validar(margenes(), corte())
      validate(need(!is.null(v), "No hay historia suficiente en los cortes pasados para validar."))
      v <- v[v$PerCod %in% d()$PerCod, , drop = FALSE]
      validate(need(nrow(v) > 0L, "Sin clientes en los cortes pasados para los filtros activos."))
      medir <- function(x) {
        data.frame(Clientes = nrow(x), Estimado = sum(x$Estimado), Real = sum(x$Real),
                   Sesgo = .presupuesto_razon(sum(x$Estimado) - sum(x$Real), abs(sum(x$Real))),
                   Error = mean(abs(x$Estimado - x$Real)), ErrorReferencia = mean(abs(x$Referencia - x$Real)))
      }
      por_corte <- .prosp_agrupar(v, paste("Corte", .formato_fecha_crm(v$Corte)), medir)
      por_segmento <- .prosp_agrupar(v, datos$segmento(v$PerCod), medir)
      rbind(por_corte[por_corte$Grupo != "TOTAL", , drop = FALSE], por_segmento)
    }), c(Grupo = "Corte o segmento actual", Clientes = "Casos", Estimado = "Margen estimado", Real = "Margen real",
          Sesgo = "Sesgo", Error = "Error medio", ErrorReferencia = "Error de la referencia"),
      c(Clientes = "entero", Estimado = "moneda_entera", Real = "moneda_entera", Sesgo = "percent",
        Error = "moneda_entera", ErrorReferencia = "moneda_entera"), searchable = FALSE,
      nombre_archivo = "clv_validacion")
    # Detalle ----
    detalle <- reactive({
      x <- elegido$aplicar(d())
      x$Horizonte <- horizonte()
      x$TasaPromedio <- x$Tasa
      x$Tasa <- porcentaje("tasa", 100)
      x$Modelo <- paste("BG/NBD, racafeForecast", utils::packageVersion("racafeForecast"))
      x[order(-x$CLV), , drop = FALSE]
    })
    tabla <- .ana_tabla("detalle", detalle, c(PerCod = "Código", Cliente = "Cliente", Responsable = "Asesor",
      region = "Región", origen = "Origen", Estado = "Estado", Segmento = "Segmento RFMV",
      Antiguedad = "Antigüedad (años)",
      RecenciaDias = "Días desde la última compra", Compras = "Número de compras",
      ProbActivo = "Prob. de seguir activo",
      MargenLibra = "Margen histórico (US¢/lb)", Sacos = "Sacos históricos", Margen = "MNFCC histórico",
      TasaPromedio = "Tasa promedio", ComprasFuturas = "Compras esperadas",
      SacosFuturos = "Sacos futuros", CLV = "CLV futuro", Bajo = "Escenario bajo", Alto = "Escenario alto",
      Inversion = "Inversión máxima", Horizonte = "Horizonte (meses)", Tasa = "Tasa de descuento", Modelo = "Modelo"),
      c(Antiguedad = "decimal", RecenciaDias = "entero", Compras = "entero", ProbActivo = "percent",
        MargenLibra = "unit", Sacos = "entero", Margen = "moneda_entera", TasaPromedio = "moneda_unitaria",
        ComprasFuturas = "decimal", SacosFuturos = "entero", CLV = "moneda_entera",
        Bajo = "moneda_entera", Alto = "moneda_entera", Inversion = "moneda_entera", Horizonte = "entero",
        Tasa = "percent"), id_col = "PerCod", modo_seleccion = "fila", nombre_archivo = "clv_clientes")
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
      moneda <- function(v) .ana_texto(v, "moneda_entera")
      showModal(racafeForms::racafeModalDetail(title = "Valor del cliente", size = "subventana1", easy_close = TRUE,
        .titulo_dato(.cliente_etiqueta(x$PerCod, x$Cliente)),
        racafeForms::racafeInfoGrid(columns = 4, dato("Escenario bajo", moneda(x$Bajo)),
          dato("CLV base", moneda(x$CLV)),
          dato("Escenario alto", moneda(x$Alto)), dato("Inversión máxima", moneda(x$Inversion)),
          dato("Margen histórico (US¢/lb)", .ana_texto(x$MargenLibra, "unit")),
          dato("Margen por día de compra", moneda(x$MargenPorCompra)),
          dato("Compras esperadas", .ana_texto(x$ComprasFuturas, "decimal")),
          dato("Probabilidad de seguir activo", .ana_texto(x$ProbActivo, "percent"))),
        .nota_pie_crm(paste("Margen histórico calculado con", .ana_calculo(x))),
        .titulo_seccion("Margen esperado por trimestre", descripcion = paste("Antes y después del descuento, en",
                                                                           "millones de pesos.")),
        .prosp_grafica_ui(ns("ficha_flujos"), 260), .prosp_tabla_ui(ns("ficha_tabla"), searchable = FALSE),
        if (x$Compras < 3L) .nota("Baja evidencia: tiene una o dos compras.", "warning"),
        div(class = "d-flex flex-wrap", style = "gap:8px;", elegido$boton(),
            .boton(ns("consultar"), "Consulta por cliente", "user"))))
    }
    flujos <- reactive({
      m <- modelo()
      i <- which(m$clientes$PerCod == req(abierto()))
      req(length(i) == 1L)
      margen <- diff(c(0, m$acumuladas[i, ])) * m$clientes$MargenPorCompra[i]
      descontado <- margen * (1 + porcentaje("tasa", 100))^(-seq_len(m$meses) / 12)
      trimestre <- (seq_len(m$meses) - 1L) %/% 3L + 1L
      data.frame(Grupo = paste("Trimestre", unique(trimestre)), Margen = as.vector(tapply(margen, trimestre, sum)),
                 Descontado = as.vector(tapply(descontado, trimestre, sum)))
    })
    output$ficha_flujos <- plotly::renderPlotly({
      m <- as.matrix(flujos()[c("Margen", "Descontado")]) / 1e6
      dimnames(m) <- list(sub("Trimestre ", "T", flujos()$Grupo), c("Margen esperado", "En pesos de hoy"))
      .ana_lineas(m, c(`Margen esperado` = .ana_colores[["grafito"]], `En pesos de hoy` = .ana_colores[["rojo"]]),
                  "unit", "COP millones", 260)
    })
    .ana_tabla("ficha_tabla", flujos, c(Grupo = "Período", Margen = "Margen esperado", Descontado = "En pesos de hoy"),
               c(Margen = "moneda_entera", Descontado = "moneda_entera"), searchable = FALSE,
               nombre_archivo = "clv_flujos")
    observeEvent(input$consultar, {
      removeModal()
      consultar(abierto())
    })
  })
}
