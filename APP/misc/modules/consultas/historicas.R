# Consultas históricas: tendencia, comparación entre años y detalle por dimensión ----

# Dimensiones de cada vista; la primera es la inicial.
.historico_dimensiones <- list(
  historico_producto = c("Nombre comercial", "Marca", "Preparación"),
  historico_pais = "País", historico_cliente = "Cliente", historico_creador = "Usuario creador")
.historico_medidas <- c("Sacos" = "Sacos", "Pedidos" = "Pedidos", "Clientes" = "Clientes",
                        "MNFCC ($COP)" = "MNFCC", "Margen (US¢/lb)" = "Margen")
.historico_formatos <- c(Sacos = "entero", Pedidos = "entero", Clientes = "entero", MNFCC = "moneda_entera",
                         Margen = "unit")
.historico_cajas <- c(Sacos = "weight-hanging", Pedidos = "file-circle-check", Clientes = "users", MNFCC = "coins",
                      Margen = "percent")
.historico_periodos <- c("Trimestre" = "trimestre", "Mes" = "mes", "Año" = "anio")
.historico_colores <- c("#DA291C", "#1F77A4", "#D08A00", "#6A4FA3", "#2E9E6B")
.historico_colores_anio <- c("#DA291C", "#48515A", "#8A949E", "#C3C9CF")
.historico_metodologia <- list(
  .concepto("Sacos", "Volumen contratado, en sacos de 70 kg. Es la misma base de Presupuesto y Oportunidades."),
  .concepto("MNFCC", "Suma de los cierres del PyG vinculados a una línea de pedido. No muestra variación porque los",
            "pedidos recientes aún no cierran; indica qué parte de los sacos ya cerró."),
  .concepto("Margen (US¢/lb)", "Fórmula de Presupuesto, con esos mismos cierres. Se ubica en la fecha de su pedido."),
  .concepto("Tasa promedio", "Σ(sacos cerrados × tasa de la factura) ÷ Σ(sacos cerrados), en COP por dólar."),
  .concepto("Variación", "(Últimos 12 meses − 12 anteriores) ÷ 12 anteriores, hasta el final del rango, aunque queden",
            "meses fuera de él."))
.historico_glosario <- list(
  .concepto("Pedidos", "Vigentes (estado A), de la línea 20000 hasta el corte y con los filtros del panel derecho."),
  .concepto("Creación del pedido", "Ubica cada pedido en la fecha en que se creó."),
  .concepto("Mes de embarque", "Lo ubica en el mes pactado. Sin mes pactado, el pedido no aparece en ese calendario."),
  .concepto("Sin clasificar", "Volumen sin ese dato en la línea o que no se puede repartir entre sus líneas."))

# Pedidos vigentes por línea, con su creador y el margen de sus cierres.
.historico_base <- function(pub, operativo) {
  base <- .presupuesto_base(pub, operativo)
  d <- base$contratos
  if (is.null(d)) return(NULL)
  f <- base$financiero[which(base$financiero$llave %in% d$llave), , drop = FALSE]
  sumar <- function(x, filas) if (length(filas)) .dp_agregar(f$llave[filas], x[filas], d$llave) else NA_real_
  convertibles <- which(.presupuesto_convertible(f))
  d$cop <- sumar(f$MNFCC, seq_along(f$llave))
  d$cop_valido <- sumar(f$MNFCC, convertibles)
  d$sacos_valido <- sumar(f$sacos_cierre, convertibles)
  d$base_margen <- sumar(f$sacos_cierre * f$tasa_factura, convertibles)
  p <- operativo$pedidos
  d$`Usuario creador` <- .presupuesto_texto(p, "UsuarioCreacion")[match(d$pedido_id, p$pedido_id)]
  list(lineas = d, corte = base$corte)
}

# Suma las medidas por las claves indicadas; el margen se recalcula con los totales del grupo.
.historico_resumen <- function(d, claves = character()) {
  salida <- dplyr::summarise(dplyr::group_by(d, dplyr::across(dplyr::all_of(claves))),
    Sacos = .presupuesto_suma(sacos), Pedidos = dplyr::n_distinct(pedido_id),
    Clientes = dplyr::n_distinct(PerCod, na.rm = TRUE), MNFCC = .presupuesto_suma(cop),
    Margen = .presupuesto_razon(.presupuesto_suma(cop_valido), .presupuesto_factor * .presupuesto_suma(base_margen)),
    SacosCierre = .presupuesto_suma(sacos_valido), MnfccCierre = .presupuesto_suma(cop_valido),
    Tasa = .presupuesto_razon(.presupuesto_suma(base_margen), SacosCierre), Ultimo = max(creacion), .groups = "drop")
  as.data.frame(salida)
}

.historico_periodo <- function(fecha, tipo) {
  anio <- format(fecha, "%Y")
  switch(tipo, anio = anio, trimestre = paste0(anio, "-T", (as.integer(format(fecha, "%m")) + 2L) %/% 3L),
         mes = format(fecha, "%Y-%m"))
}

# Líneas de los 12 meses que terminan en una fecha, contados de día a día para no comparar un mes en curso
# con uno completo.
.historico_doce_meses <- function(d, hasta) {
  d[which(d$fecha > lubridate::add_with_rollback(hasta, -lubridate::years(1L)) & d$fecha <= hasta), , drop = FALSE]
}

# Matriz de períodos por elemento. Un período sin pedidos vale cero, pero sin cierres queda vacío.
.historico_matriz <- function(d, columna, periodos, elementos, medida) {
  resumen <- .historico_resumen(d[d[[columna]] %in% elementos, , drop = FALSE], c("periodo", columna))
  salida <- matrix(if (medida %in% c("Sacos", "Pedidos", "Clientes")) 0 else NA_real_, length(periodos),
                   length(elementos), dimnames = list(periodos, elementos))
  filas <- which(resumen$periodo %in% periodos)
  salida[cbind(resumen$periodo[filas], as.character(resumen[[columna]][filas]))] <- resumen[[medida]][filas]
  salida
}

.historico_variacion <- function(x) {
  if (!is.finite(x)) return("—")
  paste0(if (x > 0) "+", .presupuesto_formato(x, "percent"))
}

# Líneas de una matriz de períodos por serie, con el valor de todas las series al pasar el cursor. `calculo` agrega
# con qué sacos, MNFCC y tasa salió cada margen.
.historico_grafica <- function(matriz, etiquetas, colores, medida, calculo = NULL) {
  validate(need(any(is.finite(matriz)), "Sin datos para graficar en esta selección."))
  nombres <- htmltools::htmlEscape(strtrim(colnames(matriz), 32L))
  p <- plotly::plot_ly(height = 340)
  for (i in seq_len(ncol(matriz))) {
    texto <- vapply(matriz[, i], .presupuesto_formato, character(1), .historico_formatos[[medida]])
    if (!is.null(calculo)) texto <- paste0(texto, " (", calculo[, i], ")")
    p <- plotly::add_trace(p, x = etiquetas, y = matriz[, i], type = "scatter", mode = "lines+markers",
      name = nombres[i], line = list(color = colores[i], width = 2), marker = list(color = colores[i], size = 6),
      connectgaps = FALSE, text = texto, hovertemplate = paste0("<b>", nombres[i], "</b>: %{text}<extra></extra>"))
  }
  titulo <- names(.historico_medidas)[match(medida, .historico_medidas)]
  marcas <- etiquetas[seq(1L, length(etiquetas), ceiling(length(etiquetas) / 7))]
  .presupuesto_plot(p, list(showlegend = TRUE, legend = list(orientation = "h", y = -0.25), margin = list(b = 80),
    xaxis = list(title = "", type = "category", categoryorder = "array", categoryarray = etiquetas, tickangle = 0,
                 tickmode = "array", tickvals = marcas),
    yaxis = c(list(title = titulo), .presupuesto_marcas_eje(matriz, moneda = medida == "MNFCC"))))
}

# Interfaz común de las consultas históricas.
HistoricasUI <- function(id) {
  ns <- NS(id)
  dimensiones <- .historico_dimensiones[[id]]
  medidas <- .historico_medidas
  if (id == "historico_cliente") medidas <- medidas[medidas != "Clientes"]
  selector <- function(...) column(3, racafeForms::racafeInputSelect(..., uppercase = FALSE, empty = FALSE,
                                                                     search = FALSE))
  mes <- function(...) column(3, racafeForms::racafeInputMonth(...))
  grafica <- function(titulo, salida) {
    column(6, .titulo_seccion(titulo), div(class = "crm-plot-frame-compact",
                                           plotly::plotlyOutput(ns(salida), width = "100%", height = "340px")))
  }
  tabla <- function(salida) {
    racafeModulos::TablaVancouverUI(ns(salida), descargable = requireNamespace("writexl", quietly = TRUE))
  }
  hoy <- .HoyProductos()
  div(class = "crm-vista", h1(paste("Histórico por", tolower(.vistas[[id]]$titulo))), uiOutput(ns("estado")),
      fluidRow(
        if (length(dimensiones) > 1L) selector(ns("dimension"), "Agrupar por", dimensiones),
        selector(ns("medida"), "Medida", medidas),
        selector(ns("fecha"), "Fecha", c("Creación del pedido" = "creacion", "Mes de embarque" = "embarque")),
        selector(ns("periodo"), "Periodicidad", .historico_periodos),
        mes(ns("desde"), "Desde", value = as.Date(paste0(as.integer(format(hoy, "%Y")) - 2L, "-01-01"))),
        mes(ns("hasta"), "Hasta", value = hoy),
        column(6, .selector_clientes(ns("elementos"), "Comparar", multiple = TRUE,
                                     placeholder = "Todos; la gráfica muestra los 5 de mayor volumen"))),
      conditionalPanel("output.hay_datos", ns = ns,
        .titulo_seccion("Indicadores", metodologia = .historico_metodologia,
                        glosario = .historico_glosario), uiOutput(ns("kpis")),
        fluidRow(grafica("Tendencia", "tendencia"), grafica("Comparación entre años", "anios")),
        .titulo_seccion("Detalle", descripcion = "Totales del rango. La variación compara los sacos de 12 meses."),
        tabla("detalle"),
        .titulo_seccion("Serie histórica", descripcion = "Valores de la tendencia, del más reciente al más antiguo."),
        tabla("serie")))
}

# Servidor de una consulta histórica; todas comparten la misma base ya calculada.
HistoricasServer <- function(id, base, activa) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    # La base se calcula al abrir la primera consulta histórica, no al iniciar la sesión.
    visitada <- reactiveVal(FALSE)
    observeEvent(activa(), if (activa()) visitada(TRUE))
    # Selección ----
    columna <- reactive({
      opciones <- .historico_dimensiones[[id]]
      if (length(opciones) == 1L) opciones else req(input$dimension)
    })
    lineas <- reactive({
      req(visitada())
      d <- base()$lineas
      if (is.null(d)) return(NULL)
      req(input$fecha)
      d$fecha <- if (input$fecha == "creacion") d$creacion else .dp_fecha(paste0(d$mes_embarque, "-01"))
      d$elemento <- replace(d[[columna()]], is.na(d[[columna()]]), "Sin clasificar")
      d$total <- rep("Total", nrow(d))
      d
    })
    observeEvent(lineas(), {
      d <- .historico_resumen(lineas(), "elemento")
      opciones <- d$elemento[order(-d$Sacos)]
      updateSelectizeInput(session, "elementos", choices = opciones, server = TRUE,
                           selected = intersect(input$elementos, opciones))
    })
    filtradas <- reactive({
      d <- lineas()
      elegidos <- intersect(input$elementos, d$elemento)
      if (length(elegidos)) d <- d[d$elemento %in% elegidos, , drop = FALSE]
      d
    })
    rango <- reactive({
      limites <- as.Date(format(.dp_fecha(as.character(c(input$desde, input$hasta))), "%Y-%m-01"))
      if (length(limites) != 2L || anyNA(limites) || limites[1L] > limites[2L]) return(NULL)
      limites[2L] <- seq(limites[2L], by = "month", length.out = 2L)[2L] - 1
      # Después del corte no hay pedidos creados: esos meses no son ceros.
      if (identical(input$fecha, "creacion")) limites[2L] <- min(limites[2L], base()$corte)
      if (limites[1L] <= limites[2L]) limites
    })
    visibles <- reactive({
      req(rango())
      d <- filtradas()
      d[which(d$fecha >= rango()[1L] & d$fecha <= rango()[2L]), , drop = FALSE]
    })
    hay_datos <- reactive(!is.null(lineas()) && !is.null(rango()) && nrow(visibles()) > 0L)
    output$hay_datos <- reactive(hay_datos())
    outputOptions(output, "hay_datos", suspendWhenHidden = FALSE)
    output$estado <- renderUI({
      if (is.null(lineas())) return(.nota("Los datos de pedidos todavía no están disponibles.", "muted"))
      if (is.null(rango())) return(.nota("Seleccione un rango de meses válido, anterior al corte.", "warning"))
      if (!hay_datos()) return(.nota("Sin pedidos para esta selección.", "empty"))
      tags$small(class = "text-muted", paste("Pedidos creados hasta el corte del", .formato_fecha_crm(base()$corte)))
    })
    calculo <- function(d) .presupuesto_detalle_unitario(d$SacosCierre, d$MnfccCierre, d$Tasa)
    # Indicadores ----
    ultimos <- reactive(.historico_doce_meses(filtradas(), rango()[2L]))
    anteriores <- reactive({
      .historico_doce_meses(filtradas(), lubridate::add_with_rollback(rango()[2L], -lubridate::years(1L)))
    })
    totales <- reactive({
      req(hay_datos())
      lapply(list(actual = visibles(), ultimos = ultimos(), anteriores = anteriores()), .historico_resumen)
    })
    output$kpis <- renderUI({
      d <- totales()
      div(class = "crm-pedido-kpis mb-2", lapply(names(.historico_cajas), function(medida) {
        cambio <- .presupuesto_razon(d$ultimos[[medida]], d$anteriores[[medida]]) - 1
        cerrados <- .presupuesto_suma(visibles()$sacos[is.finite(visibles()$cop)])
        .traza_caja(paste0("caja_", medida), ns, names(.historico_medidas)[match(medida, .historico_medidas)],
                    .historico_cajas[[medida]], .presupuesto_formato(d$actual[[medida]], .historico_formatos[[medida]]),
                    if (medida == "MNFCC") {
                      paste("Sacos con cierre:",
                            .presupuesto_formato(.presupuesto_razon(cerrados, d$actual$Sacos), "percent"))
                    } else paste0("Últimos 12 meses: ", .historico_variacion(cambio),
                                  if (medida == "Margen") paste0(" · ", calculo(d$actual))))
      }))
    })
    for (nombre in names(.historico_cajas)) local({
      medida <- nombre
      racafeModulos::cajaValor_server(paste0("caja_", medida), reactive({
        .presupuesto_formato(totales()$actual[[medida]], .historico_formatos[[medida]])
      }), formato = NULL, formatear = function(valor) tags$span(valor))
    })
    # Detalle ----
    detalle <- reactive({
      req(hay_datos())
      d <- .historico_resumen(visibles(), "elemento")
      sacos <- function(x) {
        x <- .historico_resumen(x, "elemento")
        x$Sacos[match(d$elemento, x$elemento)]
      }
      d$Participación <- .presupuesto_razon(d$Sacos, .presupuesto_suma(d$Sacos))
      d$Actual <- sacos(ultimos())
      d$Anterior <- sacos(anteriores())
      d$Variación <- .presupuesto_razon(replace(d$Actual, is.na(d$Actual), 0), d$Anterior) - 1
      columnas <- c("elemento", "Sacos", "Participación", "Actual", "Anterior", "Variación", "Pedidos",
                    if (id != "historico_cliente") "Clientes", "MNFCC", "SacosCierre", "Tasa",
                    "Margen", "Ultimo")
      d[order(-d$Sacos), columnas, drop = FALSE]
    })
    formato <- function(tipo) list(cell = function(valor) .presupuesto_formato(valor, tipo))
    .tabla_completa("detalle", detalle, nombre_archivo = id,
      col_labels = reactive(c(elemento = columna(), Actual = "Últimos 12 meses", Anterior = "12 meses anteriores",
                              MNFCC = "MNFCC ($COP)", SacosCierre = "Sacos cerrados",
                              Tasa = "Tasa promedio", Margen = "Margen (US¢/lb)", Ultimo = "Último pedido")),
      col_specs = list(Sacos = formato("entero"), Participación = formato("percent"), Actual = formato("entero"),
                       Anterior = formato("entero"),
                       Variación = list(cell = .historico_variacion, style = function(valor) {
                         if (is.finite(valor) && valor < 0) list(color = .presupuesto_semaforo[["bajo"]])
                       }),
                       Pedidos = formato("entero"), Clientes = formato("entero"), MNFCC = formato("moneda_entera"),
                       SacosCierre = formato("entero"), Tasa = formato("moneda_unitaria"),
                       Margen = formato("unit"), Ultimo = list(cell = function(valor) .formato_fecha_crm(valor))))
    # Tendencia y comparación entre años ----
    # Los elementos se eligen por volumen, no por la medida, para que cada uno conserve su color al cambiarla.
    matriz <- function(tipo, campo, elementos, medida = input$medida) {
      d <- visibles()
      d$periodo <- .historico_periodo(d$fecha, tipo)
      periodos <- unique(.historico_periodo(seq(rango()[1L], rango()[2L], by = "month"), tipo))
      .historico_matriz(d, campo, periodos, elementos, medida)
    }
    partes <- function(tipo, campo, elementos) {
      if (input$medida != "Margen") return(NULL)
      calculo(lapply(stats::setNames(nm = c("SacosCierre", "MnfccCierre", "Tasa")), matriz, tipo = tipo, campo = campo,
                     elementos = elementos))
    }
    serie <- reactive({
      req(hay_datos(), input$medida, input$periodo)
      matriz(input$periodo, "elemento", utils::head(detalle()$elemento, length(.historico_colores)))
    })
    etiquetas <- function(periodos) {
      if (identical(input$periodo, "trimestre")) return(sub("^(\\d+)-(T\\d)$", "\\2 \\1", periodos))
      .etiquetas_mes_crm(periodos)
    }
    output$tendencia <- plotly::renderPlotly({
      d <- serie()
      .historico_grafica(d, etiquetas(rownames(d)), .historico_colores, input$medida,
                         partes(input$periodo, "elemento", colnames(d)))
    })
    output$anios <- plotly::renderPlotly({
      req(hay_datos(), input$medida)
      mensual <- matriz("mes", "total", "Total")
      anios <- utils::head(rev(unique(substr(rownames(mensual), 1L, 4L))), length(.historico_colores_anio))
      por_anio <- function(m) vapply(anios, function(anio) {
        unname(m[match(sprintf("%s-%02d", anio, 1:12), rownames(mensual)), 1L])
      }, m[rep(1L, 12L), 1L])
      notas <- partes("mes", "total", "Total")
      .historico_grafica(por_anio(mensual), .meses_abreviados_crm, .historico_colores_anio, input$medida,
                         if (!is.null(notas)) por_anio(notas))
    })
    tabla_serie <- reactive({
      d <- serie()
      total <- matriz(input$periodo, "total", "Total")
      salida <- data.frame(Período = etiquetas(rownames(d)), d, Total = total[, 1L], check.names = FALSE)
      salida[rev(seq_len(nrow(salida))), , drop = FALSE]
    })
    .tabla_completa("serie", tabla_serie, searchable = FALSE,
      nombre_archivo = paste0(id, "_serie"), col_specs = reactive({
        campos <- names(tabla_serie())[-1L]
        stats::setNames(rep(list(formato(.historico_formatos[[input$medida]])), length(campos)), campos)
      }))
  })
}
