# Eficiencia por canal de adquisición ----

.cnl_dimensiones <- c("Canal" = "origen", .ana_dimensiones, "Segmento RFMV" = "Segmento")
.cnl_horizontes <- c("Hasta la fecha de corte" = "0", "30 días" = "30", "60 días" = "60", "90 días" = "90",
                     "180 días" = "180", "365 días" = "365")
.cnl_hitos <- c("Hasta el primer pedido" = "CLIENTE", "Hasta la primera compra" = "Compra1",
                "Hasta la segunda compra" = "Compra2")
.cnl_medidas <- c("Contactos" = "Contactos", "Clientes adquiridos" = "Clientes", "Conversión" = "Conversion",
                  "Sacos" = "Sacos", "Margen (COP)" = "Margen", "Margen por contacto (COP)" = "MargenContacto")
.cnl_medidas_cohorte <- c("Conversión" = "Conversion", "Sacos por contacto" = "SacosContacto",
                          "Margen por contacto (COP millones)" = "MargenContacto")
.cnl_etiquetas <- c(Contactos = "Contactos", Clientes = "Clientes adquiridos", Conversion = "Conversión",
  Rango = "Rango de la conversión (95 %)", Activacion = "Activación", Economica = "Conversión económica",
  Descarte = "Descarte", Dias = "Días al primer pedido, mediana", DiasCompra = "Días a la primera compra, mediana",
  Recurrencia = "Recurrencia", Sacos = "Sacos", Margen = "Margen", MargenContacto = "Margen por contacto",
  MargenCliente = "Margen por cliente", SacosContacto = "Sacos por contacto", SacosCliente = "Sacos por cliente",
  MargenSaco = "Margen por saco")
.cnl_formatos <- c(Contactos = "entero", Clientes = "entero", Conversion = "percent", Activacion = "percent",
  Economica = "percent", Descarte = "percent", Dias = "entero", DiasCompra = "entero", Recurrencia = "percent",
  Sacos = "entero", Margen = "moneda_entera", MargenContacto = "moneda_entera", MargenCliente = "moneda_entera",
  SacosContacto = "decimal", SacosCliente = "decimal", MargenSaco = "moneda_entera")
.cnl_cajas <- c(Contactos = "address-card", `Clientes adquiridos` = "handshake", Conversión = "filter",
                Descarte = "user-xmark", `Días al primer pedido` = "stopwatch", Sacos = "weight-hanging",
                Margen = "coins", `Costo por cliente (CAC)` = "scale-balanced")
.cnl_metodologia <- list(
  .concepto("Población", "Registros de prospección creados en las fechas de adquisición. Quedan por fuera la carga",
            "inicial y quienes ya compraban antes de registrarse."),
  .concepto("Horizonte", "Con un horizonte, todos los contactos se miden en los mismos días desde su registro y solo",
            "cuentan los que ya los cumplieron. Sin él, los contactos recientes han tenido menos tiempo."),
  .concepto("Conversión", "Clientes adquiridos ÷ contactos."),
  .concepto("Rango de la conversión", "Intervalo de Wilson del 95 %. Entre menos contactos, más ancho."),
  .concepto("Activación", "Clientes con compra en el PyG ÷ clientes adquiridos."),
  .concepto("Conversión económica", "Clientes con compra en el PyG ÷ contactos."),
  .concepto("Recurrencia", "Compradores con dos o más días de compra ÷ compradores."),
  .concepto("Sacos y margen", "Cierres del PyG desde el registro del contacto. El margen por contacto reparte entre",
            "todos, incluso los que no compraron."),
  .concepto("Incidencia acumulada", "Parte de los contactos que ya compró, o se descartó, tantos días después del",
            "registro (Aalen-Johansen). Los contactos abiertos cuentan hasta el corte y un descarte cierra la",
            "posibilidad de comprar."),
  .concepto("Índice de concentración", "Suma de (sacos del cliente ÷ sacos del canal)². Cerca de 1, depende de uno",
            "solo."),
  .concepto("CAC", "N/D: falta registrar el costo de cada canal. No se estima sin ese dato."))
.cnl_glosario <- list(
  .concepto("Canal", "El primer origen que se registró para la empresa. Editarlo después no cambia su historia."),
  .concepto("Cliente adquirido", "Contacto con un pedido vigente posterior a su registro."),
  .concepto("Primera compra", "Primer cierre en el PyG. Es posterior al primer pedido."),
  .concepto("Descarte", "Contacto que hoy está descartado."),
  .concepto("N/D", "Sin denominador o sin tiempo suficiente para medir."),
  .concepto("Comparación", "Describe lo ocurrido. No prueba que el canal sea la causa."))

# Cálculo ----

# Un renglón por empresa con la fecha de cada hito a la fecha de corte.
.cnl_empresas <- function(recorrido, eventos, ventas, corte) {
  d <- recorrido[which(recorrido$ingreso_registro <= corte), , drop = FALSE]
  registros <- eventos[eventos$tipo == "REGISTRO", , drop = FALSE]
  primero <- registros$motivo[match(d$empresa_id, registros$empresa_id)]
  d$origen <- ifelse(is.na(primero), d$origen, primero)
  d$origen[is.na(d$origen)] <- "Sin registrar"
  d$Descarte <- replace(d$ingreso, d$resultado != "Descartada", NA)
  i <- match(ventas$PerCod, d$PerCod)
  v <- ventas[which(ventas$sacos > 0 & ventas$fecha >= d$ingreso_registro[i]), , drop = FALSE]
  v <- unique(v[order(v$PerCod, v$fecha), c("PerCod", "fecha")])
  numero <- stats::ave(seq_len(nrow(v)), v$PerCod, FUN = seq_along)
  for (n in 1:2) d[[paste0("Compra", n)]] <- v$fecha[numero == n][match(d$PerCod, v$PerCod[numero == n])]
  hitos <- c(.prosp_previas, "CLIENTE", "Compra1", "Compra2", "Descarte")
  d[hitos] <- lapply(d[hitos], function(x) replace(x, which(x > corte), NA))
  d$exposicion <- as.numeric(corte - d$ingreso_registro)
  d
}

# Deja lo ocurrido en los días del horizonte y los contactos que ya los cumplieron.
.cnl_medidas_empresa <- function(d, ventas, corte, horizonte = 0) {
  if (horizonte > 0) {
    d <- d[d$exposicion >= horizonte, , drop = FALSE]
    hitos <- c(.prosp_previas, "CLIENTE", "Compra1", "Compra2", "Descarte")
    d[hitos] <- lapply(d[hitos], function(x) replace(x, which(x > d$ingreso_registro + horizonte), NA))
  }
  i <- match(ventas$PerCod, d$PerCod)
  hasta <- if (horizonte > 0) d$ingreso_registro[i] + horizonte else rep(corte, length(i))
  dentro <- which(!is.na(i) & ventas$fecha >= d$ingreso_registro[i] & ventas$fecha <= hasta)
  d$SacosPyG <- .ana_sumar(ventas$PerCod[dentro], ventas$sacos[dentro], d$PerCod)
  d$MargenPyG <- .ana_sumar(ventas$PerCod[dentro], ventas$margen[dentro], d$PerCod)
  d
}

# Indicadores de un grupo de empresas; NA si falta el denominador.
.cnl_medir <- function(d) {
  n <- nrow(d)
  clientes <- sum(!is.na(d$CLIENTE))
  compradores <- sum(!is.na(d$Compra1))
  mediana <- function(hito) stats::median(as.numeric(d[[hito]] - d$ingreso_registro), na.rm = TRUE)
  sacos <- sum(d$SacosPyG)
  margen <- sum(d$MargenPyG)
  rango <- if (n) suppressWarnings(stats::prop.test(clientes, n, correct = FALSE)$conf.int) else c(NA, NA)
  data.frame(Contactos = n, Clientes = clientes, Conversion = .presupuesto_razon(clientes, n),
    Rango = paste(.presupuesto_formato(rango[1L], "percent"), "a", .presupuesto_formato(rango[2L], "percent")),
    Activacion = .presupuesto_razon(compradores, clientes), Economica = .presupuesto_razon(compradores, n),
    Descarte = .presupuesto_razon(sum(!is.na(d$Descarte)), n), Dias = mediana("CLIENTE"),
    DiasCompra = mediana("Compra1"), Recurrencia = .presupuesto_razon(sum(!is.na(d$Compra2)), compradores),
    Sacos = sacos, Margen = margen, MargenContacto = .presupuesto_razon(margen, n),
    MargenCliente = .presupuesto_razon(margen, clientes), SacosContacto = .presupuesto_razon(sacos, n),
    SacosCliente = .presupuesto_razon(sacos, clientes), MargenSaco = .presupuesto_razon(margen, sacos))
}

# Incidencia acumulada de un hito cuando el otro resultado impide que ocurra (Aalen-Johansen).
.cnl_incidencia <- function(d, hito) {
  compra <- as.numeric(d$CLIENTE - d$ingreso_registro)
  descarte <- as.numeric(d$Descarte - d$ingreso_registro)
  causa <- ifelse(!is.na(compra), "CLIENTE", ifelse(!is.na(descarte), "Descarte", ""))
  tiempo <- pmax(0, ifelse(causa == "CLIENTE", compra, ifelse(causa == "Descarte", descarte, d$exposicion)))
  dias <- sort(unique(tiempo[nzchar(causa)]))
  siguen <- 1
  acumulado <- 0
  valores <- numeric(length(dias))
  for (i in seq_along(dias)) {
    expuestos <- sum(tiempo >= dias[i])
    acumulado <- acumulado + siguen * sum(tiempo == dias[i] & causa == hito) / expuestos
    siguen <- siguen * (1 - sum(tiempo == dias[i] & nzchar(causa)) / expuestos)
    valores[i] <- acumulado
  }
  data.frame(dias = c(0, dias, max(tiempo)), parte = c(0, valores, acumulado))
}

# Cohortes por mes de registro en cada horizonte; NA si algún contacto del mes aún no cumple los días.
.cnl_cohortes <- function(d, ventas, corte, medida) {
  horizontes <- as.numeric(.cnl_horizontes[-1L])
  mes <- format(d$ingreso_registro, "%Y-%m")
  meses <- sort(unique(mes), decreasing = TRUE)
  m <- vapply(horizontes, function(h) {
    x <- .cnl_medidas_empresa(d, ventas, corte, h)
    completos <- table(factor(format(x$ingreso_registro, "%Y-%m"), meses)) == table(factor(mes, meses))
    vapply(seq_along(meses), function(i) {
      if (completos[i]) .cnl_medir(x[format(x$ingreso_registro, "%Y-%m") == meses[i], , drop = FALSE])[[medida]] else
        NA_real_
    }, numeric(1))
  }, numeric(length(meses)))
  matrix(m, length(meses), dimnames = list(.etiquetas_mes_crm(meses), paste(horizontes, "días")))
}

.cnl_concentracion <- function(d) {
  x <- sort(d$SacosPyG[d$SacosPyG > 0], decreasing = TRUE)
  data.frame(Compradores = length(x), Principales = .presupuesto_razon(sum(utils::head(x, 5L)), sum(x)),
             HHI = if (length(x)) sum((x / sum(x))^2) else NA_real_,
             Mediana = stats::median(d$MargenPyG[!is.na(d$Compra1)]),
             Antiguedad = stats::median(d$exposicion[!is.na(d$Compra1)]))
}

# Vista ----

CanalesUI <- function(id) {
  ns <- NS(id)
  hoy <- .HoyProductos()
  comparacion <- tagList(
    fluidRow(
      .ana_mitad(.titulo_seccion("Resultado por canal",
                                 .ana_control(ns, "medida", NULL, .cnl_medidas, empty = FALSE)),
                 .prosp_grafica_ui(ns("canales"), 320)),
      .ana_mitad(.titulo_seccion("Contactos y conversión", lectura = list(
        .concepto("Derecha", "El canal trae más contactos."), .concepto("Arriba", "Convierte una parte mayor."),
        .concepto("Tamaño", "Clientes adquiridos."),
        .concepto("Cuidado", "Con pocos contactos la conversión cambia mucho; mire su rango en la tabla."))),
        .prosp_grafica_ui(ns("dispersion"), 320))),
    .titulo_seccion("Indicadores por canal", descripcion = "Haga clic en un canal para ver sus empresas."),
    .prosp_tabla_ui(ns("tabla"), searchable = FALSE),
    .titulo_seccion("Participación", descripcion = paste("Parte de cada canal en el total. El margen no se reparte si",
                                                        "el total no es positivo.")),
    .prosp_grafica_ui(ns("participacion"), 320))
  tiempos <- tagList(
    .titulo_seccion("Embudo por canal", descripcion = paste("Contactos que llegaron a cada etapa o a una posterior,",
      "aunque se hayan saltado alguna. El descarte es una salida, no una etapa.")),
    .prosp_grafica_ui(ns("embudo"), 320),
    fluidRow(
      .ana_mitad(.titulo_seccion("Tiempos por canal",
                                 .ana_control(ns, "hito", NULL, .cnl_hitos, empty = FALSE), lectura = list(
        .concepto("Caja", "La mitad central de los casos; la línea de adentro es la mediana."),
        .concepto("Puntos", "Casos muy distintos a los demás."),
        .concepto("Cuidado", "Solo incluye a quienes ya llegaron."))), .prosp_grafica_ui(ns("tiempos"), 360)),
      .ana_mitad(.titulo_seccion("Avance en el tiempo",
        .ana_control(ns, "salida", NULL, c("Primer pedido" = "CLIENTE", "Descarte" = "Descarte"), empty = FALSE),
        lectura = list(
          .concepto("Horizontal", "Días desde el registro del contacto."),
          .concepto("Vertical", "Parte que ya compró, o que se descartó."),
          .concepto("Curvas", "El total y los tres canales con más contactos."))),
        .prosp_grafica_ui(ns("incidencia"), 360))))
  valor <- tagList(
    fluidRow(
      .ana_mitad(.titulo_seccion("Volumen y margen por cliente", lectura = list(
        .concepto("Derecha", "Cada cliente del canal compra más sacos."),
        .concepto("Arriba", "Cada cliente deja más margen."), .concepto("Tamaño", "Clientes adquiridos."),
        .concepto("Margen por saco", "Está en el recuadro y en la tabla."))), .prosp_grafica_ui(ns("valor"), 380)),
      .ana_mitad(.titulo_seccion("Segmentos RFMV por canal", descripcion = paste("Clientes con compras. Un canal",
        "reciente tiene menos historia; compare la antigüedad en la tabla.")), .prosp_grafica_ui(ns("rfmv"), 380))),
    .titulo_seccion("Concentración"), .prosp_tabla_ui(ns("concentracion"), searchable = FALSE))
  cohortes <- tagList(
    fluidRow(.ana_elegir(ns, "canal", "Canal", NULL, empty_label = "Todos"),
             .ana_elegir(ns, "medida_cohorte", "Medida", .cnl_medidas_cohorte, empty = FALSE)),
    .titulo_seccion("Cohortes por mes de registro", descripcion = paste("Resultado a los mismos días de cada contacto.",
      "Una celda vacía es N/D: el mes aún no cumple ese tiempo.")),
    .prosp_grafica_ui(ns("cohortes"), 420),
    fluidRow(.ana_mitad(.titulo_seccion("Por mes de registro"), .prosp_grafica_ui(ns("registro"), 300)),
             .ana_mitad(.titulo_seccion("Sacos por mes de compra"), .prosp_grafica_ui(ns("compra"), 300))))
  div(class = "crm-vista", .ana_encabezado(ns, .vistas[[id]]$titulo), .prosp_fuente_ui(ns),
      fluidRow(column(12, class = "col-lg-6", racafeForms::racafeInputDateRange("adquisicion", "Fechas de adquisición",
                 start = .ana_ventana(24L)(hoy) + 1, end = hoy, max = hoy, ns = ns)),
               .ana_columna(racafeForms::racafeInputDate("corte", "Corte de seguimiento", value = hoy, max = hoy,
                                                         ns = ns)),
               .ana_elegir(ns, "horizonte", "Horizonte", .cnl_horizontes, empty = FALSE)),
      .ana_filtros_ui(ns, .cnl_dimensiones), uiOutput(ns("estado")),
      .titulo_seccion("Indicadores", metodologia = .cnl_metodologia, glosario = .cnl_glosario), uiOutput(ns("kpis")),
      racafeForms::racafeTabs(id = ns("seccion"), engine = "bs4dash", tabPanel("Canales", comparacion),
                              tabPanel("Embudo y tiempos", tiempos), tabPanel("Valor", valor),
                              tabPanel("Cohortes", cohortes)),
      .titulo_seccion("Detalle de empresas"), uiOutput(ns("seleccion")),
      .prosp_tabla_ui(ns("detalle"), texto = "Haga clic en una empresa para abrir su ficha."),
      .plegable_crm(ns("calidad"), "Calidad de la información", .prosp_tabla_ui(ns("tabla_calidad"),
                                                                              searchable = FALSE)))
}

# Usa la base de Prospección, con sus datos reales o simulados.
Canales <- function(id, datos, prosp, acciones) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    .prosp_fuente_server(input, output, session, prosp)
    elegido <- .ana_seleccion(input, output, session, "empresa_id")
    corte <- reactive({
      fecha <- .dp_fecha(as.character(input$corte))
      validate(need(length(fecha) == 1L && !is.na(fecha), "Elija el corte de seguimiento."))
      min(fecha, prosp$fuente()$corte)
    })
    horizonte <- reactive(as.numeric(req(input$horizonte)))
    observeEvent(input$restablecer, {
      hoy <- .HoyProductos()
      racafeForms::racafeUpdateDateRange(session, "adquisicion", start = .ana_ventana(24L)(hoy) + 1, end = hoy)
      racafeForms::racafeUpdateDate(session, "corte", value = hoy)
      racafeForms::racafeUpdateSelect(session, "horizonte", selected = "0")
      elegido$limpiar()
    })
    # Datos ----
    ventas <- reactive({
      v <- if (prosp$simulado()) prosp$fuente()$operacional$ventas else datos$ventas()
      v[v$fecha <= corte(), , drop = FALSE]
    })
    recorrido <- reactive(.prosp_recorrido(prosp$base(), prosp$eventos()))
    empresas <- reactive({
      d <- .cnl_empresas(recorrido(), prosp$eventos(), ventas(), corte())
      if (!prosp$simulado()) {
        d$Segmento <- datos$segmento(d$PerCod)
      } else {
        x <- .rfmv_base(ventas(), corte(), .ana_ventana(12L), .ana_ventana(6L))
        d$Segmento <- x$Segmento[match(d$PerCod, x$PerCod)]
      }
      d$Segmento[is.na(d$Segmento) | is.na(d$Compra1)] <- .rfmv_sin_compras
      d
    })
    filtradas <- .ana_filtros(input, session, empresas, .cnl_dimensiones)
    adquiridas <- reactive({
      rango <- input$adquisicion
      validate(need(length(rango) == 2L && !anyNA(rango) && rango[1L] <= rango[2L],
                    "Elija la fecha inicial y la final."))
      x <- filtradas()
      x <- x[x$ingreso_registro >= rango[1L] & x$ingreso_registro <= rango[2L], , drop = FALSE]
      validate(need(nrow(x) > 0L, "Sin contactos registrados en esas fechas con los filtros activos."))
      x
    })
    d <- reactive({
      x <- .cnl_medidas_empresa(adquiridas(), ventas(), corte(), horizonte())
      validate(need(nrow(x) > 0L, "Ningún contacto ha cumplido ese horizonte. Elija uno menor."))
      x
    })
    output$estado <- renderUI({
      fuera <- nrow(adquiridas()) - nrow(d())
      tags$small(class = "text-muted", paste0("Seguimiento hasta el ", .formato_fecha_crm(corte()),
        if (fuera) paste0(" · ", fuera, " contactos aún no cumplen el horizonte y no se cuentan")))
    })
    canales <- reactive({
      x <- .prosp_agrupar(d(), d()$origen, .cnl_medir)
      x[order(x$Grupo == "TOTAL", -x$Contactos), , drop = FALSE]
    })
    sin_total <- reactive(canales()[canales()$Grupo != "TOTAL", , drop = FALSE])
    # Indicadores ----
    .ana_cajas(output, ns, "kpis", .cnl_cajas, reactive({
      x <- canales()[canales()$Grupo == "TOTAL", , drop = FALSE]
      f <- function(campo) .ana_texto(x[[campo]], .cnl_formatos[[campo]])
      list(c(f("Contactos"), f("Clientes"), f("Conversion"), f("Descarte"), f("Dias"), f("Sacos"),
             .ana_millones(x$Margen), "N/D"),
           c(paste("De", nrow(sin_total()), "canales"),
             paste(f("Activacion"), "ya tiene compra en el PyG"), paste("Rango del 95 %:", x$Rango),
             "Parte de los contactos", paste("Mediana. A la primera compra:", f("DiasCompra")),
             paste(f("SacosCliente"), "por cliente"), paste(f("MargenContacto"), "por contacto"),
             "Falta registrar el costo por canal"))
    }), c("Clientes adquiridos", "Descarte"), function(caja) {
      elegido$fijar(caja, d()$empresa_id[!is.na(d()[[if (caja == "Descarte") "Descarte" else "CLIENTE"]])])
    })
    # Canales ----
    ver_canal <- function(canal) elegido$fijar(canal, d()$empresa_id[d()$origen == canal])
    output$canales <- plotly::renderPlotly({
      medida <- req(input$medida)
      .ana_clicable(.ana_barras(stats::setNames(sin_total()[[medida]], sin_total()$Grupo),
                                names(.cnl_medidas)[.cnl_medidas == medida], .cnl_formatos[[medida]], 320),
                    ns("canales"))
    })
    .ana_clic(session, "canales", function(punto) ver_canal(punto$y))
    burbujas <- function(x, y, titulos, campos, alto) {
      a <- sin_total()
      a$Todos <- "Canal"
      textos <- lapply(campos, function(campo) {
        paste0(.cnl_etiquetas[[campo]], ": ", vapply(a[[campo]], .ana_texto, character(1), .cnl_formatos[[campo]]))
      })
      texto <- paste0("<b>", htmltools::htmlEscape(a$Grupo), "</b><br>", do.call(paste, c(textos, sep = "<br>")))
      p <- .ana_dispersion(a, x, y, "Clientes", "Todos", c(Canal = .ana_colores[["rojo"]]), titulos, texto, alto = alto)
      validos <- is.finite(a[[x]]) & is.finite(a[[y]])
      # Los estilos ponen las etiquetas en mayúsculas: se anotan los nombres junto a cada círculo.
      plotly::layout(p, annotations = lapply(which(validos), function(i) {
        list(x = a[[x]][i], y = a[[y]][i], text = htmltools::htmlEscape(a$Grupo[i]), showarrow = FALSE, yshift = 22,
             font = list(size = 11, color = "#48515A"))
      }), margin = list(t = 35, b = 60))
    }
    output$dispersion <- plotly::renderPlotly({
      p <- burbujas("Contactos", "Conversion", c("Contactos", "Conversión"),
                    c("Contactos", "Clientes", "Conversion"), 320)
      .ana_clicable(plotly::layout(p, yaxis = list(tickformat = ".0%")), ns("dispersion"))
    })
    .ana_clic(session, "dispersion", function(punto) ver_canal(unlist(punto$customdata)[1L]))
    tabla <- .ana_tabla("tabla", canales, c(Grupo = "Canal", .cnl_etiquetas), .cnl_formatos, modo_seleccion = "fila",
                        searchable = FALSE, nombre_archivo = "canales")
    observeEvent(tabla$seleccion(), {
      canal <- tabla$seleccion()$fila$Grupo
      tabla$limpiar()
      if (canal != "TOTAL") ver_canal(canal)
    })
    output$participacion <- plotly::renderPlotly({
      campos <- c("Contactos", "Clientes", "Sacos", "Margen")
      m <- vapply(sin_total()[campos], function(x) if (sum(x) > 0) x / sum(x) else NA * x,
                  numeric(nrow(sin_total())))
      m <- matrix(m, nrow(sin_total()), dimnames = list(sin_total()$Grupo, unname(.cnl_etiquetas[campos])))
      .ana_mapa(m, c(x = "Medida", y = "Canal"), "percent", "Parte del total:", 320)
    })
    # Embudo y tiempos ----
    output$embudo <- plotly::renderPlotly({
      grupos <- c(sin_total()$Grupo, "TOTAL")
      conteo <- t(vapply(grupos, function(canal) {
        x <- if (canal == "TOTAL") d() else d()[d()$origen == canal, , drop = FALSE]
        c(.conversion_alcance(x), sum(!is.na(x$Compra1)), sum(!is.na(x$Descarte)))
      }, numeric(6)))
      colnames(conteo) <- c("Contacto", "Prospecto", "Lead", "Primer pedido", "Primera compra", "Descarte")
      parte <- conteo / conteo[, 1L]
      textos <- matrix(paste0(conteo, " (", vapply(parte, .ana_texto, character(1), "percent"), ")"), nrow(conteo))
      .ana_mapa(parte, c(x = "Etapa", y = "Canal"), "percent", "Contactos:", 320, textos = textos)
    })
    output$tiempos <- plotly::renderPlotly({
      x <- d()
      dias <- as.numeric(x[[req(input$hito)]] - x$ingreso_registro)
      validate(need(any(!is.na(dias)), "Ningún contacto ha llegado a ese paso."))
      p <- plotly::plot_ly(height = 360)
      for (canal in rev(sin_total()$Grupo)) {
        v <- dias[x$origen == canal & !is.na(dias)]
        if (length(v)) {
          p <- plotly::add_trace(p, x = as.list(v), name = paste0(canal, " (", length(v), ")"), type = "box",
            orientation = "h", boxpoints = "outliers", line = list(color = .ana_colores[["grafito"]], width = 1.5),
            fillcolor = plotly::toRGB(.ana_colores[["dorado"]], 0.5), marker = list(color = .ana_colores[["rojo"]]))
        }
      }
      .presupuesto_plot(p, list(hovermode = "closest", showlegend = FALSE, margin = list(l = 130, b = 50),
        xaxis = list(title = list(text = "Días desde el registro", standoff = 12), rangemode = "tozero"),
        yaxis = list(title = "", automargin = TRUE)))
    })
    output$incidencia <- plotly::renderPlotly({
      # Con un horizonte elegido los días de exposición ya están limitados en los hitos.
      x <- adquiridas()
      principales <- utils::head(names(sort(table(x$origen), decreasing = TRUE)), 3L)
      p <- plotly::plot_ly(height = 360)
      trazar <- function(p, x, nombre, color, ancho = 2) {
        curva <- .cnl_incidencia(x, req(input$salida))
        plotly::add_trace(p, x = curva$dias, y = curva$parte, name = nombre, type = "scatter", mode = "lines",
          line = list(shape = "hv", color = color, width = ancho),
          hovertemplate = paste0("<b>", htmltools::htmlEscape(nombre), "</b><br>Día %{x}: %{y:.0%}<extra></extra>"))
      }
      tonos <- unname(.ana_colores[c("grafito", "dorado", "bronce")])
      for (i in seq_along(principales)) {
        p <- trazar(p, x[x$origen == principales[i], , drop = FALSE], principales[i], tonos[i])
      }
      p <- trazar(p, x, "Total", .ana_colores[["rojo"]], 3)
      eje <- list(title = list(text = "Días desde el registro", standoff = 12), rangemode = "tozero")
      if (horizonte() > 0) eje$range <- c(0, horizonte())
      .presupuesto_plot(p, list(hovermode = "closest", showlegend = TRUE, margin = list(l = 60, b = 90), xaxis = eje,
        legend = list(orientation = "h", y = -0.25), yaxis = list(title = "", range = c(0, 1.02), tickformat = ".0%")))
    })
    # Valor ----
    output$valor <- plotly::renderPlotly({
      validate(need(any(sin_total()$Clientes > 0L), "Sin clientes adquiridos."))
      .ana_clicable(burbujas("SacosCliente", "MargenCliente", c("Sacos por cliente", "Margen por cliente (COP)"),
                             c("SacosCliente", "MargenCliente", "MargenSaco"), 380), ns("valor"))
    })
    .ana_clic(session, "valor", function(punto) ver_canal(unlist(punto$customdata)[1L]))
    output$rfmv <- plotly::renderPlotly({
      x <- d()[d()$Segmento != .rfmv_sin_compras, , drop = FALSE]
      validate(need(nrow(x) > 0L, "Sin clientes con compras."))
      segmentos <- intersect(.rfmv_segmentos$Segmento, x$Segmento)
      conteo <- unclass(table(factor(x$Segmento, segmentos), x$origen))
      parte <- sweep(conteo, 2L, colSums(conteo), "/")
      textos <- matrix(ifelse(conteo == 0, "", paste0(conteo, " (", vapply(parte, .ana_texto, character(1), "percent"),
                                                      ")")), nrow(conteo))
      parte <- matrix(parte, nrow(conteo), dimnames = unname(dimnames(conteo)))
      colnames(parte) <- vapply(strwrap(colnames(parte), 11L, simplify = FALSE), paste, character(1), collapse = "<br>")
      .ana_mapa(parte, c(x = "Canal", y = "Segmento"), "percent", "Clientes:", 380, textos = textos)
    })
    .ana_tabla("concentracion", reactive(.prosp_agrupar(d(), d()$origen, .cnl_concentracion)),
      c(Grupo = "Canal", Compradores = "Clientes con compras", Principales = "Sacos de los 5 principales",
        HHI = "Índice de concentración", Mediana = "Margen mediano por cliente",
        Antiguedad = "Días desde el registro, mediana"),
      c(Compradores = "entero", Principales = "percent", HHI = "unit", Mediana = "moneda_entera",
        Antiguedad = "entero"), searchable = FALSE, nombre_archivo = "canales_concentracion")
    # Cohortes ----
    observe({
      req(.visible_crm("kpis"))
      opciones <- sort(unique(adquiridas()$origen))
      racafeForms::racafeUpdateSelect(session, "canal", choices = opciones,
                                      selected = intersect(isolate(input$canal), opciones))
    })
    cohorte <- reactive({
      x <- adquiridas()
      if (isTRUE(nzchar(input$canal))) x <- x[x$origen == input$canal, , drop = FALSE]
      validate(need(nrow(x) > 0L, "Sin contactos de ese canal."))
      x
    })
    output$cohortes <- plotly::renderPlotly({
      medida <- req(input$medida_cohorte)
      m <- .cnl_cohortes(cohorte(), ventas(), corte(), medida)
      if (medida == "MargenContacto") m <- m / 1e6
      m <- m[seq_len(min(18L, nrow(m))), , drop = FALSE]
      .ana_mapa(m, c(x = "Desde el registro", y = "Mes"), if (medida == "Conversion") "percent" else "unit",
                paste0(names(.cnl_medidas_cohorte)[.cnl_medidas_cohorte == medida], ":"), 420, ceros = TRUE)
    })
    por_mes <- function(fechas, pesos = rep(1, length(fechas)), meses) {
      as.vector(tapply(pesos, factor(format(fechas, "%Y-%m"), meses), sum, default = 0))
    }
    meses <- reactive({
      final <- as.Date(format(corte(), "%Y-%m-01"))
      format(rev(seq(final, by = "-1 month", length.out = 12L)), "%Y-%m")
    })
    output$registro <- plotly::renderPlotly({
      x <- cohorte()
      m <- cbind(Contactos = por_mes(x$ingreso_registro, meses = meses()),
                 `Ya son clientes` = por_mes(x$ingreso_registro, !is.na(x$CLIENTE), meses()))
      rownames(m) <- .etiquetas_mes_crm(meses())
      .ana_lineas(m, c(Contactos = .ana_colores[["grafito"]], `Ya son clientes` = .ana_colores[["rojo"]]), "entero")
    })
    output$compra <- plotly::renderPlotly({
      i <- match(ventas()$PerCod, cohorte()$PerCod)
      v <- ventas()[which(ventas()$fecha >= cohorte()$ingreso_registro[i]), , drop = FALSE]
      m <- matrix(por_mes(v$fecha, v$sacos, meses()), dimnames = list(.etiquetas_mes_crm(meses()), "Sacos"))
      .ana_apiladas(m, c(Sacos = .ana_colores[["rojo"]]))
    })
    # Detalle ----
    detalle <- reactive({
      x <- elegido$aplicar(d())
      x$Actual <- unname(.etapas_crm[x$etapa])
      x$DiasCliente <- as.numeric(x$CLIENTE - x$ingreso_registro)
      x[order(-x$MargenPyG, x$ingreso_registro), , drop = FALSE]
    })
    empresa <- .ana_tabla("detalle", detalle, c(empresa = "Empresa", PerCod = "Código", origen = "Canal",
      Responsable = "Responsable", pais = "País", Actual = "Etapa", ingreso_registro = "Contacto",
      PROSPECTO = "Prospecto", LEAD = "Lead", CLIENTE = "Primer pedido", Compra1 = "Primera compra",
      Compra2 = "Segunda compra", Descarte = "Descarte", DiasCliente = "Días al primer pedido",
      exposicion = "Días observados", SacosPyG = "Sacos", MargenPyG = "Margen", Segmento = "Segmento RFMV"),
      c(ingreso_registro = "fecha", PROSPECTO = "fecha", LEAD = "fecha", CLIENTE = "fecha", Compra1 = "fecha",
        Compra2 = "fecha", Descarte = "fecha", DiasCliente = "entero", exposicion = "entero", SacosPyG = "entero",
        MargenPyG = "moneda_entera"), id_col = "empresa_id", modo_seleccion = "fila",
      nombre_archivo = "canales_empresas")
    observeEvent(empresa$seleccion(), {
      codigo <- empresa$seleccion()$fila$empresa_id
      empresa$limpiar()
      acciones$abrir("ver", codigo)
    })
    .ana_tabla("tabla_calidad", reactive({
      b <- prosp$base()
      registradas <- b[b$registrada, , drop = FALSE]
      x <- empresas()
      n <- function(v) .presupuesto_formato(v, "entero")
      data.frame(
        Dato = c("Primer contacto registrado", "Contactos con canal", "Clientes de carga inicial",
                 "Registrados después de comprar", "Clientes con compra, sin pasar por Lead",
                 "Contactos con 365 días o más", "Costos por canal"),
        Valor = c(.ana_texto(suppressWarnings(min(registradas$ingreso_registro)), "fecha"),
                  .presupuesto_formato(mean(x$origen != "Sin registrar"), "percent"),
                  n(sum(b$origen %in% .prosp_carga$origen)), n(sum(b$registrada) - nrow(recorrido())),
                  n(sum(!is.na(x$Compra1) & is.na(x$LEAD))), n(sum(x$exposicion >= 365)), "N/D"),
        Nota = c("Antes de esta fecha no hay historia.", "Los demás salen como «Sin registrar».",
                 "Ya compraban; no cuentan en la conversión.", "Tampoco cuentan en la conversión.",
                 "Su historial está incompleto; en el embudo cuentan en todas las etapas anteriores.",
                 "Los que permiten medir el horizonte más largo.", "Sin ellos no hay CAC, ROI ni recuperación."))
    }), c(Dato = "Dato", Valor = "Valor", Nota = "Qué significa"), id_col = "Dato", searchable = FALSE,
      nombre_archivo = "canales_calidad")
  })
}
