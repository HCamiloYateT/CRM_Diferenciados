# Oportunidades: meta, medición contra pedidos y seguimiento ----

.oportunidad_elementos <- c("Nombre comercial" = "nombre", "Marca" = "marca")
.oportunidad_unidades <- c(SACO_70 = 70, SACO_35 = 35, KILO = 1)
.oportunidad_unidad_opciones <- c("Sacos de 70 kg" = "SACO_70", "Sacos de 35 kg" = "SACO_35", "Kilos" = "KILO")
# Meses sin pedidos desde los que un cliente se considera por recuperar.
.oportunidad_meses_activo <- 12L
.oportunidad_colores <- c(Abierta = "#48515A", `En curso` = "#D9A441", Cumplida = "#146C2E",
                          `No cumplida` = "#DA291C", Descartada = "#ADB5BD")
.oportunidad_dimensiones <- c("Estado", "Tipo", "Cliente", "Marca o nombre comercial" = "Elemento", "Responsable")
.oportunidad_cajas <- c(Activas = "bullseye", Cumplidas = "handshake", `No cumplidas` = "calendar-xmark",
                        `Sacos esperados` = "boxes-stacked", `MNFCC esperado (US$)` = "coins")
.oportunidad_metodologia <- c(
  paste("Medición: suma los pedidos vigentes del cliente para esa marca o nombre comercial, creados entre el registro",
        "de la oportunidad y su fecha límite."),
  "Estado: abierta sin pedidos, en curso con pedidos por debajo de la meta y cumplida al alcanzarla.",
  "No cumplida: pasó la fecha límite y los pedidos no alcanzaron la meta. Descartada: se cerró a mano, con una razón.",
  paste("Tipo, según los pedidos anteriores al registro: adquisición (ninguno), recuperación (el último hace más de",
        .oportunidad_meses_activo, "meses), venta superior (ya compraba ese café) o venta cruzada (compraba otros)."),
  "Margen logrado (US¢/lb): el de los pedidos medidos que ya tienen cierre en el PyG, con la fórmula de Presupuesto.",
  "MNFCC esperado (US$): sacos de 70 kg × 1,54322 × margen esperado.",
  "Dos oportunidades del mismo cliente y café con fechas cruzadas cuentan los mismos pedidos.")

# Nombre de la marca o nombre comercial; las ventas cruzadas aceptadas solo guardan el código.
.oportunidad_elemento <- function(d, tablas) {
  salida <- d$producto
  for (dimension in .oportunidad_elementos) {
    lineas <- tablas$lineas_pedido
    if (is.null(lineas)) break
    campos <- if (dimension == "marca") c("MrcCod", "MrcNom") else c("MCCod", "MCNom")
    compania <- tablas$pedidos$CiaCod[match(lineas$pedido_id, tablas$pedidos$pedido_id)]
    nombres <- .prod_texto(lineas, campos[2L])[match(d$item, .prod_id(compania, .prod_texto(lineas, campos[1L])))]
    faltan <- which(is.na(salida) & d$dimension == dimension)
    salida[faltan] <- nombres[faltan]
  }
  salida
}

# Pedidos y cierres completos de los clientes: los filtros de fecha no deben borrar un resultado ya logrado.
.oportunidades_base <- function(pub, clientes) {
  corte <- .dp_fecha(as.character(pub$operacional$manifiesto$procedencia$corte))
  corte <- if (length(corte) == 1L && !is.na(corte)) min(corte, .HoyProductos()) else .HoyProductos()
  if (!length(clientes)) return(list(corte = corte))
  operativo <- .filtrar_operacional(pub, list(cliente = unique(clientes), percod = ""))
  contratos <- .presupuesto_contratos(operativo, corte, pub$operacional$tablas)
  financiero <- .presupuesto_pyg(.margenes_filtrados(pub, operativo$pedidos), contratos,
                                 .tabla_fuente(pub, "lineas_pedido"), .tabla_fuente(pub, "facturas_exterior_lotes"),
                                 .tabla_fuente(pub, "lotes"), corte)
  list(contratos = contratos, financiero = financiero, corte = corte)
}

# Mide una oportunidad: pedidos en orden de creación con su acumulado, tipo y margen logrado.
.oportunidad_medir <- function(o, base) {
  vacia <- list(tipo = NA_character_, sacos = NA_real_, margen = NA_real_, pedidos = NULL)
  medible <- !is.na(o$creada) && !is.na(o$producto) && o$dimension %in% .oportunidad_elementos
  if (is.null(base$contratos) || !medible) return(vacia)
  clave <- function(x) toupper(trimws(x))
  c <- base$contratos[which(base$contratos$PerCod == o$PerCod), , drop = FALSE]
  coincide <- clave(c[[if (o$dimension == "marca") "Marca" else "Nombre comercial"]]) %in% clave(o$producto)
  previos <- c$creacion < o$creada
  limite_activo <- seq(o$creada, by = paste0("-", .oportunidad_meses_activo, " months"), length.out = 2L)[2L]
  tipo <- if (!any(previos)) "Adquisición" else if (max(c$creacion[previos]) < limite_activo) "Recuperación" else
    if (any(previos & coincide)) "Venta superior" else "Venta cruzada"
  c <- c[which(coincide & !previos & (is.na(o$embarque_estimado) | c$creacion <= o$embarque_estimado)), , drop = FALSE]
  margen <- function(llaves) {
    unname(.presupuesto_finanzas(base$financiero[which(base$financiero$llave %in% llaves), , drop = FALSE])["unitario"])
  }
  grupos <- split(c, factor(c$pedido_id, unique(c$pedido_id[order(c$creacion, c$pedido_id)])))
  sacos <- vapply(grupos, function(x) .presupuesto_suma(x$sacos), numeric(1), USE.NAMES = FALSE)
  pedidos <- data.frame(Fecha = c$creacion[match(names(grupos), c$pedido_id)],
                        Pedido = c$pedido[match(names(grupos), c$pedido_id)], Sacos = sacos,
                        Acumulado = .presupuesto_acumulado(sacos),
                        Margen = vapply(grupos, function(x) margen(x$llave), numeric(1), USE.NAMES = FALSE))
  list(tipo = tipo, sacos = if (nrow(c)) .presupuesto_suma(sacos) else 0, margen = margen(c$llave), pedidos = pedidos)
}

# Reúne cada oportunidad con su meta, lo medido en los pedidos y la próxima acción.
.oportunidades_datos <- function(tablas, operacional, base, hoy = .HoyProductos()) {
  d <- .gestion_oportunidades(tablas)
  sin_asunto <- is.na(d$asunto) | d$asunto %in% d$item
  d$producto <- .oportunidad_elemento(d, operacional)
  d$asunto[sin_asunto] <- .prod_coalesce(d$producto, d$asunto)[sin_asunto]
  medidas <- lapply(seq_len(nrow(d)), function(i) .oportunidad_medir(d[i, , drop = FALSE], base))
  medida <- function(campo, tipo) vapply(medidas, function(x) x[[campo]], tipo)
  pedidos <- medida("sacos", numeric(1))
  estado <- rep("Abierta", nrow(d))
  estado[vapply(medidas, function(x) NROW(x$pedidos) > 0L, logical(1))] <- "En curso"
  # Se compara con el corte: un pedido creado después todavía no está en la base.
  estado[which(d$embarque_estimado < base$corte)] <- "No cumplida"
  estado[which(pedidos >= d$sacos)] <- "Cumplida"
  estado[d$estado %in% "NO_PROSPERO"] <- "Descartada"
  agenda <- .gestion_agenda(.gestion_filas(tablas, "tareas"), hoy)
  agenda <- agenda[which(agenda$estado == "PENDIENTE" & !is.na(agenda$oportunidad_id)), , drop = FALSE]
  accion <- match(d$oportunidad_id, agenda$oportunidad_id)
  clientes <- operacional$clientes
  salida <- data.frame(oportunidad_id = d$oportunidad_id, PerCod = d$PerCod,
    activa = estado %in% c("Abierta", "En curso"), Oportunidad = d$asunto,
    Cliente = .cliente_etiqueta(d$PerCod, clientes$PerRazSoc[match(d$PerCod, clientes$PerCod)] %||% NA),
    Dimension = names(.oportunidad_elementos)[match(d$dimension, .oportunidad_elementos)], Elemento = d$producto,
    Tipo = medida("tipo", character(1)), Estado = estado, Registro = d$creada, Limite = d$embarque_estimado,
    Cantidad = d$cantidad, Unidad = names(.oportunidad_unidad_opciones)[match(d$unidad, .oportunidad_unidad_opciones)],
    Sacos = d$sacos, SacosPedidos = pedidos, CumplSacos = .presupuesto_razon(pedidos, d$sacos),
    SacosMes = d$sacos * 30 / d$frecuencia_dias, Margen = d$margen_usc_lb, MargenLogrado = medida("margen", numeric(1)),
    MNFCC = d$sacos * .presupuesto_factor * d$margen_usc_lb,
    Accion = agenda$asunto[accion], FechaAccion = agenda$seguimiento[accion],
    Responsable = .asesor_nombre(d$responsable, .asesores_catalogo(tablas)),
    Razon = ifelse(estado == "Descartada", d$motivo, NA_character_))
  salida$Pedidos <- lapply(medidas, function(x) x$pedidos)
  salida
}

# Oportunidades medidas con las publicaciones vigentes.
.oportunidades_publicadas <- function(pub) {
  base <- .oportunidades_base(pub, .gestion_filas(pub$crm$tablas, "oportunidades")$PerCod)
  list(datos = .oportunidades_datos(pub$crm$tablas, pub$operacional$tablas, base), corte = base$corte)
}

# Potencial de las oportunidades activas por cada valor de una dimensión.
.oportunidades_resumen <- function(d, dimension) {
  d <- d[d$activa, , drop = FALSE]
  valor <- d[[dimension]]
  valor[is.na(valor)] <- "Sin registrar"
  grupos <- split(d, valor)
  # Un grupo sin ningún dato queda vacío: mostrar cero haría creer que se registró ese valor.
  sumar <- function(campo) vapply(grupos, function(x) {
    if (all(is.na(x[[campo]]))) NA_real_ else sum(x[[campo]], na.rm = TRUE)
  }, numeric(1), USE.NAMES = FALSE)
  salida <- data.frame(Dimensión = as.character(names(grupos)),
                       Oportunidades = vapply(grupos, nrow, integer(1), USE.NAMES = FALSE),
                       Sacos = sumar("Sacos"), MNFCC = sumar("MNFCC"))
  salida$Participación <- .presupuesto_razon(salida$Sacos, sum(salida$Sacos, na.rm = TRUE))
  salida[order(-salida$Sacos, -salida$Oportunidades), c(1:3, 5, 4), drop = FALSE]
}

# Interfaz de la vista: indicadores, potencial, evolución y detalle.
OportunidadesUI <- function(id) {
  ns <- NS(id)
  grafica <- function(salida) {
    div(class = "crm-plot-frame-compact", plotly::plotlyOutput(ns(salida), width = "100%", height = "320px"))
  }
  selector <- function(...) racafeForms::racafeInputSelect(..., uppercase = FALSE, empty = FALSE)
  div(class = "crm-vista",
      div(class = "d-flex flex-wrap align-items-center justify-content-between",
          h1(class = "mb-0", "Oportunidades"), .boton(ns("nuevo"), "Nueva oportunidad", "plus")),
      uiOutput(ns("estado")),
      .titulo_seccion("Indicadores", metodologia = .oportunidad_metodologia),
      uiOutput(ns("kpis")),
      # Sin oportunidades no hay nada que analizar: solo quedan el aviso y los indicadores.
      conditionalPanel("output.hay_datos", ns = ns,
        .titulo_seccion("Volumen esperado", descripcion = "Solo oportunidades activas, en sacos de 70 kg."),
        fluidRow(column(3, selector(ns("dimension"), "Analizar por", .oportunidad_dimensiones, selected = "Cliente"))),
        fluidRow(column(6, grafica("distribucion")),
                 column(6, racafeModulos::TablaVancouverUI(ns("resumen"), descargable = FALSE, searchable = FALSE))),
        .titulo_seccion("Evolución", descripcion = "Oportunidades registradas cada mes, según su estado actual."),
        grafica("evolucion"),
        .titulo_seccion("Detalle", descripcion = "Haga clic en una oportunidad para verla, editarla o descartarla."),
        div(class = "row align-items-end", column(3, .selector_clientes(ns("cliente"), "Cliente")),
            column(3, selector(ns("mostrar"), "Mostrar", c("Todas", "Activas", names(.oportunidad_colores))))),
        racafeModulos::TablaVancouverUI(ns("detalle"), descargable = requireNamespace("writexl", quietly = TRUE))))
}

# Servidor de la vista: indicadores, potencial, evolución, detalle y acciones de cada oportunidad.
OportunidadesServer <- function(id, publicaciones, operativo, abrir) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    elegida <- reactiveVal(NULL)
    # Datos ----
    datos <- reactive({
      pub <- publicaciones()
      d <- .oportunidades_publicadas(pub)$datos
      clientes <- operativo()$clientes
      if (!is.null(clientes)) d <- d[d$PerCod %in% clientes$PerCod, , drop = FALSE]
      d
    })
    observeEvent(operativo()$clientes, {
      .actualizar_selector_clientes(session, "cliente", operativo()$clientes, input$cliente)
    }, ignoreNULL = FALSE)
    output$hay_datos <- reactive(nrow(datos()) > 0)
    outputOptions(output, "hay_datos", suspendWhenHidden = FALSE)
    output$estado <- renderUI({
      if (inherits(publicaciones()$crm, "error")) return(.nota("No se pudo leer la gestión comercial.", "error"))
      if (!nrow(datos())) {
        .nota(paste("Todavía no hay oportunidades para los filtros activos. Regístrelas con «Nueva oportunidad»",
                    "o acepte una sugerencia de venta cruzada en Productos."), "empty")
      }
    })
    # Indicadores ----
    indicadores <- reactive({
      d <- datos()
      activas <- d[d$activa, , drop = FALSE]
      hoy <- .HoyProductos()
      cerradas <- sum(!d$activa)
      cuantas <- function(estado) sum(d$Estado == estado)
      sin_dato <- function(campo) paste(sum(is.na(activas[[campo]])), "sin dato")
      proximas <- sum(activas$Limite >= hoy & activas$Limite <= hoy + 30, na.rm = TRUE)
      esperados <- sum(activas$Sacos, na.rm = TRUE)
      pedidos <- sum(activas$SacosPedidos, na.rm = TRUE)
      conteos <- c(nrow(activas), cuantas("Cumplida"), cuantas("No cumplida"), esperados)
      list(valores = c(vapply(conteos, .presupuesto_formato, character(1), "entero"),
                       .presupuesto_formato(sum(activas$MNFCC, na.rm = TRUE), "moneda_entera")),
           detalles = c(paste("Por vencer en 30 días:", proximas),
                        paste(.presupuesto_formato(.presupuesto_razon(cuantas("Cumplida"), cerradas), "percent"),
                              "de", cerradas, "cerradas"),
                        paste("Descartadas:", cuantas("Descartada")),
                        paste0("Pedidos: ", .presupuesto_formato(pedidos, "entero"), " (",
                               .presupuesto_formato(.presupuesto_razon(pedidos, esperados), "percent"), ")"),
                        sin_dato("MNFCC")))
    })
    output$kpis <- renderUI({
      d <- indicadores()
      div(class = "crm-pedido-kpis mb-2", lapply(seq_along(.oportunidad_cajas), function(i) {
        .traza_caja(paste0("caja_", i), ns, names(.oportunidad_cajas)[i], .oportunidad_cajas[[i]], d$valores[i],
                    d$detalles[i])
      }))
    })
    for (i in seq_along(.oportunidad_cajas)) local({
      fila <- i
      racafeModulos::cajaValor_server(paste0("caja_", fila), reactive(indicadores()$valores[fila]),
                                      formato = NULL, formatear = function(valor) tags$span(valor))
    })
    # Potencial y evolución ----
    formato <- function(tipo) list(cell = function(valor) .presupuesto_formato(valor, tipo))
    resumen <- reactive({
      req(input$dimension %in% .oportunidad_dimensiones)
      .oportunidades_resumen(datos(), input$dimension)
    })
    racafeModulos::TablaVancouverServer("resumen", resumen, searchable = FALSE, descargable = FALSE, page_size = 10,
      col_labels = c(Sacos = "Sacos esperados", MNFCC = "MNFCC (US$)"),
      col_specs = list(Oportunidades = formato("entero"), Sacos = formato("entero"),
                       Participación = formato("percent"), MNFCC = formato("moneda_entera")))
    output$distribucion <- plotly::renderPlotly({
      d <- resumen()
      d <- utils::head(d[!is.na(d$Sacos), , drop = FALSE], 10L)
      validate(need(nrow(d) > 0, "Sin sacos esperados para graficar."))
      texto <- vapply(seq_len(nrow(d)), function(i) {
        campos <- c(Sacos = .presupuesto_formato(d$Sacos[i], "entero"),
                    `MNFCC esperado (US$)` = .presupuesto_formato(d$MNFCC[i], "moneda_entera"),
                    Oportunidades = d$Oportunidades[i])
        paste0("<b>", htmltools::htmlEscape(d$Dimensión[i]), "</b><br>", .presupuesto_hover(campos))
      }, character(1))
      p <- plotly::plot_ly(x = d$Sacos, y = d$Dimensión, type = "bar", orientation = "h", height = 320,
                           marker = list(color = "#DA291C"), hovertext = texto, textposition = "none",
                           hovertemplate = "%{hovertext}<extra></extra>")
      .presupuesto_plot(p, list(hovermode = "closest",
                                xaxis = c(list(title = "Sacos esperados"), .presupuesto_marcas_eje(d$Sacos)),
        yaxis = list(title = "", automargin = TRUE, categoryorder = "array", categoryarray = rev(d$Dimensión),
                     tickmode = "array", tickvals = d$Dimensión, ticktext = strtrim(d$Dimensión, 28L))))
    })
    output$evolucion <- plotly::renderPlotly({
      d <- datos()
      d <- d[!is.na(d$Registro), , drop = FALSE]
      validate(need(nrow(d) > 0, "Sin oportunidades con fecha de registro."))
      inicio <- as.Date(format(d$Registro, "%Y-%m-01"))
      meses <- format(seq(min(inicio), max(inicio), by = "month"), "%Y-%m")
      conteo <- table(factor(format(inicio, "%Y-%m"), meses), factor(d$Estado, names(.oportunidad_colores)))
      p <- plotly::plot_ly(height = 320)
      for (estado in colnames(conteo)[colSums(conteo) > 0]) {
        p <- plotly::add_bars(p, x = I(.etiquetas_mes_crm(meses)), y = as.integer(conteo[, estado]), name = estado,
          marker = list(color = .oportunidad_colores[[estado]], line = list(color = "#FFFFFF", width = 2)),
          hovertemplate = .plotly_hover_crm("%{x}", estado, "%{y}"))
      }
      eje <- list(title = "Oportunidades", rangemode = "tozero", tickformat = "d")
      if (max(rowSums(conteo)) <= 5) eje$dtick <- 1
      .presupuesto_plot(p, list(barmode = "stack", hovermode = "closest", showlegend = TRUE, yaxis = eje, bargap = 0.4,
        margin = list(b = 70), legend = list(orientation = "h", y = -0.2, traceorder = "normal"),
        xaxis = list(title = "", categoryorder = "array", categoryarray = .etiquetas_mes_crm(meses))))
    })
    # Detalle ----
    visibles <- reactive({
      d <- datos()
      d$Pedidos <- NULL
      if (nzchar(input$cliente %||% "")) d <- d[d$PerCod == input$cliente, , drop = FALSE]
      mostrar <- input$mostrar %||% "Todas"
      if (mostrar == "Activas") d <- d[d$activa, , drop = FALSE]
      if (mostrar %in% names(.oportunidad_colores)) d <- d[d$Estado == mostrar, , drop = FALSE]
      d[order(!d$activa, d$Limite), , drop = FALSE]
    })
    fecha <- list(cell = function(valor) if (is.na(valor)) "—" else .formato_fecha_crm(valor))
    cumplimiento <- c(formato("percent"), list(style = function(valor) {
      if (is.finite(valor)) list(color = .presupuesto_color_cumplimiento(valor), fontWeight = "bold")
    }))
    tabla <- racafeModulos::TablaVancouverServer("detalle", visibles, id_col = "oportunidad_id",
      modo_seleccion = "fila", descargable = requireNamespace("writexl", quietly = TRUE),
      nombre_archivo = "oportunidades",
      columnas = c("Oportunidad", "Cliente", "Elemento", "Estado", "Limite", "Sacos", "SacosPedidos", "CumplSacos",
                   "Margen", "MargenLogrado", "FechaAccion"),
      col_labels = c(Elemento = "Marca o nombre", Limite = "Fecha límite", Sacos = "Sacos meta",
                     SacosPedidos = "Sacos pedidos", CumplSacos = "Cumplimiento", Margen = "Margen meta",
                     MargenLogrado = "Margen logrado", FechaAccion = "Próxima acción"),
      col_specs = list(Limite = fecha, FechaAccion = fecha, Sacos = formato("entero"),
                       SacosPedidos = formato("entero"), CumplSacos = cumplimiento, Margen = formato("unit"),
                       MargenLogrado = formato("unit"),
                       Estado = list(style = function(valor) {
                         if (valor == "No cumplida") list(color = .presupuesto_semaforo[["bajo"]], fontWeight = "bold")
                       })))
    observeEvent(tabla$seleccion(), {
      id <- tabla$seleccion()$fila$oportunidad_id
      tabla$limpiar()
      d <- datos()
      fila <- as.list(d[which(d$oportunidad_id == id), , drop = FALSE])
      req(length(fila$PerCod) == 1L)
      elegida(id)
      valor <- function(campo, tipo) .presupuesto_formato(fila[[campo]], tipo)
      dia <- function(campo) .formato_fecha_crm(fila[[campo]])
      ficha <- c(Cliente = fila$Cliente, `Se mide por` = fila$Dimension, `Marca o nombre comercial` = fila$Elemento,
                 Tipo = fila$Tipo, Estado = fila$Estado, `Fecha de registro` = dia("Registro"),
                 `Fecha límite` = dia("Limite"),
                 `Volumen esperado` = if (!is.na(fila$Unidad)) paste(valor("Cantidad", "entero"), tolower(fila$Unidad)),
                 `Sacos de 70 kg esperados` = valor("Sacos", "entero"), `Sacos al mes` = valor("SacosMes", "entero"),
                 `Sacos pedidos` = valor("SacosPedidos", "entero"), Cumplimiento = valor("CumplSacos", "percent"),
                 `Margen esperado (US¢/lb)` = valor("Margen", "unit"),
                 `Margen logrado (US¢/lb)` = valor("MargenLogrado", "unit"),
                 `Próxima acción` = fila$Accion, `Fecha de la próxima acción` = dia("FechaAccion"),
                 Responsable = fila$Responsable, if (fila$Estado == "Descartada") c(`Razón del descarte` = fila$Razon))
      pedidos <- fila$Pedidos[[1L]]
      if (!is.null(pedidos)) {
        pedidos <- data.frame(Fecha = .formato_fecha_crm(pedidos$Fecha), Pedido = pedidos$Pedido,
                              Sacos = vapply(pedidos$Sacos, .presupuesto_formato, character(1), "entero"),
                              Acumulado = vapply(pedidos$Acumulado, .presupuesto_formato, character(1), "entero"),
                              `Margen (US¢/lb)` = vapply(pedidos$Margen, .presupuesto_formato, character(1), "unit"),
                              check.names = FALSE)
      }
      accion <- function(id, etiqueta, icono) {
        racafeForms::racafeButton(ns(id), etiqueta, icon = icono, variant = "secondary")
      }
      showModal(racafeForms::racafeModalDetail(title = fila$Oportunidad, size = "subventana2",
        easy_close = TRUE, .traza_vancouver_completa(data.frame(Campo = names(ficha), Valor = unname(ficha))),
        .subtitulo("Pedidos que cuentan para la meta"),
        if (is.null(pedidos)) .nota("Falta información para medirla. Edítela y complete los datos.", "muted") else
          if (nrow(pedidos)) .traza_vancouver_completa(pedidos) else .nota("Todavía no hay pedidos.", "muted"),
        footer = racafeForms::racafeModalFooter(
          accion("editar", if (fila$Estado == "Descartada") "Reabrir" else "Editar", "pen"),
          accion("proxima", "Próxima acción", "calendar-check"),
          if (fila$activa) accion("descartar", "Descartar", "ban"), modalButton("Cerrar"))))
    })
    # Acciones ----
    observeEvent(input$nuevo, abrir("oportunidad", cliente = input$cliente))
    observeEvent(input$editar, abrir("oportunidad", origen = elegida()))
    observeEvent(input$descartar, abrir("oportunidad", origen = elegida(), vista = "descarte"))
    observeEvent(input$proxima, {
      d <- datos()
      abrir("tarea", cliente = d$PerCod[d$oportunidad_id == elegida()], vinculos = list(oportunidad_id = elegida()))
    })
  })
}
