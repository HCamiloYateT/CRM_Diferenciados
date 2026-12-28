# Oportunidades: potencial, cumplimiento y seguimiento ----

.oportunidad_etiquetas <- c(ABIERTA = "Abierta", VENCIDA = "Vencida", APLAZADA = "Aplazada",
                            CONCRETADA = "Concretada", NO_PROSPERO = "No prosperó",
                            ADQUISICION = "Adquisición", CROSS_SELLING = "Venta cruzada", UP_SELLING = "Venta superior")
.oportunidad_colores <- c(Abierta = "#48515A", Vencida = "#DA291C", Aplazada = "#D9A441",
                          Concretada = "#146C2E", `No prosperó` = "#ADB5BD")
.oportunidad_dimensiones <- c("Estado", "Tipo", "Cliente", "Producto", "Responsable")
.oportunidad_cajas <- c(Activas = "bullseye", Vencidas = "calendar-xmark", Concretadas = "handshake",
                        `Sacos potenciales` = "boxes-stacked", `MNFCC potencial` = "coins")
.oportunidad_metodologia <- c(
  "Activas: oportunidades abiertas, vencidas o aplazadas. Las concretadas y las que no prosperaron ya cerraron.",
  "Vencida: sigue abierta y su embarque estimado ya pasó.",
  "MNFCC potencial: sacos × 70 kg × margen esperado por kilo. Es una expectativa, no una venta asegurada.",
  "Cumplimiento: sacos y MNFCC cerrado del pedido vinculado ÷ lo esperado en la oportunidad.",
  "Potencial por dimensión: la gráfica muestra los diez valores con más sacos y la tabla, todos.",
  "Un dato sin registrar queda en «—» y no suma en los totales.")

# Reúne cada oportunidad con su potencial, el resultado del pedido vinculado y la próxima acción.
.oportunidades_datos <- function(tablas, operacional, hoy = .HoyProductos()) {
  d <- .gestion_oportunidades(tablas)
  del_pedido <- function(tabla, campo) {
    if (is.null(tabla)) return(rep(NA_real_, nrow(d)))
    as.numeric(.dp_agregar(tabla$pedido_id, tabla[[campo]], d$pedido_id))
  }
  agenda <- .gestion_agenda(.gestion_filas(tablas, "tareas"), hoy)
  agenda <- agenda[which(agenda$estado == "PENDIENTE" & !is.na(agenda$oportunidad_id)), , drop = FALSE]
  accion <- match(d$oportunidad_id, agenda$oportunidad_id)
  d$activa <- d$estado %in% c("ABIERTA", "APLAZADA")
  d$estado[which(d$estado == "ABIERTA" & d$embarque_estimado < hoy)] <- "VENCIDA"
  clientes <- operacional$clientes
  catalogo <- .asesores_catalogo(tablas)
  data.frame(oportunidad_id = d$oportunidad_id, PerCod = d$PerCod, activa = d$activa, Oportunidad = d$asunto,
             Cliente = .cliente_etiqueta(d$PerCod, clientes$PerRazSoc[match(d$PerCod, clientes$PerCod)] %||% NA),
             Producto = d$producto, Tipo = unname(.oportunidad_etiquetas[d$tipo]),
             Estado = unname(.oportunidad_etiquetas[d$estado]), Registro = d$creada, Embarque = d$embarque_estimado,
             Sacos = d$sacos, MargenKg = d$margen_kg, MNFCC = d$sacos * 70 * d$margen_kg,
             SacosMes = d$sacos * 30 / d$frecuencia_dias, Pedido = d$pedido_id,
             SacosPedido = del_pedido(operacional$pedidos, "sacos"),
             MNFCCPedido = del_pedido(operacional$margenes, "MNFCC"),
             CumplSacos = .presupuesto_razon(del_pedido(operacional$pedidos, "sacos"), d$sacos),
             CumplMNFCC = .presupuesto_razon(del_pedido(operacional$margenes, "MNFCC"), d$sacos * 70 * d$margen_kg),
             Accion = agenda$asunto[accion], FechaAccion = agenda$seguimiento[accion],
             Responsable = .asesor_nombre(d$responsable, catalogo), Motivo = d$motivo)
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
        .titulo_seccion("Potencial comercial", descripcion = "Solo oportunidades activas, en sacos de 70 kg."),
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
      # El pedido vinculado se lee completo: los filtros de fecha no deben borrar un resultado ya logrado.
      operacional <- list(clientes = .tabla_fuente(pub, "clientes"), pedidos = .tabla_fuente(pub, "pedidos"),
                          margenes = .tabla_fuente(pub, "margenes"))
      d <- .oportunidades_datos(pub$crm$tablas, operacional)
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
      concretadas <- sum(d$Estado == "Concretada")
      sin_dato <- function(campo) paste(sum(is.na(activas[[campo]])), "sin dato")
      proximas <- sum(activas$Embarque >= hoy & activas$Embarque <= hoy + 30, na.rm = TRUE)
      conteos <- c(nrow(activas), sum(d$Estado == "Vencida"), concretadas)
      list(valores = c(vapply(conteos, .presupuesto_formato, character(1), "entero"),
                       .presupuesto_formato(sum(activas$Sacos, na.rm = TRUE), "entero"),
                       .presupuesto_formato(sum(activas$MNFCC, na.rm = TRUE), "moneda_entera")),
           detalles = c(paste("de", nrow(d), "registradas"), paste("Por vencer en 30 días:", proximas),
                        paste(.presupuesto_formato(.presupuesto_razon(concretadas, cerradas), "percent"),
                              "de", cerradas, "cerradas"),
                        sin_dato("Sacos"), sin_dato("MNFCC")))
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
      col_labels = c(MNFCC = "MNFCC ($COP)"),
      col_specs = list(Oportunidades = formato("entero"), Sacos = formato("entero"),
                       Participación = formato("percent"), MNFCC = formato("moneda_entera")))
    output$distribucion <- plotly::renderPlotly({
      d <- resumen()
      d <- utils::head(d[!is.na(d$Sacos), , drop = FALSE], 10L)
      validate(need(nrow(d) > 0, "Sin sacos potenciales para graficar."))
      texto <- vapply(seq_len(nrow(d)), function(i) {
        campos <- c(Sacos = .presupuesto_formato(d$Sacos[i], "entero"),
                    `MNFCC potencial` = .presupuesto_formato(d$MNFCC[i], "moneda_entera"),
                    Oportunidades = d$Oportunidades[i])
        paste0("<b>", htmltools::htmlEscape(d$Dimensión[i]), "</b><br>", .presupuesto_hover(campos))
      }, character(1))
      p <- plotly::plot_ly(x = d$Sacos, y = d$Dimensión, type = "bar", orientation = "h", height = 320,
                           marker = list(color = "#DA291C"), hovertext = texto, textposition = "none",
                           hovertemplate = "%{hovertext}<extra></extra>")
      .presupuesto_plot(p, list(hovermode = "closest",
                                xaxis = c(list(title = "Sacos"), .presupuesto_marcas_eje(d$Sacos)),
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
      if (nzchar(input$cliente %||% "")) d <- d[d$PerCod == input$cliente, , drop = FALSE]
      mostrar <- input$mostrar %||% "Todas"
      if (mostrar == "Activas") d <- d[d$activa, , drop = FALSE]
      if (mostrar %in% names(.oportunidad_colores)) d <- d[d$Estado == mostrar, , drop = FALSE]
      d[order(!d$activa, d$Embarque), , drop = FALSE]
    })
    fecha <- list(cell = function(valor) if (is.na(valor)) "—" else .formato_fecha_crm(valor))
    cumplimiento <- c(formato("percent"), list(style = function(valor) {
      if (is.finite(valor)) list(color = .presupuesto_color_cumplimiento(valor), fontWeight = "bold")
    }))
    tabla <- racafeModulos::TablaVancouverServer("detalle", visibles, id_col = "oportunidad_id",
      modo_seleccion = "fila", descargable = requireNamespace("writexl", quietly = TRUE),
      nombre_archivo = "oportunidades",
      columnas = c("Oportunidad", "Cliente", "Producto", "Estado", "Embarque", "Sacos", "MNFCC", "CumplSacos",
                   "CumplMNFCC",
                   "FechaAccion"),
      col_labels = c(MNFCC = "MNFCC ($COP)", CumplSacos = "Cumpl. sacos",
                     CumplMNFCC = "Cumpl. MNFCC", FechaAccion = "Próxima acción"),
      col_specs = list(Embarque = fecha, FechaAccion = fecha, Sacos = formato("entero"),
                       MNFCC = formato("moneda_entera"), CumplSacos = cumplimiento, CumplMNFCC = cumplimiento,
                       Estado = list(style = function(valor) {
                         if (valor == "Vencida") list(color = .presupuesto_semaforo[["bajo"]], fontWeight = "bold")
                       })))
    observeEvent(tabla$seleccion(), {
      fila <- tabla$seleccion()$fila
      tabla$limpiar()
      elegida(fila$oportunidad_id)
      valor <- function(campo, tipo) .presupuesto_formato(fila[[campo]], tipo)
      dia <- function(campo) .formato_fecha_crm(fila[[campo]])
      ficha <- c(Oportunidad = fila$Oportunidad, Cliente = fila$Cliente, Producto = fila$Producto, Tipo = fila$Tipo,
                 Estado = fila$Estado, `Fecha de registro` = dia("Registro"), `Embarque estimado` = dia("Embarque"),
                 Sacos = valor("Sacos", "entero"), `Sacos al mes` = valor("SacosMes", "entero"),
                 `Margen por kilo ($COP)` = valor("MargenKg", "moneda_entera"),
                 `MNFCC potencial ($COP)` = valor("MNFCC", "moneda_entera"),
                 `Pedido vinculado` = sub("|", " · ", fila$Pedido, fixed = TRUE),
                 `Sacos del pedido` = valor("SacosPedido", "entero"),
                 `MNFCC cerrado del pedido ($COP)` = valor("MNFCCPedido", "moneda_entera"),
                 `Próxima acción` = fila$Accion, `Fecha de la próxima acción` = dia("FechaAccion"),
                 Responsable = fila$Responsable, `Último motivo registrado` = fila$Motivo)
      accion <- function(id, etiqueta, icono) {
        racafeForms::racafeButton(ns(id), etiqueta, icon = icono, variant = "secondary")
      }
      showModal(racafeForms::racafeModalDetail(title = "Detalle de la oportunidad", size = "subventana2",
        easy_close = TRUE, .traza_vancouver_completa(data.frame(Campo = names(ficha), Valor = unname(ficha))),
        footer = racafeForms::racafeModalFooter(
          accion("editar", "Editar", "pen"), accion("proxima", "Próxima acción", "calendar-check"),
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
