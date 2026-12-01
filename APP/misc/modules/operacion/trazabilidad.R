# Trazabilidad por compañía y pedido ----

.traza_etapas <- list(
  asignacion = list(titulo = "Asignación de lotes", tablas = c(lotes = "Lotes asignados")),
  produccion = list(titulo = "Producción", tablas = c(produccion = "Producción por lote")),
  despacho = list(titulo = "Despacho", tablas = c(despachos = "Despacho por lote")),
  embarque = list(titulo = "Embarque y zarpe", tablas = c(embarques = "Referencias de embarque"),
                  nota = "La fecha registrada del buque es una referencia. El zarpe efectivo requiere confirmación."),
  documentos = list(titulo = "Documentos",
                    tablas = c(documentos_embarque = "Documentos de embarque",
                              documentos_factura = "Documentos de factura", documentos_lote = "Envíos por lote")),
  facturacion = list(titulo = "Facturación",
                     tablas = c(facturas_exterior = "Facturas de exterior", facturas_exterior_lotes = "Lotes facturados",
                                facturas_nacionales_lotes = "Detalle nacional", facturas = "Referencias en PyG")),
  cartera = list(titulo = "Cartera y pagos",
                 tablas = c(cartera_pedidos = "Cartera del pedido",
                           saldo_exterior = "Saldo registrado en facturas de exterior", pagos = "Pagos en embarque")),
  cierre = list(titulo = "Cierre financiero", tablas = c(margen = "Margen en PyG", cierres_financieros_ref = "Referencias de cierre"),
                nota = "La referencia identifica el cierre asociado al lote. La fecha efectiva está pendiente de fuente.")
)

.traza_nombres_eventos <- c(facturacion = "Facturación", anulacion_factura = "Anulación de factura",
                             contabilizacion = "Contabilización", referencia_factura_pyg = "Referencia en PyG")

.traza_columnas <- function(datos, campos) {
  claves <- intersect(c("PdcLin", campos, "clave_repetida", "clave_incompleta"), names(datos))
  salida <- datos[claves]
  etiquetas <- c(PdcLin = "Línea", kg_despacho = "Peso despachado (kg)", kg_facturados = "Peso facturado (kg)",
                 sacos_despachados_70 = "Sacos despachados (70 kg)", sacos_facturados_70 = "Sacos facturados (70 kg)",
                 anulada_al_corte = "Anulación confirmada al corte")
  nombres <- unname(etiquetas[claves])
  faltan <- is.na(nombres)
  nombres[faltan] <- tools::toTitleCase(gsub("_", " ", claves[faltan], fixed = TRUE))
  stats::setNames(salida, nombres)
}

.traza_tabla_ui <- function(id) {
  if (.disponible_api("racafeModulos", "TablaVancouverUI")) {
    return(racafeModulos::TablaVancouverUI(id, descargable = requireNamespace("writexl", quietly = TRUE)))
  }
  tagList(div(class = "d-flex justify-content-end", uiOutput(paste0(id, "_excel"))), .tabla_ui(id))
}

.TrazabilidadUI <- function(id) {
  ns <- NS(id)
  tagList(
    div(title = "Busca por compañía, número de pedido, código de cliente o razón social.",
        .selector_clientes(ns("pedido"), "Pedido", placeholder = "Buscar por pedido o cliente")),
    uiOutput(ns("ficha")),
    do.call(bs4Dash::tabsetPanel, c(list(id = ns("pestana")), list(
      tabPanel("Líneas de embarque", value = "lineas", .traza_tabla_ui(ns("lineas"))),
      tabPanel("Mercado al crear el pedido", value = "mercado",
        uiOutput(ns("kpis_mercado")), uiOutput(ns("estado_mercado")), .traza_tabla_ui(ns("mercado")),
        uiOutput(ns("controles_mercado")),
        if (requireNamespace("plotly", quietly = TRUE)) plotly::plotlyOutput(ns("historico"), height = "300px"))),
      lapply(names(.traza_etapas), function(clave) {
        etapa <- .traza_etapas[[clave]]
        tabPanel(etapa$titulo, value = clave, if (clave == "cierre") uiOutput(ns("margen_total")), lapply(names(etapa$tablas), function(tabla) {
          tagList(if (length(etapa$tablas) > 1L) tags$h6(etapa$tablas[[tabla]]), .traza_tabla_ui(ns(tabla)))
        }), if (!is.null(etapa$nota)) .nota_pie_crm(etapa$nota))
      }), list(
      tabPanel("Cronología", value = "cronologia", uiOutput(ns("cronologia"))))))
  )
}

.traza_campo <- function(datos, campo) {
  valores <- unique(as.character(datos[[campo]]))
  valores <- valores[!is.na(valores) & nzchar(trimws(valores))]
  if (length(valores)) paste(valores, collapse = " · ") else "No disponible"
}

.traza_peso <- function(lineas) {
  kg <- lineas$kg %||% numeric()
  kg[!is.finite(kg) | kg < 0] <- NA_real_
  kg
}

.traza_borde <- function(caja) shiny::tagAppendAttributes(caja, class = "border-right border-danger")

.traza_metrica <- function(valor, etiqueta, icono = NULL, detalle = NULL) {
  .traza_borde(racafeForms::racafeMetric(valor, etiqueta, detail = detalle, icon = icono, padding = "compact"))
}

.traza_fechas <- function(fechas) {
  fechas <- sort(unique(fechas[!is.na(fechas)]))
  if (!length(fechas)) return("Sin información")
  paste(.formato_fecha_crm(unique(fechas[c(1L, length(fechas))])), collapse = " – ")
}

.traza_bandera <- function(iso) {
  if (is.na(iso) || !grepl("^[A-Z]{2}$", iso)) return(NULL)
  intToUtf8(utf8ToInt(iso) - utf8ToInt("A") + 127462L)
}

.traza_mercado <- function(historico, dia) {
  claves <- .IND_CLAVES_CANON
  if (!is.data.frame(historico) || !"FechaActualizacion" %in% names(historico) || is.na(dia)) return(NULL)
  fechas <- as.Date(historico$FechaActualizacion, tz = "America/Bogota")
  filas <- which(fechas == dia)
  if (!length(filas)) return(NULL)
  valores <- vapply(claves, function(clave) {
    datos <- unique(vapply(filas, function(i) .ValorColumnaIndicador(historico[i, , drop = FALSE], clave), numeric(1)))
    if (length(datos) == 1L) datos else NA_real_
  }, numeric(1))
  data.frame(Fecha = dia, Indicador = unname(.IND_NOMBRES_VISIBLES[claves]),
             Valor = unname(valores), Unidad = unname(.IND_UNIDADES[claves]))
}

.TrazabilidadServer <- function(id, publicaciones, operativo, pedido_solicitado = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    observeEvent(operativo()$pedidos, {
      datos <- operativo()
      d <- datos$pedidos
      nombres <- rep_len(NA_character_, nrow(d %||% data.frame()))
      if (!is.null(datos$clientes$PerRazSoc)) {
        nombres <- datos$clientes$PerRazSoc[match(d$PerCod, datos$clientes$PerCod)]
      }
      opciones <- if (nrow(d %||% data.frame())) stats::setNames(d$pedido_id,
        paste(d$CiaCod, d$PdcCod, .cliente_etiqueta(d$PerCod, nombres), sep = " · ")) else character()
      updateSelectizeInput(session, "pedido", choices = c("Seleccione un pedido" = "", opciones),
                           selected = intersect(isolate(input$pedido), opciones), server = TRUE)
    }, ignoreNULL = FALSE)
    if (is.function(pedido_solicitado)) observeEvent(pedido_solicitado(), {
      clave <- pedido_solicitado()
      if (clave %in% operativo()$pedidos$pedido_id) updateSelectizeInput(session, "pedido", selected = clave)
    })

    ficha <- reactive({
      req(nzchar(input$pedido %||% ""))
      datos <- operativo()
      pedido <- datos$pedidos[which(datos$pedidos$pedido_id == input$pedido), , drop = FALSE]
      req(nrow(pedido) == 1L)
      clientes <- datos$clientes %||% data.frame()
      cliente <- clientes[which(clientes$PerCod == pedido$PerCod), , drop = FALSE]
      list(pedido = pedido, cliente = cliente)
    })
    recortar <- function(d, clave) {
      if (is.null(d)) return(data.frame())
      d[which(d$pedido_id == clave), , drop = FALSE]
    }
    lineas <- reactive(recortar(operativo()$lineas_pedido, ficha()$pedido$pedido_id))
    pyg <- reactive(recortar(.tabla_fuente(publicaciones(), "margenes"), ficha()$pedido$pedido_id))
    ciclo <- function(nombre) {
      d <- recortar(.tabla_fuente(publicaciones(), nombre), ficha()$pedido$pedido_id)
      if ("PdcLin" %in% names(d)) d <- d[which(is.na(d$PdcLin) | d$PdcLin %in% lineas()$PdcLin), , drop = FALSE]
      d
    }
    lotes <- reactive(ciclo("lotes"))
    embarques <- reactive(ciclo("embarques"))
    exterior <- reactive(ciclo("facturas_exterior"))
    subconjunto <- function(datos, fechas, campos) {
      disponibles <- intersect(fechas, names(datos))
      tiene_dato <- rep(FALSE, nrow(datos))
      for (campo in disponibles) {
        x <- as.character(datos[[campo]])
        tiene_dato <- tiene_dato | (!is.na(x) & nzchar(trimws(x)) & !x %in% c("0", "/"))
      }
      .traza_columnas(datos[tiene_dato, , drop = FALSE], campos)
    }
    facturas <- reactive(unique(pyg()[intersect(c("sucursal", "factura", "fecha"), names(pyg()))]))
    kg <- reactive(.traza_peso(lineas()))
    historico <- reactive(tryCatch(.LeerHistoricoIndicadores(), error = function(e) NULL))
    mercado <- reactive({
      req(identical(input$pestana, "mercado"))
      dia <- ficha()$pedido$fecha_creacion
      d <- .traza_mercado(historico(), dia)
      if (!is.null(d)) cbind(Pedido = ficha()$pedido$PdcCod, d)
    })
    detalle_lineas <- reactive({
      d <- lineas()
      d$kg <- kg()
      d$sacos <- d$kg / 70
      nombres <- c(PdcLin = "Línea", LinNegCod = "Código de línea de negocio", LinNegNom = "Línea de negocio",
        categoria_homologada = "Categoría", producto_homologado = "Producto", LinProCod = "Código de producto",
        LinProNom = "Producto de origen", MrcNom = "Marca", MCNom = "Nombre comercial", PaisDtn = "Destino",
        PuertoDtn = "Puerto de destino", PaisOri = "Origen", PuertoOri = "Puerto de origen",
        cantidad_original = "Cantidad registrada", UMeCod = "Unidad original", factor_kg = "Kg por unidad",
        kg = "Peso neto (kg)", sacos = "Sacos de 70 kg", valor = "Valor de línea", moneda = "Moneda",
        fecha_embarque_linea = "Embarque programado", fecha_estimada = "Fecha estimada")
      campos <- intersect(names(nombres), names(d))
      tabla <- stats::setNames(d[campos], unname(nombres[campos]))
      if (!nrow(tabla)) return(tabla)
      total <- tabla[NA_integer_, , drop = FALSE]
      tabla$Línea <- as.character(tabla$Línea)
      total$Línea <- "TOTAL"
      total[["Peso neto (kg)"]] <- .dp_suma(d$kg)
      total[["Sacos de 70 kg"]] <- .dp_suma(d$sacos)
      rbind(tabla, total)
    })
    tablas <- list(
      lineas = detalle_lineas, mercado = mercado, facturas = facturas, margen = pyg,
      lotes = reactive(.traza_columnas(lotes(), c("sucursal", "lote", "fecha_asignacion", "cantidad_asignada", "estado"))),
      produccion = reactive(subconjunto(lotes(), "fecha_produccion",
        c("sucursal", "lote", "fecha_produccion", "sacos_produccion", "estado"))),
      despachos = reactive(subconjunto(lotes(), "fecha_despacho",
        c("sucursal", "lote", "fecha_despacho", "instruccion_despacho", "kg_despacho", "sacos_despachados_70"))),
      embarques = reactive(.traza_columnas(embarques(),
        c("anio_embarque", "consecutivo", "sucursal", "buque", "naviera", "reserva", "confirmacion", "estado",
          "fecha_buque", "fecha_embarque_registrada"))),
      documentos_embarque = reactive(subconjunto(embarques(),
        c("fecha_envio_documentos", "fecha_entrega_documentos", "guia"),
        c("consecutivo", "factura_referenciada", "guia", "mensajeria", "fecha_envio_documentos", "fecha_entrega_documentos"))),
      documentos_factura = reactive(subconjunto(exterior(),
        c("fecha_envio_documentos", "fecha_entrega_documentos", "guia"),
        c("prefijo", "factura", "guia", "fecha_envio_documentos", "fecha_entrega_documentos"))),
      documentos_lote = reactive(subconjunto(lotes(), "fecha_envio_factura",
        c("sucursal", "lote", "fecha_envio_factura"))),
      saldo_exterior = reactive(.traza_columnas(exterior(),
        c("prefijo", "factura", "fecha_vencimiento", "saldo", "estado", "anulada_al_corte"))),
      facturas_exterior = reactive(.traza_columnas(exterior(),
        c("prefijo", "factura", "fecha_factura", "estado", "estado_contable", "fecha_contabilizacion",
          "kg_facturados", "sacos_facturados_70", "valor", "anulada_al_corte", "fecha_anulacion"))),
      facturas_exterior_lotes = reactive(.traza_columnas(ciclo("facturas_exterior_lotes"),
        c("prefijo", "factura", "sucursal", "lote", "kg_facturados", "sacos_facturados_70", "valor", "lote_anulado"))),
      facturas_nacionales_lotes = reactive(.traza_columnas(ciclo("facturas_nacionales_lotes"),
        c("prefijo", "factura", "fecha_factura", "sucursal", "lote", "kg_facturados", "sacos_facturados_70",
          "valor", "estado", "lote_anulado"))),
      cartera_pedidos = reactive(.traza_columnas(ciclo("cartera_pedidos"),
        c("tipo", "factura", "fecha_cartera", "fecha_vencimiento", "moneda", "valor", "saldo", "estado"))),
      pagos = reactive(subconjunto(embarques(), c("fecha_pago_registrada", "referencia_pago"),
        c("consecutivo", "factura_referenciada", "referencia_pago", "fecha_pago_registrada"))),
      cierres_financieros_ref = reactive(.traza_columnas(ciclo("cierres_financieros_ref"),
        c("prefijo", "factura", "sucursal", "lote", "numero_cierre", "anio_cierre")))
    )
    for (clave in names(tablas)) local({
      tabla <- clave
      datos <- reactive(tablas[[tabla]]() %||% data.frame())
      descargar <- requireNamespace("writexl", quietly = TRUE)
      if (.disponible_api("racafeModulos", "TablaVancouverServer")) {
        racafeModulos::TablaVancouverServer(tabla, data = datos, descargable = descargar,
          id_col = if (tabla == "lineas") "Línea",
          nombre_archivo = reactive(paste("pedido", ficha()$pedido$PdcCod, tabla, sep = "-")))
      } else {
        .tabla_server(tabla, datos, output)
        if (descargar) {
          output[[paste0(tabla, "_excel")]] <- renderUI({
            req(nrow(datos()))
            racafeForms::racafeButtonDownload(ns(paste0(tabla, "_archivo")), "Excel", size = "xs")
          })
          output[[paste0(tabla, "_archivo")]] <- downloadHandler(
            filename = function() paste0("pedido-", ficha()$pedido$PdcCod, "-", tabla, ".xlsx"),
            content = function(path) writexl::write_xlsx(datos(), path = path))
        }
      }
    })

    financiera <- reactive({
      d <- pyg()
      if (nrow(d)) .dp_suma(d$MNFCC) else NA_real_
    })
    cantidades <- reactive({
      l <- lotes()
      d <- l[which(!is.na(l$fecha_despacho)), , drop = FALSE]
      verificable <- nrow(d) && all(c("clave_repetida", "clave_incompleta", "sacos_despachados_70") %in% names(d)) &&
        isTRUE(all(!d$clave_repetida & !d$clave_incompleta))
      c(Solicitados = if (length(kg())) .dp_suma(kg()) / 70 else NA_real_,
        Asignados = NA_real_, Producidos = NA_real_,
        Despachados = if (verificable) .dp_suma(d$sacos_despachados_70) else NA_real_,
        Facturados = NA_real_, "Con cierre financiero" = NA_real_)
    })
    pasos <- reactive({
      p <- ficha()$pedido
      d <- lineas()
      l <- lotes()
      f <- exterior()
      fechas <- list(p$fecha_creacion, c(d$fecha_estimada, d$fecha_embarque_linea), l$fecha_asignacion,
        l$fecha_produccion, l$fecha_despacho, c(f$fecha_factura, ciclo("facturas_nacionales_lotes")$fecha_factura), NULL)
      detalle <- vapply(fechas, .traza_fechas, character(1))
      if (detalle[2L] == "Sin información" && !is.na(p$periodo_cabecera %||% NA_character_)) {
        detalle[2L] <- .formato_fecha_crm(p$periodo_cabecera, mes = TRUE)
      }
      estado <- ifelse(detalle == "Sin información", "pending", "completed")
      color <- ifelse(estado == "pending", "#6C757D", "#198754")
      estado[2L] <- "pending"
      if (detalle[2L] != "Sin información") {
        color[2L] <- "#0D6EFD"
        detalle[2L] <- paste("Programado ·", detalle[2L])
      }
      if (is.finite(financiera())) {
        estado[7L] <- "completed"
        color[7L] <- "#198754"
        detalle[7L] <- "Margen registrado · Fecha sin información"
      }
      if (nrow(f) && isTRUE(all(f$anulada_al_corte)) && !nrow(ciclo("facturas_nacionales_lotes"))) {
        estado[6L] <- "cancelled"
        color[6L] <- "#DA291C"
        detalle[6L] <- paste("Anulado ·", detalle[6L])
      }
      iconos <- c("file", "calendar", "boxes", "industry", "truck", "file-invoice", "check")
      iconos[detalle == "Sin información"] <- "question"
      data.frame(id = c("creacion", "programacion", "asignacion", "produccion", "despacho", "facturacion", "cierre"),
        title = c("Creación", "Programación", "Asignación de lotes", "Producción", "Despacho",
                  "Facturación", "Cierre financiero"),
        status = estado, color = color, icon = iconos, description = detalle, tooltip = detalle)
    })
    output$avance <- renderUI({
      req(ficha())
      if (.disponible_api("racafeShiny", "racafeStepper")) {
        return(racafeShiny::racafeStepper(ns("pasos"), isolate(pasos()), selectable = FALSE,
                                          showProgress = FALSE, showPercent = FALSE))
      }
      d <- pasos()
      racafeForms::racafeInfoGrid(lapply(seq_len(nrow(d)), function(i) {
        racafeForms::racafeInfoItem(d$title[i], d$description[i])
      }), columns = 4L)
    })
    if (.disponible_api("racafeShiny", "updateRacafeStepper")) observeEvent(pasos(), {
      racafeShiny::updateRacafeStepper(session, "pasos", steps = pasos(), selectable = FALSE)
    })

    output$ficha <- renderUI({
      if (!nzchar(input$pedido %||% "") || !input$pedido %in% operativo()$pedidos$pedido_id) {
        return(.nota("Seleccione un pedido disponible.", "muted"))
      }
      p <- ficha()$pedido
      cliente <- ficha()$cliente
      d <- lineas()
      l <- lotes()
      e <- embarques()
      q <- cantidades()
      nombre <- .traza_campo(cliente, "PerRazSoc")
      numero <- paste(p$CiaCod, p$PdcCod, sep = " · ")
      referencia <- .traza_campo(p, "PdcCntCli")
      estado <- .traza_campo(p, "estado_original")
      mes <- if (is.na(p$periodo_cabecera %||% NA_character_)) "Sin información" else {
        .formato_fecha_crm(p$periodo_cabecera, mes = TRUE)
      }
      total_lotes <- if (nrow(l)) as.character(nrow(unique(l[intersect(c("sucursal", "lote"), names(l))]))) else {
        "Sin información"
      }
      negociado <- if (is.finite(p$valor %||% NA_real_)) paste(.formato_moneda_crm(p$valor), p$moneda)
      margen <- if (is.finite(financiera())) paste(.formato_moneda_crm(financiera()), "COP")
      cantidad <- function(x) if (is.finite(x)) .formato_cantidad(round(x, 2)) else "Sin información"
      paises <- unique(d[intersect(c("ISO2Dtn", "PaisDtn"), names(d))])
      destinos <- lapply(seq_len(nrow(paises)), function(i) {
        pais <- paises$PaisDtn[i] %||% NA_character_
        iso <- paises$ISO2Dtn[i] %||% NA_character_
        if (is.na(pais) && is.na(iso)) return(NULL)
        filas <- if (!is.na(iso)) which(d$ISO2Dtn == iso) else which(d$PaisDtn == pais)
        puerto <- .traza_campo(d[filas, , drop = FALSE], "PuertoDtn")
        div(class = "d-flex align-items-center mb-2",
          tags$span(class = "h2 mr-2 mb-0", .traza_bandera(iso)),
          div(tags$strong(if (is.na(pais)) iso else pais),
              tags$small(class = "d-block text-muted", if (puerto == "No disponible") {
                "Puerto no disponible"
              } else paste("Puerto de destino ·", puerto))))
      })
      peso <- cantidad(if (length(kg())) .dp_suma(kg()) else NA_real_)
      indicadores <- c("Sacos solicitados (70 kg)" = cantidad(q[[1L]]), "Peso neto (kg)" = peso,
        "Valor negociado" = negociado %||% "Sin información",
        "Líneas" = as.character(nrow(d)), "Lotes" = total_lotes, "Mes programado" = mes)
      bloques <- list(
        "Identificación" = list("Pedido" = numero, "Cliente" = nombre, "Código de cliente" = p$PerCod,
          "Referencia del cliente" = referencia, "Estado registrado" = estado, "Líneas" = nrow(d), "Lotes" = total_lotes),
        "Gestión comercial" = list("Asesor" = .traza_campo(p, "Asesor"), "Creado por" = .traza_campo(p, "UsuarioCreacion"),
          "Línea de negocio" = "20000", "Segmento" = .traza_campo(cliente, "Segmento"),
          "Creación" = .traza_fechas(p$fecha_creacion), "Cierre comercial" = .traza_fechas(p$fecha_cierre_comercial)),
        "Características del café" = list("Productos" = .traza_campo(d, "LinProNom"),
          "Categorías" = .traza_campo(d, "categoria_homologada"), "Marcas" = .traza_campo(d, "MrcNom"),
          "Nombres comerciales" = .traza_campo(d, "MCNom"), "Origen" = .traza_campo(d, "PaisOri"),
          "Unidades originales" = .traza_campo(d, "UMeCod")),
        "Logística y embarque" = list("Destino" = .traza_campo(d, "PaisDtn"), "Puerto de destino" = .traza_campo(d, "PuertoDtn"),
          "Puerto de origen" = .traza_campo(d, "PuertoOri"), "Mes programado" = mes,
          "Fecha estimada" = .traza_fechas(d$fecha_estimada), "Producción" = .traza_fechas(l$fecha_produccion),
          "Despacho" = .traza_fechas(l$fecha_despacho), "Fecha del buque" = .traza_fechas(e$fecha_buque),
          "Zarpe efectivo" = "Pendiente de integración", "Naviera" = .traza_campo(e, "naviera"),
          "Reserva" = .traza_campo(e, "reserva"), "Peso neto (kg)" = peso,
          "Sacos despachados (70 kg)" = cantidad(q[[4L]])),
        "Condiciones financieras" = list("Forma de pago" = .traza_campo(p, "ForPagNom"),
          "Moneda de negociación" = .traza_campo(p, "moneda"), "Valor negociado" = negociado,
          "Diferencial" = .traza_campo(p, "diferencial_venta"), "Posición de bolsa" = .traza_campo(p, "PdcLotNyc"),
          "Facturación" = pasos()$description[6L], "Margen en PyG" = margen,
          "Año de cierre referenciado" = .traza_campo(ciclo("cierres_financieros_ref"), "anio_cierre"))
      )
      .traza_borde(racafeForms::racafePanel(padding = "compact",
        div(class = "d-flex flex-wrap justify-content-between mb-3",
          div(class = "mb-2", tags$span(class = "text-danger font-weight-bold", icon("ship"), paste("Pedido", numero)),
            tags$h5(class = "mt-1 mb-2 font-weight-bold", nombre),
            div(class = "d-flex flex-wrap",
              racafeForms::racafeDataBadge("Código de cliente", p$PerCod),
              racafeForms::racafeDataBadge("Referencia", referencia),
              racafeForms::racafeDataBadge("Línea de negocio", "20000"),
              racafeForms::racafeStatusBadge(paste("Estado", estado)))),
          if (length(Filter(Negate(is.null), destinos))) destinos else tags$small("Puerto no disponible")),
        div(class = "row mb-3", lapply(seq_along(indicadores), function(i) {
          div(class = "col-6 col-md-4 col-lg-2 mb-2",
              .traza_metrica(indicadores[[i]], names(indicadores)[i],
                             icono = c("boxes", "weight", "coins", "list", "box", "calendar")[i]))
        })),
        div(class = "row row-cols-1 row-cols-sm-2 row-cols-lg-5 mb-3", lapply(seq_along(bloques), function(i) {
          campos <- bloques[[i]]
          div(class = paste("col mb-2", if (i > 1L) "border-left"),
              racafeForms::racafeDetailSection(tagList(icon(c("id-card", "briefcase", "coffee", "ship", "coins")[i]),
                                                  names(bloques)[i]),
                racafeForms::racafeInfoGrid(lapply(names(campos), function(etiqueta) {
                  racafeForms::racafeInfoItem(etiqueta, campos[[etiqueta]])
                }), columns = 1L)))
        })),
        tags$h6("Avance comercial y operativo"), uiOutput(ns("avance")),
        tags$h6(class = "mt-3", "Conciliación de cantidades"),
        div(class = "row", lapply(seq_along(q), function(i) {
          valor <- q[[i]]
          base <- q[[1L]]
          proporcion <- if (is.finite(valor) && is.finite(base) && base > 0) valor / base else NA_real_
          texto <- if (is.finite(proporcion)) paste0(cantidad(100 * proporcion), "% · Saldo ", cantidad(base - valor))
          color <- if (!is.finite(proporcion)) "bg-secondary" else if (proporcion >= 1) "bg-success" else "bg-danger"
          ancho <- if (is.finite(proporcion)) max(0, min(100, 100 * proporcion)) else 100
          barra <- tags$div(class = "progress mt-2", tags$div(class = paste("progress-bar", color),
                                                             style = paste0("width:", ancho, "%")))
          div(class = "col-6 col-md-4 col-lg-2 mb-2", .traza_metrica(cantidad(valor), names(q)[i],
            detalle = tagList(barra, if (is.finite(proporcion) && proporcion > 1) paste(texto, "· Excedente") else texto)))
        })),
        .nota_pie_crm("Las cantidades se expresan en sacos de 70 kg cuando existe peso verificable para la etapa.")))
    })
    output$margen_total <- renderUI({
      d <- pyg()
      monto <- if (nrow(d)) .dp_suma(d$MNFCC) else NA_real_
      .nota_pie_crm(paste("MNFCC registrado en PyG ·", if (is.finite(monto)) {
        paste(.formato_moneda_crm(monto), "COP")
      } else "No disponible"))
    })
    output$cronologia <- renderUI({
      d <- ciclo("ciclo_pedido_eventos")
      d <- d[which(d$etapa %in% names(.traza_nombres_eventos) & !is.na(d$fecha)), , drop = FALSE]
      if (!nrow(d) && nrow(pyg())) {
        f <- pyg()
        d <- data.frame(fecha = f$fecha, etapa = "referencia_factura_pyg", PdcLin = NA_character_)
        d <- d[!is.na(d$fecha), , drop = FALSE]
      }
      fechas <- sort(unique(d$fecha))
      contenido <- lapply(seq_along(fechas), function(i) {
        filas <- d[d$fecha == fechas[i], , drop = FALSE]
        registros <- unique(data.frame(evento = unname(.traza_nombres_eventos[filas$etapa]), linea = filas$PdcLin))
        tags$ul(lapply(seq_len(nrow(registros)), function(j) {
          tags$li(registros$evento[j], if (!is.na(registros$linea[j])) paste("· Línea", registros$linea[j]))
        }))
      })
      cierre <- if (is.finite(financiera())) {
        paste("Margen registrado en PyG ·", .formato_moneda_crm(financiera()), "COP. Fecha de cierre sin información.")
      } else if (nrow(ciclo("cierres_financieros_ref"))) "Referencia de cierre registrada. Fecha efectiva sin información."
      if (.disponible_api("racafeShiny", "racafeTimeline") && .disponible_api("racafeShiny", "racafeTimelineItem")) {
        items <- lapply(seq_along(fechas), function(i) {
          racafeShiny::racafeTimelineItem(paste0("fecha-", i), "Facturación", date = fechas[i], content = contenido[[i]])
        })
        if (!is.null(cierre)) items <- c(items, list(
          racafeShiny::racafeTimelineItem("cierre", "Cierre financiero", content = tags$p(cierre))))
        return(racafeShiny::racafeTimeline(ns("ciclo"), items = items, title = "Facturación y cierre financiero",
                                          variant = "compact", order = "asc", showOrder = TRUE, maxHeight = 480))
      }
      tagList(lapply(seq_along(fechas), function(i) {
        tagList(tags$strong(.formato_fecha_crm(fechas[i])), contenido[[i]])
      }), if (!is.null(cierre)) tags$p(tags$strong("Cierre financiero"), " · ", cierre),
      if (!length(fechas) && is.null(cierre)) .nota("Sin eventos financieros documentados.", "muted"))
    })
    output$estado_mercado <- renderUI({
      d <- mercado()
      .nota_pie_crm(if (is.null(d)) "Sin registro histórico de mercado para el día de creación." else {
        "Referencia diaria del mercado en la fecha de creación. El historial no certifica la cotización a la hora exacta."
      })
    })
    output$kpis_mercado <- renderUI({
      d <- mercado()
      req(nrow(d %||% data.frame()))
      claves <- c("TRM", "PrecioNY", "PrecioCarga", "Diferencial", "UGCRacafe", "UGCFNC")
      valores <- d$Valor[match(claves, .IND_CLAVES_CANON)]
      textos <- .FormatearIndicadores(valores, claves)
      racafeForms::racafeMetricGrid(lapply(seq_along(claves), function(i) {
        .traza_metrica(if (nzchar(textos[i])) textos[i] else "No disponible",
                       .IND_NOMBRES_CORTOS[[claves[i]]], detalle = .formato_fecha_crm(d$Fecha[1L]))
      }), columns = 3L)
    })
    output$controles_mercado <- renderUI({
      req(identical(input$pestana, "mercado"), is.data.frame(historico()), !is.na(ficha()$pedido$fecha_creacion))
      racafeForms::racafeFormRow(
        racafeForms::racafeInputSelect(ns("indicador"), "Indicador", setNames(.IND_CLAVES_CANON, .IND_NOMBRES_CORTOS),
                                      selected = "TRM", uppercase = FALSE),
        racafeForms::racafeInputSelect(ns("ventana"), "Ventana histórica",
                                      c("15 días" = "15", "30 días" = "30", "60 días" = "60", "90 días" = "90"),
                                      selected = "30"), columns = 2L)
    })
    if (requireNamespace("plotly", quietly = TRUE)) output$historico <- plotly::renderPlotly({
      req(identical(input$pestana, "mercado"), input$indicador %in% .IND_CLAVES_CANON,
          input$ventana %in% c("15", "30", "60", "90"))
      d <- historico()
      fecha <- ficha()$pedido$fecha_creacion
      req(is.data.frame(d), "FechaActualizacion" %in% names(d), !is.na(fecha))
      dias <- as.Date(d$FechaActualizacion, tz = "America/Bogota")
      filas <- which(abs(as.numeric(dias - fecha)) <= as.integer(input$ventana))
      valores <- vapply(filas, function(i) .ValorColumnaIndicador(d[i, , drop = FALSE], input$indicador), numeric(1))
      serie <- unique(data.frame(Fecha = dias[filas], Valor = valores))
      serie <- serie[is.finite(serie$Valor) & !duplicated(serie$Fecha) &
                      !duplicated(serie$Fecha, fromLast = TRUE), , drop = FALSE]
      serie <- serie[order(serie$Fecha), , drop = FALSE]
      validate(need(nrow(serie), "Sin observaciones históricas verificables en esta ventana."))
      nombre <- .IND_NOMBRES_CORTOS[[input$indicador]]
      p <- plotly::plot_ly(serie, x = ~Fecha, y = ~Valor, type = "scatter", mode = "lines+markers",
                           hovertemplate = .plotly_hover_crm("%{x|%d/%m/%Y}", nombre, "%{y:,.2f}"))
      marca <- list(type = "line", x0 = as.character(fecha), x1 = as.character(fecha), y0 = 0, y1 = 1,
                    xref = "x", yref = "paper", line = list(dash = "dot", color = "#DA291C"))
      p <- plotly::layout(p, shapes = list(marca), yaxis = list(title = .IND_UNIDADES[[input$indicador]]))
      plotly::config(p, displayModeBar = FALSE)
    })
  })
}
