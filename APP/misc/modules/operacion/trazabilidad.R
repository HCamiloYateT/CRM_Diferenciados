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
  cierre = list(titulo = "Cierre financiero", tablas = c(cierres_financieros_ref = "Referencias de cierre"),
                nota = "La referencia identifica el cierre asociado al lote. La fecha efectiva está pendiente de fuente.")
)

.traza_nombres_eventos <- c(
  creacion = "Creación del pedido", cierre_comercial = "Cierre comercial", embarque_programado = "Embarque programado",
  fecha_estimada_linea = "Fecha estimada de la línea", asignacion = "Asignación de lote", produccion = "Producción",
  despacho = "Despacho", fecha_buque = "Fecha registrada del buque", embarque_registrado = "Embarque registrado",
  envio_documentos = "Envío de documentos", entrega_documentos = "Entrega de documentos",
  pago_registrado = "Pago registrado", facturacion = "Facturación", anulacion_factura = "Anulación de factura",
  contabilizacion = "Contabilización", cartera = "Registro en cartera", referencia_factura_pyg = "Referencia en PyG"
)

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
      tabPanel("Resumen", value = "resumen", uiOutput(ns("resumen")), .tabla_ui(ns("referencias"))),
      tabPanel("Creación", value = "creacion", uiOutput(ns("creacion"))),
      tabPanel("Cierre comercial", value = "cierre_comercial", uiOutput(ns("cierre_comercial"))),
      tabPanel("Líneas", value = "lineas", .traza_tabla_ui(ns("lineas"))),
      tabPanel("Mercado al crear el pedido", value = "mercado",
        uiOutput(ns("estado_mercado")), uiOutput(ns("kpis_mercado")), .traza_tabla_ui(ns("mercado")),
        uiOutput(ns("controles_mercado")),
        if (requireNamespace("plotly", quietly = TRUE)) plotly::plotlyOutput(ns("historico"), height = "300px")),
      tabPanel("Programación", value = "programacion",
        .tabla_ui(ns("programacion")), .nota_pie_crm("Fechas estimadas y programadas por línea."))),
      lapply(names(.traza_etapas), function(clave) {
        etapa <- .traza_etapas[[clave]]
        tabPanel(etapa$titulo, value = clave, lapply(names(etapa$tablas), function(tabla) {
          tagList(if (length(etapa$tablas) > 1L) tags$h6(etapa$tablas[[tabla]]), .traza_tabla_ui(ns(tabla)))
        }), if (!is.null(etapa$nota)) .nota_pie_crm(etapa$nota))
      }), list(
      tabPanel("Margen", value = "margen", uiOutput(ns("margen_total")), .traza_tabla_ui(ns("margen")),
        .nota_pie_crm("El MNFCC corresponde al PyG vinculado. No permite inferir margen provisional ni cierre financiero.")),
      tabPanel("Conciliación", value = "conciliacion", uiOutput(ns("conciliacion")), .traza_tabla_ui(ns("auditoria"))),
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

.traza_eventos <- function(pedido, referencias, pyg) {
  eventos <- data.frame(Fecha = pedido$fecha_creacion, Evento = "Creación del pedido",
                        Referencia = pedido$PdcCod, Usuario = pedido$UsuarioCreacion %||% NA_character_)
  if (nrow(referencias)) {
    fechas <- referencias[!is.na(referencias$fecha), , drop = FALSE]
    eventos <- rbind(eventos, data.frame(Fecha = fechas$fecha,
      Evento = rep("Embarque programado", nrow(fechas)), Referencia = fechas$referencia, Usuario = rep(NA_character_, nrow(fechas))))
  }
  if (nrow(pyg)) {
    eventos <- rbind(eventos, unique(data.frame(Fecha = pyg$fecha, Evento = "Factura registrada en PyG",
      Referencia = paste(pyg$sucursal, pyg$factura, sep = " · "), Usuario = NA_character_)))
  }
  eventos[order(eventos$Fecha, na.last = TRUE), , drop = FALSE]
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
    referencias <- reactive(recortar(.tabla_fuente(publicaciones(), "referencias_embarque"), ficha()$pedido$pedido_id))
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
    auditoria <- reactive({
      clave <- ficha()$pedido$pedido_id
      d <- .tabla_fuente(publicaciones(), "calidad")
      llaves <- c(clave, paste(clave, lineas()$PdcLin, sep = "/"))
      if (is.null(d)) return(data.frame())
      d[d$clave %in% llaves, intersect(c("clave", "codigo"), names(d)), drop = FALSE]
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
        fecha_embarque_linea = "Embarque programado")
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
      lineas = detalle_lineas, mercado = mercado, facturas = facturas, margen = pyg, auditoria = auditoria,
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
    .tabla_server("referencias", referencias, output)

    output$ficha <- renderUI({
      if (!nzchar(input$pedido %||% "") || !input$pedido %in% operativo()$pedidos$pedido_id) {
        return(.nota("Seleccione un pedido disponible.", "muted"))
      }
      p <- ficha()$pedido
      d <- lineas()
      nombre <- .traza_campo(ficha()$cliente, "PerRazSoc")
      campo <- function(etiqueta, valor) tags$div(tags$strong(etiqueta), " ", valor)
      racafeForms::racafePanel(title = paste("Pedido", p$CiaCod, p$PdcCod, "·", nombre), padding = "compact",
        div(class = "d-flex flex-wrap mb-2",
          racafeForms::racafeDataBadge("Código de cliente", p$PerCod),
          racafeForms::racafeDataBadge("Líneas", as.character(nrow(d))),
          racafeForms::racafeDataBadge("Lotes de operación", if (nrow(lotes())) {
            as.character(nrow(unique(lotes()[intersect(c("sucursal", "lote"), names(lotes()))])))
          } else "No disponible"),
          racafeForms::racafeDataBadge("Línea de negocio", "20000")),
        fluidRow(
          column(4, campo("Asesor", .traza_campo(p, "Asesor")),
                 campo("Creado por", .traza_campo(p, "UsuarioCreacion")),
                 campo("Referencia del cliente", .traza_campo(p, "PdcCntCli")),
                 campo("Estado registrado", .traza_campo(p, "estado_original"))),
          column(4, campo("Productos", .traza_campo(d, "LinProNom")),
                 campo("Marcas", .traza_campo(d, "MrcNom")),
                 campo("Nombres comerciales", .traza_campo(d, "MCNom")),
                 campo("Destino", .traza_campo(d, "PaisDtn"))),
          column(4, campo("Creación", if (is.na(p$fecha_creacion)) "No disponible" else .formato_fecha_crm(p$fecha_creacion)),
                 campo("Mes programado", .traza_campo(p, "periodo_cabecera")),
                 campo("Moneda de negociación", .traza_campo(p, "moneda")),
                 campo("Forma de pago", .traza_campo(p, "ForPagNom")))))
    })
    output$resumen <- renderUI({
      p <- ficha()$pedido
      values <- c("Sacos solicitados (70 kg)" = .formato_cantidad(.dp_suma(kg()) / 70),
        "Peso neto (kg)" = .formato_cantidad(.dp_suma(kg())),
        "Valor negociado" = if (is.finite(p$valor %||% NA_real_)) {
          paste(.formato_moneda_crm(p$valor), p$moneda)
        } else "No disponible",
        "Sacos despachados (70 kg)" = {
          d <- lotes()
          filas <- which(!is.na(d$fecha_despacho))
          marcas <- c("clave_repetida", "clave_incompleta", "sacos_despachados_70")
          sin_repetir <- length(filas) && all(marcas %in% names(d)) &&
            isTRUE(all(!d$clave_repetida[filas] & !d$clave_incompleta[filas]))
          if (sin_repetir) .formato_cantidad(.dp_suma(d$sacos_despachados_70[filas])) else "No disponible"
        })
      if (!nrow(lineas())) values[1:2] <- "No disponible"
      tagList(fluidRow(class = "mb-2", lapply(names(values), function(titulo) {
        column(3, racafeForms::racafePanel(title = titulo, padding = "compact", tags$strong(values[[titulo]])))
      })), .nota_pie_crm(c("Las cantidades solicitadas se convierten a sacos a partir del peso neto en kilogramos.",
                           "Los compromisos corresponden a programación de embarque.",
                           "El despacho muestra el peso documentado en lotes con fecha y clave verificables.")))
    })
    output$margen_total <- renderUI({
      d <- pyg()
      monto <- if (nrow(d)) .dp_suma(d$MNFCC) else NA_real_
      .nota_pie_crm(paste("MNFCC registrado en PyG ·", if (is.finite(monto)) {
        paste(.formato_moneda_crm(monto), "COP")
      } else "No disponible"))
    })
    output$conciliacion <- renderUI({
      incidencias <- sum(is.na(kg()))
      .nota_pie_crm(c(sprintf("%s líneas sin peso neto válido entre %s líneas visibles.", incidencias, nrow(lineas())),
        sprintf("%s registros de lotes operativos y %s referencias de factura en PyG.", nrow(lotes()), nrow(facturas())),
        "Las tablas conservan la línea de cada registro y señalan claves repetidas o incompletas."))
    })
    .tabla_server("programacion", reactive(
      .traza_columnas(lineas(), c("fecha_embarque_linea", "fecha_estimada"))), output)
    output$creacion <- renderUI({
      p <- ficha()$pedido
      .nota_pie_crm(c(
        paste("Fecha de creación ·", if (is.na(p$fecha_creacion)) "No disponible" else .formato_fecha_crm(p$fecha_creacion)),
        paste("Usuario creador ·", .traza_campo(p, "UsuarioCreacion"))))
    })
    output$cierre_comercial <- renderUI({
      fecha <- ficha()$pedido$fecha_cierre_comercial
      .nota_pie_crm(if (length(fecha) && !is.na(fecha)) {
        paste("Fecha de cierre comercial ·", .formato_fecha_crm(fecha))
      } else "Sin fecha de cierre comercial registrada.")
    })
    output$cronologia <- renderUI({
      d <- ciclo("ciclo_pedido_eventos")
      if (nrow(d)) {
        titulos <- unname(.traza_nombres_eventos[d$etapa])
        titulos[is.na(titulos)] <- gsub("_", " ", d$etapa[is.na(titulos)], fixed = TRUE)
        eventos <- data.frame(Fecha = d$fecha, Evento = titulos,
          Referencia = ifelse(is.na(d$PdcLin), "", paste("Línea", d$PdcLin)),
          Estado = unname(c(registrado = "Registrado", programado = "Programado", referencia = "Referencia")[d$tipo]))
      } else eventos <- .traza_eventos(ficha()$pedido, referencias(), pyg())
      if (.disponible_api("racafeShiny", "racafeTimeline") && .disponible_api("racafeShiny", "racafeTimelineItem")) {
        items <- lapply(seq_len(nrow(eventos)), function(i) {
          racafeShiny::racafeTimelineItem(paste0("evento-", i), eventos$Evento[i], date = eventos$Fecha[i],
            subtitle = if (nzchar(eventos$Referencia[i])) eventos$Referencia[i],
            status = if ("Estado" %in% names(eventos) && !is.na(eventos$Estado[i])) eventos$Estado[i])
        })
        return(racafeShiny::racafeTimeline(ns("ciclo"), items = items, title = "Ciclo del pedido",
                                          variant = "compact", order = "asc", showOrder = TRUE, maxHeight = 480))
      }
      tags$ul(lapply(seq_len(nrow(eventos)), function(i) {
        tags$li(.formato_fecha_crm(eventos$Fecha[i]), " · ",
                tags$strong(eventos$Evento[i]), " · ", eventos$Referencia[i])
      }))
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
      fluidRow(class = "mb-2", lapply(seq_along(claves), function(i) {
        column(4, racafeForms::racafePanel(title = .IND_NOMBRES_CORTOS[[claves[i]]], padding = "compact",
          tags$strong(if (nzchar(textos[i])) textos[i] else "No disponible"),
          tags$div(tags$small(.formato_fecha_crm(d$Fecha[1L])))))
      }))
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
