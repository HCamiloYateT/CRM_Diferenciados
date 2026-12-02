# Trazabilidad por compañía y pedido ----

.traza_etapas <- list(
  cierre = list(titulo = "Cierre financiero", tablas = c(margen = "PyG por lote y factura", cierres_financieros_ref = "Referencias de cierre"),
                nota = "La referencia identifica el cierre asociado al lote. La fecha efectiva está pendiente de fuente.")
)

.traza_nombres_eventos <- c(creacion = "Creación del pedido", cierre_comercial = "Cierre comercial registrado",
  embarque_programado = "Embarque programado", fecha_estimada_linea = "Fecha estimada de embarque",
  asignacion = "Asignación de lote", produccion = "Producción", despacho = "Despacho",
  fecha_cierre_puerto = "Cierre en puerto (referencia)", fecha_buque = "Fecha del buque (referencia)",
  embarque_registrado = "Embarque registrado", envio_confirmacion = "Envío de confirmación",
  envio_documentos = "Envío de factura", entrega_documentos = "Entrega de factura", facturacion = "Facturación",
  referencia_factura_pyg = "Referencia de factura en PyG")

.traza_vancouver_completa <- function(d, decimales = 2L) {
  if (!nrow(d)) return(.nota("Sin registros disponibles.", "muted"))
  if (.disponible_api("racafeShiny", "racafeTableVancouver")) {
    return(racafeShiny::racafeTableVancouver(d, header_color = "#6B7280", decimals = decimales,
      total_rows = FALSE, total_columns = FALSE))
  }
  tags$table(class = "table table-sm",
    tags$thead(tags$tr(lapply(names(d), tags$th))),
    tags$tbody(lapply(seq_len(nrow(d)), function(i) {
      tags$tr(lapply(d[i, ], function(x) tags$td(if (!is.na(x)) x)))
    })))
}

.traza_eje_mercado <- function(desde, hasta) {
  corto <- as.integer(hasta - desde) <= 31L
  fechas <- if (corto) seq(desde, hasta, by = "7 days") else {
    marcas <- seq(as.Date(format(desde, "%Y-%m-01")), hasta, by = "month")
    marcas <- marcas[marcas >= desde]
    marcas[seq.int(1L, length(marcas), by = max(1L, ceiling(length(marcas) / 10)))]
  }
  etiquetas <- .meses_abreviados_crm[as.integer(format(fechas, "%m"))]
  if (corto) etiquetas <- paste(format(fechas, "%d"), etiquetas)
  if (format(desde, "%Y") != format(hasta, "%Y")) etiquetas <- paste(etiquetas, format(fechas, "%Y"))
  list(type = "date", tickmode = "array", tickvals = as.character(fechas), ticktext = etiquetas,
       range = as.character(c(desde, hasta)))
}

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
  div(class = "crm-pedido-detalle",
    div(class = "crm-pedido-selector", title = "Busca por número de pedido, referencia del cliente, código de cliente o razón social.",
        .selector_clientes(ns("pedido"), "Pedido", placeholder = "Buscar por pedido o cliente")),
    uiOutput(ns("ficha")),
    do.call(bs4Dash::tabsetPanel, c(list(id = ns("pestana")), list(
      tabPanel("Líneas de embarque", value = "lineas", div(
        shiny::tagAppendChildren(uiOutput(ns("composicion_lineas")),
          if (.disponible_api("racafeShiny", "racafePreloader")) {
            racafeShiny::racafePreloader("calculando", "Preparando composición…", show_logo = FALSE)$html
          }))),
      tabPanel("Mercado al crear el pedido", value = "mercado", shiny::tagAppendChildren(
        uiOutput(ns("tablero_mercado")), if (.disponible_api("racafeShiny", "racafePreloader")) {
          racafeShiny::racafePreloader("consultar", "Consultando histórico de mercado…", show_logo = FALSE)$html
        }))),
      list(tabPanel("Lotes", value = "lotes", uiOutput(ns("fichas_lotes"))),
           tabPanel("Logística", value = "logistica", shiny::tagAppendChildren(uiOutput(ns("logistica")),
             if (.disponible_api("racafeShiny", "racafePreloader")) {
               racafeShiny::racafePreloader("calculando", "Preparando logística…", show_logo = FALSE)$html
             }))),
      list(tabPanel("Facturación", value = "facturacion",
        racafeForms::racafeInputRadio(ns("vista_facturacion"), "Vista",
          c("Por factura" = "factura", "Por lote" = "lote"), selected = "factura"),
        shiny::tagAppendChildren(uiOutput(ns("fichas_facturacion")),
          if (.disponible_api("racafeShiny", "racafePreloader")) {
            racafeShiny::racafePreloader("calculando", "Preparando facturación…", show_logo = FALSE)$html
          }))),
      list(tabPanel("Cartera y pagos", value = "cartera",
        fluidRow(column(6, racafeForms::racafeInputRadio(ns("vista_cartera"), "Vista",
          c("Por pedido" = "pedido", "Por factura" = "factura"), selected = "pedido")),
          column(3, dateInput(ns("corte_cartera"), "Fecha de corte", format = "dd/mm/yyyy",
                              value = as.Date(Sys.time(), tz = "America/Bogota")))),
        uiOutput(ns("detalle_cartera")))),
      lapply(names(.traza_etapas), function(clave) {
        etapa <- .traza_etapas[[clave]]
        detalle <- lapply(names(etapa$tablas), function(tabla) {
          tagList(tags$h6(etapa$tablas[[tabla]]), .traza_tabla_ui(ns(tabla)))
        })
        tabPanel(etapa$titulo, value = clave, uiOutput(ns("margen_total")),
          .traza_mercado_colapsable(ns("detalle_pyg"), "Detalle completo del PyG y referencias de cierre",
                                   detalle, .nota_pie_crm(etapa$nota)))
      }), list(
      tabPanel("Cronología", value = "cronologia", uiOutput(ns("cronologia"))))))
  )
}

.traza_campo <- function(datos, campo, por_linea = FALSE) {
  valores <- unique(as.character(datos[[campo]]))
  valores <- valores[!is.na(valores) & nzchar(trimws(valores))]
  if (!length(valores)) return("No disponible")
  if (por_linea) return(tagList(lapply(unique(toupper(trimws(valores))), tags$div)))
  paste(valores, collapse = " · ")
}

.traza_peso <- function(lineas) {
  kg <- lineas$kg %||% numeric()
  kg[!is.finite(kg) | kg < 0] <- NA_real_
  kg
}

.traza_caja <- function(id, ns, etiqueta, simbolo, valor, detalle = NULL) {
  if (.disponible_api("racafeModulos", "cajaValor_ui") && .disponible_api("racafeModulos", "cajaValor_server")) {
    return(div(class = "crm-pedido-caja", racafeModulos::cajaValor_ui(ns(id), texto = etiqueta,
      icono = simbolo, detalle = detalle, compact = TRUE, mostrar_boton = FALSE)))
  }
  shiny::tagAppendAttributes(
    racafeForms::racafeMetric(valor, etiqueta, detail = detalle, icon = simbolo, padding = "compact"),
    class = "crm-pedido-metrica")
}

# Consolida una medida por documento o lote. Un conflicto de grano deja el total sin verificar.
.traza_sumar_etapa <- function(datos, columnas, volumen) {
  if (!nrow(datos) || !all(columnas %in% names(datos)) || length(volumen) != nrow(datos) ||
      any(!is.finite(volumen))) {
    return(NA_real_)
  }
  llaves <- datos[columnas]
  if (anyNA(llaves) || any(vapply(llaves, function(x) any(!nzchar(trimws(x))), logical(1)))) return(NA_real_)
  if ("clave_repetida" %in% names(datos) && !isTRUE(all(!datos$clave_repetida))) return(NA_real_)
  if ("clave_incompleta" %in% names(datos) && !isTRUE(all(!datos$clave_incompleta))) return(NA_real_)
  registros <- unique(cbind(llaves, volumen))
  if (anyDuplicated(registros[columnas])) return(NA_real_)
  sum(registros$volumen)
}

.traza_lotes_70 <- function(lotes, lineas, fecha, campo, respaldo = NULL) {
  d <- lotes[which(!is.na(lotes[[fecha]])), , drop = FALSE]
  if (!nrow(d)) return(NA_real_)
  factor <- .dp_numero(as.character(.dp_col(lineas, "factor_kg")))[match(d$PdcLin, lineas$PdcLin)]
  factor[which(factor <= 0)] <- NA_real_
  original <- .dp_numero(as.character(.dp_col(d, campo)))
  volumen <- original * factor / 70
  if (!is.null(respaldo) && respaldo %in% names(d)) {
    faltan <- !is.finite(volumen) | (original == 0 & d[[respaldo]] > 0)
    filas <- which(faltan)
    volumen[filas] <- d[[respaldo]][filas]
  }
  .traza_sumar_etapa(d, c("sucursal", "lote"), volumen)
}

.traza_fechas <- function(fechas) {
  fechas <- sort(unique(fechas[!is.na(fechas)]))
  if (!length(fechas)) return("Sin información")
  paste(.formato_fecha_crm(unique(fechas[c(1L, length(fechas))])), collapse = " – ")
}

.traza_referencia <- function(pedidos) {
  referencia <- .dp_col(pedidos, "PdcRefCli")
  vacia <- is.na(referencia) | !nzchar(trimws(referencia))
  referencia[vacia] <- .dp_col(pedidos, "PdcCntCli")[vacia]
  referencia
}

.traza_opciones <- function(pedidos, clientes) {
  if (is.null(pedidos) || !nrow(pedidos)) return(character())
  nombres <- rep(NA_character_, nrow(pedidos))
  if (!is.null(clientes$PerRazSoc)) nombres <- clientes$PerRazSoc[match(pedidos$PerCod, clientes$PerCod)]
  referencia <- .traza_referencia(pedidos)
  con_referencia <- !is.na(referencia) & nzchar(trimws(referencia))
  etiqueta <- ifelse(con_referencia, paste(pedidos$PdcCod, referencia, sep = " · "), pedidos$PdcCod)
  stats::setNames(pedidos$pedido_id, paste(etiqueta, .cliente_etiqueta(pedidos$PerCod, nombres), sep = " · "))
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

.traza_atributos_linea <- list(
  "Características del producto" = c(LinProCod = "Código de producto", LinProNom = "Tipo de producto",
    MrcNom = "Marca", MCNom = "Nombre comercial", categoria_homologada = "Categoría",
    producto_homologado = "Producto", preparacion = "Preparación", calidad = "Calidad",
    certificaciones = "Certificaciones"),
  "Cantidades y presentación" = c(cantidad = "Cantidad registrada", unidad_presentacion = "Unidad original",
    factor_kg = "Peso unitario (kg)", kg = "Peso neto (kg)", sacos_70 = "Sacos de 70 kg", participacion = "Participación"),
  "Condiciones de negociación" = c(moneda = "Moneda", precio_negociado = "Precio negociado",
    unidad_negociacion = "Unidad de negociación", diferencial_venta = "Diferencial",
    posicion_bolsa = "Posición de bolsa", valor = "Valor negociado"),
  "Logística particular" = c(PaisOri = "País de origen", PuertoOri = "Puerto de origen", PaisDtn = "País de destino",
    PuertoDtn = "Puerto de destino", fecha_embarque_linea = "Embarque programado", fecha_estimada = "Fecha estimada")
)

.traza_formato_linea <- function(valor, campo) {
  if (length(valor) != 1L || is.na(valor) || !nzchar(trimws(as.character(valor)))) return("—")
  if (inherits(valor, "Date")) return(.formato_fecha_crm(valor))
  if (campo == "participacion") return(paste0(.formato_cantidad(round(100 * valor, 1)), "%"))
  if (campo %in% c("valor", "precio_negociado")) return(.formato_moneda_crm(valor))
  if (is.numeric(valor)) return(.formato_cantidad(round(valor, 2)))
  as.character(valor)
}

.traza_composicion <- function(datos, kg) {
  datos$kg <- kg
  datos$sacos_70 <- kg / 70
  total_kg <- if (nrow(datos)) .dp_suma(kg) else NA_real_
  total_sacos <- total_kg / 70
  datos$participacion <- if (is.finite(total_sacos) && total_sacos > 0) datos$sacos_70 / total_sacos else {
    rep(NA_real_, nrow(datos))
  }
  list(datos = datos, kg = total_kg, sacos = total_sacos)
}

.traza_tarjetas_lineas <- function(composicion, id, descarga = NULL) {
  d <- composicion$datos
  if (!nrow(d)) return(.nota("El pedido no tiene líneas visibles.", "muted"))
  visibles <- intersect(unlist(lapply(.traza_atributos_linea, names)), names(d))
  particulares <- vapply(d[visibles], function(x) length(unique(x)) > 1L, logical(1))
  visibles <- setdiff(union(c("LinProCod", "LinProNom", "preparacion", "calidad", "cantidad",
                            "unidad_presentacion", "factor_kg"), visibles[particulares]),
                     c("MrcNom", "MCNom", "kg", "sacos_70", "participacion"))
  items <- lapply(seq_len(nrow(d)), function(i) {
    fila <- d[i, , drop = FALSE]
    secciones <- lapply(.traza_atributos_linea, function(dimension) {
      campos <- intersect(names(dimension), visibles)
      if (isTRUE(all.equal(fila$cantidad, fila$sacos_70))) campos <- setdiff(campos, "cantidad")
      campos <- campos[vapply(campos, function(campo) {
        valor <- fila[[campo]]
        campo == "preparacion" || (length(valor) && !is.na(valor) && nzchar(trimws(as.character(valor))))
      }, logical(1))]
      stats::setNames(lapply(campos, function(campo) {
        if (!campo %in% c("valor", "precio_negociado")) return(fila[[campo]])
        moneda <- .dp_col(fila, "moneda")
        if (is.na(moneda) || !nzchar(moneda)) moneda <- NULL
        monto <- suppressWarnings(as.numeric(fila[[campo]]))
        racafeShiny::racafeDetailValue(monto, "currency", currency = moneda)
      }), unname(dimension[campos]))
    })
    secciones <- Filter(length, secciones)
    iconos <- stats::setNames(c("coffee", "boxes", "coins", "ship"), names(.traza_atributos_linea))
    numero <- as.character(fila$PdcLin)
    racafeShiny::racafeCollapsibleListItem(numero, .traza_campo(fila, "MrcNom"),
      racafeShiny::racafeDetailColumns(secciones, iconos), marker = numero, color_key = numero,
      subtitle = paste(unique(c(.traza_campo(fila, "MCNom"), .traza_campo(fila, "LinProNom"))), collapse = " · "),
      metrics = c("Sacos" = fila$sacos_70, "kg netos" = fila$kg))
  })
  racafeShiny::racafeCompositionList(id, items, d$sacos_70, "Líneas de embarque", download = descarga,
    totals = c("Sacos" = composicion$sacos, "kg netos" = composicion$kg),
    total_title = "Total",
    overview_title = "Composición del pedido")
}

.traza_mercado_principales <- c(TRM = "Tasa de cambio (TRM)", PrecioNY = "Cotización del café en Nueva York",
  PrecioCarga = "Precio medio por carga Racafé", Diferencial = "Diferencial de compra de café",
  UGCRacafe = "Costo por kilo de UGQ Racafé", UGCFNC = "Costo por kilo de UGQ según la FNC")

.traza_mercado_historico <- function(datos) {
  if (!is.data.frame(datos) || !"FechaActualizacion" %in% names(datos)) return(NULL)
  fecha <- as.Date(datos$FechaActualizacion, tz = "America/Bogota")
  grupos <- split(which(!is.na(fecha)), fecha[!is.na(fecha)])
  resultado <- lapply(.IND_CLAVES_CANON, function(clave) {
    v <- suppressWarnings(as.numeric(as.character(.dp_col(datos, clave))))
    v[!is.finite(v)] <- NA_real_
    vapply(grupos, function(filas) {
      valores <- unique(v[filas])
      if (length(valores) == 1L) valores else NA_real_
    }, numeric(1), USE.NAMES = FALSE)
  })
  data.frame(FechaActualizacion = as.Date(names(grupos) %||% character()),
             stats::setNames(resultado, .IND_CLAVES_CANON))
}

.traza_estadisticas_mercado <- function(serie, fecha, dias, clave) {
  actual <- serie[[clave]][match(fecha, serie$FechaActualizacion)]
  if (!length(actual)) actual <- NA_real_
  filas <- which(serie$FechaActualizacion < fecha & serie$FechaActualizacion >= fecha - dias &
                   is.finite(serie[[clave]]))
  previos <- serie[[clave]][filas]
  anterior <- if (length(previos)) tail(previos, 1L) else NA_real_
  diferencia <- if (is.finite(anterior) && anterior != 0) actual / anterior - 1 else NA_real_
  rango <- if (length(previos)) stats::quantile(previos, c(0, .25, .5, .75, 1), names = FALSE) else rep(NA_real_, 5)
  list(actual = actual, promedio = if (length(previos)) mean(previos) else NA_real_,
       rango = rango, percentil = if (length(previos) && is.finite(actual)) mean(previos <= actual) else NA_real_,
       diferencia = diferencia)
}

.traza_mercado_colapsable <- function(id, titulo, ...) {
  if (.disponible_api("racafeShiny", "racafeCollapsible")) {
    return(racafeShiny::racafeCollapsible(id, titulo, open = FALSE, ...))
  }
  tags$details(id = id, class = "border rounded p-2", tags$summary(titulo), ...)
}

.traza_mercado_numero <- function(valor) {
  if (length(valor) && is.finite(valor)) .formato_cantidad(round(valor, 2)) else "—"
}

.traza_moneda_indicador <- function(valor, clave) {
  if (!length(valor) || !is.finite(valor)) return("—")
  prefijo <- if (startsWith(.IND_UNIDADES[[clave]], "¢")) "¢" else "$"
  paste0(prefijo, .traza_mercado_numero(valor))
}

.traza_mercado_porcentaje <- function(valor) {
  if (is.finite(valor)) paste0(.traza_mercado_numero(100 * valor), "%") else "—"
}

.traza_resumen_lotes <- function(datos, lineas) {
  completos <- which(!is.na(datos$sucursal) & nzchar(trimws(datos$sucursal)) &
                       !is.na(datos$lote) & nzchar(trimws(datos$lote)) & datos$lote != "0")
  grupos <- split(completos, .prod_id(datos$sucursal[completos], datos$lote[completos]))
  calcular <- function(filas) {
    d <- datos[filas, , drop = FALSE]
    despacho <- d[which(!is.na(d$fecha_despacho)), , drop = FALSE]
    peso <- despacho$kg_despacho
    peso[which(peso <= 0)] <- NA_real_
    registrado <- .traza_sumar_etapa(despacho, c("sucursal", "lote"), peso / 70)
    fechas <- d$fecha_asignacion[!is.na(d$fecha_asignacion)]
    final <- despacho$fecha_despacho
    dias <- if (length(fechas) && length(final)) as.integer(max(final) - min(fechas)) else NA_integer_
    data.frame(sucursal = d$sucursal[1L], lote = d$lote[1L],
      nombre_sucursal = .traza_campo(d, "sucursal_nombre"), lineas = .traza_campo(d, "PdcLin"),
      asignados = .traza_lotes_70(d, lineas, "fecha_asignacion", "cantidad_asignada"),
      producidos = .traza_lotes_70(d, lineas, "fecha_produccion", "sacos_produccion"),
      despacho_pedido = .traza_lotes_70(d, lineas, "fecha_despacho", "sacos_despacho"),
      despacho_registrado = registrado, ciclo_dias = dias)
  }
  list(grupos = grupos, resumen = if (length(grupos)) do.call(rbind, lapply(grupos, calcular)) else data.frame())
}

.TrazabilidadServer <- function(id, publicaciones, operativo, pedido_solicitado = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    observeEvent(operativo()$pedidos, {
      datos <- operativo()
      opciones <- .traza_opciones(datos$pedidos, datos$clientes)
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
    lineas <- reactive({
      p <- ficha()$pedido
      d <- recortar(operativo()$lineas_pedido, p$pedido_id)
      originales <- publicaciones()$operacional$tablas$raw_lineas
      origen <- match("EXPPEDI1", originales$fuente)
      if (!is.na(origen) && nrow(d)) {
        raw <- originales$datos[[origen]]
        filas <- which(raw$CiaCod == p$CiaCod & raw$PdcCod == p$PdcCod)
        raw <- raw[filas, , drop = FALSE]
        indice <- match(d$PdcLin, raw$PdcLin)
        if (!"preparacion" %in% names(d)) d$preparacion <- .dp_col(raw, "PdcPrep")[indice]
        d$calidad <- .dp_col(raw, "PdcCalClf")[indice]
      }
      catalogo <- publicaciones()$operacional$tablas$raw_unidades$datos
      if (!"unidad_presentacion" %in% names(d) && "UMeCod" %in% names(d)) {
        unidades <- if (length(catalogo)) catalogo[[1L]]
        d$unidad_presentacion <- .dp_catalogo_valor(d$UMeCod, unidades, "UMeCod", "UMeNom")
      }
      d
    })
    pyg <- reactive(recortar(.tabla_fuente(publicaciones(), "margenes"), ficha()$pedido$pedido_id))
    ciclo <- function(nombre) {
      d <- recortar(.tabla_fuente(publicaciones(), nombre), ficha()$pedido$pedido_id)
      if ("PdcLin" %in% names(d)) d <- d[which(is.na(d$PdcLin) | d$PdcLin %in% lineas()$PdcLin), , drop = FALSE]
      d
    }
    lotes <- reactive({
      d <- ciclo("lotes")
      if ("sucursal" %in% names(d)) d$sucursal_nombre <- .dp_nombre_sucursal(d$sucursal, .dp_col(d, "sucursal_nombre"))
      d
    })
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
    kg <- reactive(.traza_peso(lineas()))
    historico <- reactive(tryCatch(.traza_mercado_historico(.LeerHistoricoIndicadores()), error = function(e) NULL))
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
      nombres <- c(PdcLin = "Línea",
        preparacion = "Preparación", categoria_homologada = "Categoría", producto_homologado = "Producto", LinProCod = "Código de producto",
        LinProNom = "Producto de origen", MrcNom = "Marca", MCNom = "Nombre comercial", PaisDtn = "Destino",
        PuertoDtn = "Puerto de destino", PaisOri = "Origen", PuertoOri = "Puerto de origen",
        cantidad_original = "Cantidad registrada", unidad_presentacion = "Unidad original", factor_kg = "Kg por unidad",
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
    composicion <- reactive(.traza_composicion(lineas(), kg()))
    output$composicion_lineas <- renderUI({
      if (!nzchar(input$pedido %||% "") || !input$pedido %in% operativo()$pedidos$pedido_id) {
        return(.nota("Seleccione un pedido para consultar su composición.", "muted"))
      }
      clave <- paste(as.character(charToRaw(enc2utf8(ficha()$pedido$pedido_id))), collapse = "")
      descarga <- if (requireNamespace("writexl", quietly = TRUE)) {
        racafeForms::racafeButtonDownload(ns("lineas_completas"), "Excel", size = "xs")
      }
      .traza_tarjetas_lineas(composicion(), ns(paste0("lineas_", clave)), descarga)
    })
    if (requireNamespace("writexl", quietly = TRUE)) output$lineas_completas <- downloadHandler(
      filename = function() paste0("pedido-", ficha()$pedido$PdcCod, "-lineas.xlsx"),
      content = function(path) writexl::write_xlsx(detalle_lineas(), path = path))

    oferta <- reactive({
      p <- ficha()$pedido
      d <- .tabla_fuente(publicaciones(), "offer_list")
      if (is.null(d) || !inherits(d$fecha, "Date")) return(NULL)
      filas <- which(d$CiaCod == p$CiaCod & d$fecha <= p$fecha_creacion)
      if (!length(filas)) return(NULL)
      d <- d[filas, , drop = FALSE]
      d <- d[d$fecha == max(d$fecha), , drop = FALSE]
      d[order(suppressWarnings(as.numeric(d$secuencia)), d$secuencia), , drop = FALSE]
    })
    detalle_oferta <- reactive({
      d <- oferta()
      if (is.null(d)) return(data.frame())
      data.frame(Calidad = d$calidad, Sacos = d$sacos, Embarque = d$embarque, Precio = d$precio, Notas = d$notas)
    })

    tablas <- list(
      margen = reactive({
        d <- pyg()
        nombres <- c(sucursal = "Sucursal", lote = "Lote", factura = "Factura", fecha = "Fecha de factura",
          kilos_pyg = "Kilos en PyG", tasa_factura = "Tasa factura (COP/USD)", ingresos_cop = "Ingresos (COP)",
          COSTO_VENTAS_COMER = "Costo de ventas (COP)", gastos_comerciales_cop = "Gastos comerciales (COP)",
          gastos_financieros_cop = "Gastos financieros y administrativos (COP)", costos_cop = "Costos y gastos (COP)",
          mnfcc_calculado_cop = "MNFCC calculado (COP)",
          MNFCC = "MNFCC reportado (COP)", diferencia_mnfcc_cop = "Diferencia (COP)",
          mcff_centavos_usd_lb = "MCFF (US¢/lb)", observacion_pyg = "Observación del PyG")
        campos <- intersect(names(nombres), names(d))
        stats::setNames(d[campos], unname(nombres[campos]))
      }),
      cuadro_embarques = embarques,
      cierres_financieros_ref = reactive(.traza_columnas(ciclo("cierres_financieros_ref"),
        c("prefijo", "factura", "sucursal", "lote", "numero_cierre", "anio_cierre")))
    )
    for (clave in names(tablas)) local({
      tabla <- clave
      datos <- reactive({
        d <- tablas[[tabla]]() %||% data.frame()
        if ("sucursal" %in% names(d) && tabla != "cuadro_embarques") {
          d$sucursal <- .dp_nombre_sucursal(d$sucursal, .dp_col(d, "sucursal_nombre"))
          d$sucursal_nombre <- NULL
          names(d)[names(d) == "sucursal"] <- "Sucursal"
        }
        d
      })
      descargar <- tabla != "cuadro_embarques" && requireNamespace("writexl", quietly = TRUE)
      if (.disponible_api("racafeModulos", "TablaVancouverServer")) {
        racafeModulos::TablaVancouverServer(tabla, data = datos, descargable = descargar,
          col_specs = reactive({
            fechas <- names(Filter(function(x) inherits(x, "Date"), datos()))
            setNames(lapply(fechas, function(x) list(cell = function(valor) {
              if (is.na(valor)) "" else .formato_fecha_crm(valor)
            })), fechas)
          }),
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
    mcff <- reactive({
      d <- pyg()
      if (!nrow(d) || !all(c("mnfcc_usd", "libras_pyg") %in% names(d))) return(NA_real_)
      if (any(!is.finite(d$mnfcc_usd)) || any(!is.finite(d$libras_pyg))) return(NA_real_)
      100 * sum(d$mnfcc_usd) / sum(d$libras_pyg)
    })
    cierre_con_margen <- reactive(any(is.finite(pyg()$MNFCC %||% numeric())))
    cantidades <- reactive({
      l <- lotes()
      lineas_pedido <- lineas()
      f <- exterior()
      n <- ciclo("facturas_nacionales_lotes")
      exterior_valido <- f[which(toupper(trimws(f$estado)) == "C" & !f$anulada_al_corte %in% TRUE & !is.na(f$fecha_factura)), ,
                           drop = FALSE]
      nacional_valido <- n[which(toupper(trimws(n$estado)) == "C" & !toupper(trimws(n$lote_anulado)) %in% c("S", "SI") &
                                  !is.na(n$fecha_factura)), , drop = FALSE]
      totales_factura <- c(
        if (nrow(exterior_valido)) .traza_sumar_etapa(exterior_valido, c("prefijo", "factura"),
                                                     exterior_valido$sacos_facturados_70),
        if (nrow(nacional_valido)) .traza_sumar_etapa(nacional_valido, c("prefijo", "factura", "sucursal", "lote"),
                                                     nacional_valido$sacos_facturados_70))
      margen <- pyg()
      cerrados <- margen[which(is.finite(margen$MNFCC %||% numeric())), , drop = FALSE]
      completas <- recortar(.tabla_fuente(publicaciones(), "lineas_pedido"), ficha()$pedido$pedido_id)
      cierre_70 <- if (all(completas$PdcLin %in% lineas_pedido$PdcLin)) {
        .traza_sumar_etapa(cerrados, c("sucursal", "lote", "factura"), cerrados$sacos_cierre_70)
      } else NA_real_
      c(Solicitados = if (length(kg())) .dp_suma(kg()) / 70 else NA_real_,
        Asignados = .traza_lotes_70(l, lineas_pedido, "fecha_asignacion", "cantidad_asignada"),
        Producidos = .traza_lotes_70(l, lineas_pedido, "fecha_produccion", "sacos_produccion"),
        Despachados = .traza_lotes_70(l, lineas_pedido, "fecha_despacho", "sacos_despacho", "sacos_despachados_70"),
        Facturados = if (length(totales_factura)) .dp_suma(totales_factura) else NA_real_,
        "Con cierre financiero" = cierre_70)
    })
    indicadores_pedido <- reactive({
      p <- ficha()$pedido
      cantidad <- function(x) if (is.finite(x)) .formato_cantidad(round(x, 2)) else "Sin información"
      mes <- if (is.na(p$periodo_cabecera %||% NA_character_)) "Sin información" else {
        .formato_fecha_crm(p$periodo_cabecera, mes = TRUE)
      }
      negociado <- is.finite(p$valor %||% NA_real_)
      data.frame(etiqueta = c("Sacos", "Peso neto (kg)", "Valor negociado",
                              "Líneas del pedido", "Mes programado"),
        valor = c(cantidad(cantidades()[[1L]]), cantidad(if (length(kg())) .dp_suma(kg()) else NA_real_),
                  if (negociado) paste(.formato_moneda_crm(p$valor), p$moneda) else "Sin información",
                  as.character(nrow(lineas())), mes),
        icono = c("boxes", "weight", "coins", "list", "calendar"),
        detalle = c("Equivalentes de 70 kg", "Cantidad total",
                    if (negociado) p$moneda else "Moneda sin información", "Líneas de embarque",
                    "Compromiso de embarque"))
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
      if (cierre_con_margen()) {
        estado[7L] <- "completed"
        color[7L] <- "#198754"
        detalle[7L] <- "Margen registrado · Fecha sin información"
      }
      if (nrow(f) && isTRUE(all(f$anulada_al_corte)) && !nrow(ciclo("facturas_nacionales_lotes"))) {
        estado[6L] <- "cancelled"
        color[6L] <- "#DA291C"
        detalle[6L] <- paste("Anulado ·", detalle[6L])
      }
      iconos <- ifelse(estado == "completed", "✓", ifelse(estado == "cancelled", "×", "?"))
      if (startsWith(detalle[2L], "Programado")) iconos[2L] <- "▦"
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
      tags$ol(class = "crm-pedido-pasos", lapply(seq_len(nrow(d)), function(i) {
        estado <- if (startsWith(d$description[i], "Programado")) "programado" else d$status[i]
        marcador <- switch(estado, completed = icon("check"), programado = icon("calendar"),
                           cancelled = icon("times"), icon("question"))
        tags$li(class = paste0("crm-pedido-paso-", estado), title = d$tooltip[i],
                tags$span(class = "crm-pedido-paso-marca", marcador), tags$strong(d$title[i]),
                tags$small(d$description[i]))
      }))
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
      numero <- p$PdcCod
      referencia <- .traza_referencia(p)
      estado <- toupper(trimws(.traza_campo(p, "estado_original")))
      estado <- switch(estado, A = "Activo", I = "Inactivo", estado)
      margen <- if (is.finite(financiera())) paste(.formato_moneda_crm(financiera()), "COP")
      cantidad <- function(x) if (is.finite(x)) .formato_cantidad(round(x, 2)) else "Sin información"
      paises <- unique(d[intersect(c("ISO2Dtn", "PaisDtn"), names(d))])
      destinos <- lapply(seq_len(nrow(paises)), function(i) {
        pais <- paises$PaisDtn[i] %||% NA_character_
        iso <- paises$ISO2Dtn[i] %||% NA_character_
        if (is.na(pais) && is.na(iso)) return(NULL)
        filas <- if (!is.na(iso)) which(d$ISO2Dtn == iso) else which(d$PaisDtn == pais)
        puerto <- .traza_campo(d[filas, , drop = FALSE], "PuertoDtn")
        div(class = "crm-pedido-destino", .bandera_pais(iso),
          div(tags$strong(if (is.na(pais)) iso else pais),
              tags$small(class = "d-block text-muted", if (puerto == "No disponible") {
                "Puerto no disponible"
              } else puerto)))
      })
      indicadores <- indicadores_pedido()
      bloques <- list(
        "Gestión comercial" = list("Asesor" = .traza_campo(p, "Asesor"), "Creado por" = .traza_campo(p, "UsuarioCreacion"),
          "Segmento" = .traza_campo(cliente, "Segmento"),
          "Creación" = .traza_fechas(p$fecha_creacion),
          "Cierre comercial" = if (cierre_con_margen()) "Cerrado · Margen registrado" else "Sin margen registrado"),
        "Producto" = list("Productos" = .traza_campo(d, "LinProNom"),
          "Categorías" = .traza_campo(d, "categoria_homologada"), "Marcas" = .traza_campo(d, "MrcNom", por_linea = TRUE),
          "Nombres comerciales" = .traza_campo(d, "MCNom", por_linea = TRUE),
          "Origen" = .traza_campo(d, "PaisOri"),
          "Unidades originales" = .traza_campo(d, "unidad_presentacion")),
        "Logística y embarque" = list("Puerto de origen" = .traza_campo(d, "PuertoOri"),
          "Fecha estimada" = .traza_fechas(d$fecha_estimada), "Fecha del buque" = .traza_fechas(e$fecha_buque),
          "Zarpe efectivo" = "Pendiente de integración", "Naviera" = .traza_campo(e, "naviera"),
          "Reserva" = .traza_campo(e, "reserva")),
        "Trilladora" = list("Sucursal" = .traza_campo(l, "sucursal_nombre"), "Producción" = .traza_fechas(l$fecha_produccion),
          "Despacho" = .traza_fechas(l$fecha_despacho)),
        "Condiciones financieras" = list("Forma de pago" = .traza_campo(p, "ForPagNom"),
          "Moneda de negociación" = .traza_campo(p, "moneda"),
          "Diferencial" = .traza_campo(p, "diferencial_venta"), "Posición de bolsa" = .traza_campo(p, "PdcLotNyc"),
          "Facturación" = pasos()$description[6L], "Margen en PyG" = margen,
          "MCFF" = if (is.finite(mcff())) paste(.formato_cantidad(round(mcff(), 2)), "US¢/lb"),
          "Año de cierre referenciado" = .traza_campo(ciclo("cierres_financieros_ref"), "anio_cierre"))
      )
      panel <- racafeForms::racafePanel(padding = "compact",
        div(class = "crm-pedido-identidad",
          div(class = "crm-pedido-cliente", tags$span(class = "crm-pedido-icono", icon("ship")),
            div(tags$span(class = "crm-pedido-numero", paste("Pedido", numero)),
                tags$h5(class = "crm-pedido-nombre", nombre),
                tags$div(class = "crm-pedido-meta", p$PerCod),
                if (!is.na(referencia) && nzchar(trimws(referencia))) {
                  tags$div(class = "crm-pedido-meta", paste("Referencia", referencia))
                },
                tags$div(class = "crm-pedido-meta", paste("Estado ·", estado)))),
          if (length(Filter(Negate(is.null), destinos))) destinos else tags$small("Puerto no disponible")),
        div(class = "crm-pedido-kpis", lapply(seq_len(nrow(indicadores)), function(i) {
          .traza_caja(paste0("valor_pedido_", i), ns, indicadores$etiqueta[i], indicadores$icono[i],
                      indicadores$valor[i], indicadores$detalle[i])
        })),
        racafeShiny::racafeDetailColumns(bloques, c("briefcase", "coffee", "ship", "industry", "coins")),
        tags$section(class = "crm-pedido-seccion", tags$h6("Avance comercial y operativo"), uiOutput(ns("avance"))),
        tags$section(class = "crm-pedido-seccion",
          div(class = "d-flex justify-content-between flex-wrap", tags$h6("Conciliación de cantidades"),
              tags$small(class = "text-muted", "Sacos equivalentes de 70 kg")),
          div(class = "crm-pedido-cantidades", lapply(seq_along(q), function(i) {
            valor <- q[[i]]
            base <- q[[1L]]
            proporcion <- if (is.finite(valor) && is.finite(base) && base > 0) valor / base else NA_real_
            texto <- if (i == 1L && is.finite(valor)) "Cantidad de referencia" else if (is.finite(proporcion)) {
              paste0(cantidad(100 * proporcion), "% · Saldo ", cantidad(base - valor),
                     if (proporcion > 1) " · Excedente")
            } else "Sin información"
            barra <- if (is.finite(proporcion)) {
              tags$progress(max = 1, value = max(0, min(1, proporcion)), title = texto,
                            class = if (i != 1L && proporcion >= 1) "crm-pedido-cantidad-cumplida")
            } else tags$span(class = "crm-pedido-cantidad-vacia")
            div(class = "crm-pedido-cantidad",
                div(class = "d-flex justify-content-between", tags$span(names(q)[i]),
                    tags$strong(if (is.finite(valor)) cantidad(valor) else "—")),
                barra, tags$small(class = "text-muted", texto))
          }))))
      shiny::tagAppendAttributes(panel, class = "crm-pedido-ficha")
    })
    cierre_financiero <- reactive(.cierre_modelo(pyg()))
    unidades_cierre <- reactive({
      unidades <- c("COP", "USD", "US¢/lb")
      verificadas <- vapply(unidades[-1L], function(unidad) {
        m <- .cierre_modelo(pyg(), unidad)
        all(is.finite(m[c("facturacion", "llamados", "ventas", "comerciales", "financieros")]))
      }, logical(1))
      c("COP", unidades[-1L][verificadas])
    })
    output$margen_total <- renderUI({
      d <- pyg()
      if (!nrow(d)) {
        fuente <- .tabla_fuente(publicaciones(), "margenes")
        return(.nota_pie_crm(if (is.null(fuente)) "El corte actual no incluye el PyG por lote." else
          "El PyG publicado no contiene lotes vinculados a este pedido."))
      }
      m <- cierre_financiero()
      ratio <- .cierre_ratio(m[["reportado"]], m[["ingresos"]])
      metricas <- list(
        racafeForms::racafeMetric(.cierre_formato(m[["ingresos"]], "currency", 0L), "Ingresos netos", "COP"),
        racafeForms::racafeMetric(.cierre_formato(m[["costos"]], "currency", 0L), "Costos y gastos", "COP"),
        racafeForms::racafeMetric(.cierre_formato(m[["reportado"]], "currency", 0L), "MNFCC",
          if (is.finite(ratio)) paste("COP ·", .cierre_formato(ratio, "percent"), "de ingresos netos") else "COP"),
        racafeForms::racafeMetric(.cierre_formato(mcff()), "MCFF", "US¢/lb"))
      procedencia <- publicaciones()$operacional$manifiesto$procedencia
      origen <- unname(procedencia$fuentes["PYG"])
      graficas <- requireNamespace("plotly", quietly = TRUE)
      clave <- paste(as.character(charToRaw(enc2utf8(ficha()$pedido$pedido_id))), collapse = "")
      unidades <- unidades_cierre()
      tagList(
        div(class = "d-flex justify-content-between flex-wrap align-items-center",
          tags$h5("Rentabilidad y cierre financiero"),
          tags$small(paste(c(if (length(origen) && !is.na(origen)) paste("Fuente", origen),
            if (inherits(procedencia$corte, "Date")) paste("Corte", .formato_fecha_crm(procedencia$corte))),
            collapse = " · "))),
        racafeForms::racafeMetricGrid(metricas, columns = 4L),
        div(class = "row mt-3",
          div(class = "col-lg-8", tags$h6("Construcción del margen financiero"),
            racafeForms::racafeInputSelect(ns("unidad_cierre"), "Unidad",
              choices = stats::setNames(unidades, unidades), selected = "COP", uppercase = FALSE, empty = FALSE),
            if (graficas) plotly::plotlyOutput(ns("cascada_cierre"), height = "330px")),
          div(class = "col-lg-4", tags$h6("Composición de los ingresos netos"),
            if (graficas) plotly::plotlyOutput(ns("composicion_cierre"), height = "390px"))),
        tags$h6("Estado de resultados del pedido"),
        .cierre_tabla_estado(m),
        .cierre_lotes(d, ns(paste0("rentabilidad_", clave)), if (requireNamespace("writexl", quietly = TRUE)) {
          racafeForms::racafeButtonDownload(ns("cierre_excel"), "Excel", size = "xs")
        }),
        tags$h6("Comparación de rentabilidad entre productos"),
        racafeForms::racafeInputSelect(ns("indicador_cierre"), "Indicador",
          choices = c("Margen bruto" = "bruto", "MNFCC" = "mnfcc", "MCFF" = "mcff",
                      "Contribución al MNFCC" = "contribucion"), selected = "bruto", uppercase = FALSE, empty = FALSE),
        if (graficas) plotly::plotlyOutput(ns("comparacion_cierre"), height = "280px"),
        uiOutput(ns("productos_cierre")),
        .nota_pie_crm(c(
          "El MCFF convierte el MNFCC de cada lote con su tasa de factura y usa el peso físico del PyG.",
          if (!"ingresos_cop" %in% names(d)) "El desglose requiere un nuevo corte del PyG.",
          if (is.finite(m[["diferencia"]]) && abs(m[["diferencia"]]) >= .005) {
            "La diferencia entre el margen calculado y el reportado se conserva en la conciliación."
          },
          if (any(grepl("anulad", .dp_col(d, "observacion_pyg"), ignore.case = TRUE))) {
            "El PyG registra anulaciones posteriores. Consulte las observaciones por lote."
          })))
    })
    if (requireNamespace("plotly", quietly = TRUE)) {
      output$cascada_cierre <- plotly::renderPlotly({
        unidad <- input$unidad_cierre %||% "COP"
        if (!unidad %in% unidades_cierre()) unidad <- "COP"
        p <- .cierre_cascada(.cierre_modelo(pyg(), unidad), unidad)
        validate(need(!is.null(p), "El PyG del corte no contiene las partidas completas de la cascada."))
        p
      })
      output$composicion_cierre <- plotly::renderPlotly({
        p <- .cierre_composicion(cierre_financiero())
        validate(need(!is.null(p), "La composición requiere importes completos y no negativos."))
        p
      })
    }
    comparacion_cierre <- reactive({
      indicador <- input$indicador_cierre %||% "bruto"
      req(nrow(pyg()), indicador %in% c("bruto", "mnfcc", "mcff", "contribucion"))
      .cierre_productos(pyg(), indicador)
    })
    if (requireNamespace("plotly", quietly = TRUE)) {
      output$comparacion_cierre <- plotly::renderPlotly({
        d <- comparacion_cierre()
        indicador <- input$indicador_cierre %||% "bruto"
        valido <- is.finite(d[[2L]])
        validate(need(any(valido), "Sin valores verificables para este indicador."))
        dato <- d[[2L]][valido]
        unidad <- names(d)[2L]
        if (indicador %in% c("bruto", "mnfcc")) {
          dato <- dato / 1e6
          unidad <- sub("COP", "M COP", unidad, fixed = TRUE)
        }
        p <- plotly::plot_ly(x = dato, y = d$Producto[valido], type = "bar", orientation = "h",
          marker = list(color = ifelse(dato < 0, "#DA291C", "#198754")),
          hovertemplate = paste0("%{y}<br><b>",
            if (indicador == "contribucion") "%{x:.2%}" else "%{x:,.2f}", "</b><extra></extra>"))
        plotly::config(plotly::layout(p, yaxis = list(title = "", automargin = TRUE),
          xaxis = list(title = unidad, tickformat = if (indicador == "contribucion") ".0%")), displayModeBar = FALSE)
      })
    }
    output$productos_cierre <- renderUI({
      d <- comparacion_cierre()
      if (identical(input$indicador_cierre, "contribucion")) {
        d[[2L]] <- vapply(d[[2L]], function(x) .cierre_formato(x, "percent"), character(1))
      }
      .traza_vancouver_completa(d)
    })
    if (requireNamespace("writexl", quietly = TRUE)) output$cierre_excel <- downloadHandler(
      filename = function() paste0("pedido-", ficha()$pedido$PdcCod, "-cierre-financiero.xlsx"),
      content = function(path) writexl::write_xlsx(list(
        Estado_resultados = .cierre_estado(cierre_financiero()), PyG_por_lote = pyg(),
        Referencias_cierre = tablas$cierres_financieros_ref()), path))
    output$cronologia <- renderUI({
      pedido <- ficha()$pedido
      d <- ciclo("ciclo_pedido_eventos")
      # Completa cortes anteriores con las mismas fuentes, ya limitadas al pedido y sus líneas.
      fuentes <- list(pedidos = pedido, lineas_pedido = lineas(), lotes = lotes(), embarques = embarques(),
        facturas_exterior = exterior(), facturas_nacionales_lotes = ciclo("facturas_nacionales_lotes"), margenes = pyg())
      campos <- c("fecha", "etapa", "PdcLin")
      publicados <- if (all(campos %in% names(d))) d[campos] else NULL
      disponibles <- .dp_eventos_ciclo(fuentes)
      if (all(campos %in% names(disponibles))) publicados <- rbind(publicados, disponibles[campos])
      d <- unique(publicados)
      d <- d[which(d$etapa %in% names(.traza_nombres_eventos) & !is.na(d$fecha)), , drop = FALSE]
      if (!is.na(pedido$fecha_creacion)) d <- d[which(d$fecha >= pedido$fecha_creacion), , drop = FALSE]
      facturas <- d$fecha[d$etapa == "facturacion"]
      if (length(facturas)) d <- d[which(d$fecha <= max(facturas) & d$etapa != "referencia_factura_pyg"), , drop = FALSE]
      if (!nrow(d)) return(.nota("Sin eventos documentados para este pedido.", "muted"))
      fechas <- sort(unique(d$fecha))
      contenido <- lapply(seq_along(fechas), function(i) {
        filas <- d[d$fecha == fechas[i], , drop = FALSE]
        filas <- filas[order(match(filas$etapa, names(.traza_nombres_eventos)), filas$PdcLin), , drop = FALSE]
        etapas <- unique(filas$etapa)
        list(titulo = if (length(etapas) == 1L) .traza_nombres_eventos[[etapas]] else
               paste(length(etapas), "etapas del pedido"),
             cuerpo = tags$ul(lapply(etapas, function(etapa) {
               lineas_etapa <- unique(stats::na.omit(filas$PdcLin[filas$etapa == etapa]))
               tags$li(.traza_nombres_eventos[[etapa]],
                 if (length(lineas_etapa)) paste("· Líneas", paste(lineas_etapa, collapse = ", ")))
             })))
      })
      if (.disponible_api("racafeShiny", "racafeTimeline") && .disponible_api("racafeShiny", "racafeTimelineItem")) {
        items <- lapply(seq_along(fechas), function(i) {
          racafeShiny::racafeTimelineItem(paste0("fecha-", i), contenido[[i]]$titulo,
            date = fechas[i], content = contenido[[i]]$cuerpo)
        })
        return(racafeShiny::racafeTimeline(ns("ciclo"), items = items, title = "Cronología del pedido",
                                          variant = "compact", order = "asc", showOrder = TRUE, maxHeight = 480))
      }
      tagList(lapply(seq_along(fechas), function(i) {
        tagList(tags$strong(.formato_fecha_crm(fechas[i])), contenido[[i]]$cuerpo)
      }))
    })
    if (.disponible_api("racafeModulos", "cajaValor_ui") && .disponible_api("racafeModulos", "cajaValor_server")) {
      for (i in seq_len(5L)) local({
        fila <- i
        racafeModulos::cajaValor_server(paste0("valor_pedido_", fila), reactive(indicadores_pedido()$valor[fila]),
          formato = NULL, formatear = function(valor) tags$span(valor))
      })
    }
    resumen_lotes <- reactive(.traza_resumen_lotes(lotes(), lineas()))
    output$fichas_lotes <- renderUI({
      req(ficha())
      d <- lotes()
      r <- resumen_lotes()
      tabla <- r$resumen
      clave <- paste(as.character(charToRaw(enc2utf8(ficha()$pedido$pedido_id))), collapse = "")
      suma <- function(n) {
        valores <- tabla[[n]]
        if (any(is.finite(valores))) sum(valores[is.finite(valores)]) else NA_real_
      }
      mostrar <- function(x) .traza_formato_linea(x, "sacos_70")
      etapas <- c("Asignación", "Producción", "Despacho")
      fechas <- c("fecha_asignacion", "fecha_produccion", "fecha_despacho")
      titulo <- paste(nrow(tabla), "lotes ·", length(unique(tabla$sucursal)), "sucursales ·",
                      length(unique(d$PdcLin)), "líneas de embarque")
      rotulos <- c("Asignados", "Producidos", "Despacho reg.")
      medidas <- c("asignados", "producidos", "despacho_registrado")
      detalle <- function(filas, resumen, li) {
        dias_entre <- function(inicio, fin) {
          if (!length(inicio) || !length(fin)) return(NA_character_)
          dias <- as.integer(fin - inicio)
          disponibles <- unique(sort(dias[!is.na(dias) & dias >= 0]))
          if (length(disponibles)) paste(disponibles, collapse = " · ") else NA_character_
        }
        saldo <- with(resumen, asignados - despacho_pedido)
        atributos <- list(
          list("Fecha" = .traza_fechas(filas$fecha_asignacion),
               "Cantidad original" = .traza_campo(filas, "cantidad_asignada"),
               "Unidad registrada" = .traza_campo(li, "unidad_presentacion"),
               "Días desde la creación" = dias_entre(ficha()$pedido$fecha_creacion, filas$fecha_asignacion),
               "Sacos equivalentes" = mostrar(resumen$asignados), "Estado registrado" = .traza_campo(filas, "estado")),
          list("Fecha" = .traza_fechas(filas$fecha_produccion), "Cantidad original" = .traza_campo(filas, "sacos_produccion"),
               "Sacos equivalentes" = mostrar(resumen$producidos),
               "Días desde la asignación" = dias_entre(filas$fecha_asignacion, filas$fecha_produccion)),
          list("Fecha" = .traza_fechas(filas$fecha_despacho),
               "Instrucción" = .traza_campo(filas, "instruccion_despacho"),
               "Peso registrado (kg)" = .traza_campo(filas, "kg_despacho"),
               "Sacos del registro de despacho" = mostrar(resumen$despacho_registrado),
               "Sacos de líneas del pedido" = mostrar(resumen$despacho_pedido),
               "Saldo asignado frente al despacho del pedido" = mostrar(saldo),
               "Días desde la producción" = dias_entre(filas$fecha_produccion, filas$fecha_despacho),
               "Ciclo (días)" = if (isTRUE(resumen$ciclo_dias >= 0)) resumen$ciclo_dias else NA_real_)
        )
        diferencias <- with(resumen, despacho_registrado - despacho_pedido)
        alertas <- c(
          if (any(filas$clave_repetida %in% TRUE)) "Clave repetida",
          if (any(filas$clave_incompleta %in% TRUE)) "Clave incompleta",
          if (is.finite(diferencias) && abs(diferencias) >= .005) "Diferencia entre registro y líneas del pedido",
          if (any(!is.na(filas$fecha_asignacion)) && all(is.na(filas$fecha_produccion))) "Sin producción registrada",
          if (any(!is.na(filas$fecha_produccion)) && all(is.na(filas$fecha_despacho))) "Sin despacho registrado",
          if (isTRUE(resumen$ciclo_dias < 0) ||
              any(filas$fecha_produccion < filas$fecha_asignacion, na.rm = TRUE) ||
              any(filas$fecha_despacho < filas$fecha_produccion, na.rm = TRUE)) "Revisar secuencia de fechas")
        tagList(
          racafeShiny::racafeDetailColumns(stats::setNames(atributos, etapas), c("boxes", "industry", "truck")),
          if (length(alertas)) div(class = "d-flex flex-wrap", lapply(alertas, racafeForms::racafeStatusBadge)),
          if (.disponible_api("racafeShiny", "racafeTableVancouver")) {
            registros <- setdiff(names(filas), c("pedido_id", "registro_id", "sucursal"))
            lapply(seq_along(fechas), function(j) {
              movimientos <- unique(filas[which(!is.na(filas[[fechas[j]]])), registros, drop = FALSE])
              if (nrow(movimientos) > 1L) {
                tagList(tags$h6(etapas[j]), racafeShiny::racafeTableVancouver(movimientos))
              }
            })
          })
      }
      items <- lapply(seq_len(nrow(tabla)), function(i) {
        lote <- tabla[i, , drop = FALSE]
        filas <- d[r$grupos[[i]], , drop = FALSE]
        li <- lineas()[lineas()$PdcLin %in% filas$PdcLin, , drop = FALSE]
        lineas_lote <- unique(stats::na.omit(as.character(filas$PdcLin)))
        linea <- if (length(lineas_lote)) lineas_lote[1L] else NULL
        avance <- vapply(fechas, function(f) .traza_fechas(filas[[f]]), character(1))
        q <- unlist(lote[c("asignados", "producidos", "despacho_pedido")], use.names = FALSE)
        estados <- ifelse(avance != "Sin información" & is.finite(q), "completed", "pending")
        parcial <- which(seq_along(q) > 1L & is.finite(q) & is.finite(q[1L]) & q < q[1L])
        if (length(parcial)) {
          estados[parcial] <- "pending"
          estados[parcial[1L]] <- "current"
          avance[parcial] <- paste("Parcial ·", avance[parcial])
        }
        pasos_lote <- data.frame(id = c("asignacion", "produccion", "despacho"), title = etapas,
          status = estados, description = avance,
          icon = ifelse(estados == "completed", "✓", ifelse(seq_along(q) %in% parcial, "◐", "?")))
        id <- paste(as.character(charToRaw(enc2utf8(names(r$grupos)[i]))), collapse = "")
        racafeShiny::racafeCollapsibleListItem(id, paste("Lote", lote$lote), detalle(filas, lote, li),
          subtitle = .traza_campo(li, "MrcNom"), description = paste("Línea", lote$lineas, "·", lote$nombre_sucursal),
          marker = linea, color_key = linea %||% id, steps = pasos_lote,
          metrics = stats::setNames(unlist(lote[medidas], use.names = FALSE), rotulos))
      })
      descarga <- if (requireNamespace("writexl", quietly = TRUE)) {
        racafeForms::racafeButtonDownload(ns("lotes_excel"), "Excel", size = "xs")
      }
      tagList(
        racafeShiny::racafeProcessList(ns(paste0("lotes_", clave)), items, "Lotes del pedido",
          subtitle = titulo, download = descarga, total_title = "Total",
          totals = if (nrow(tabla)) stats::setNames(vapply(medidas, suma, numeric(1)), rotulos)),
        if (!nrow(tabla)) .nota("Sin lotes operativos identificados para el pedido.", "muted"),
        .nota_pie_crm("El peso registrado en despacho corresponde al registro del lote. Puede diferir de los sacos atribuidos al pedido."))
    })
    if (requireNamespace("writexl", quietly = TRUE)) output$lotes_excel <- downloadHandler(
      filename = function() paste0("pedido-", ficha()$pedido$PdcCod, "-lotes.xlsx"),
      content = function(path) {
        d <- lotes()
        etapa <- function(campo) d[which(!is.na(d[[campo]])), , drop = FALSE]
        writexl::write_xlsx(list(Resumen = resumen_lotes()$resumen, Asignación = etapa("fecha_asignacion"),
          Producción = etapa("fecha_produccion"), Despacho = etapa("fecha_despacho")), path = path)
      })
    facturas_lotes <- reactive(ciclo("facturas_exterior_lotes"))
    facturacion <- reactive(.factura_modelo(exterior(), facturas_lotes(), lineas()))
    output$fichas_facturacion <- renderUI({
      pedido <- ficha()$pedido
      vista <- input$vista_facturacion %||% "factura"
      req(vista %in% c("factura", "lote"))
      clave <- paste(as.character(charToRaw(enc2utf8(pedido$pedido_id))), collapse = "")
      modelo <- facturacion()
      descarga <- if (requireNamespace("writexl", quietly = TRUE)) {
        racafeForms::racafeButtonDownload(ns("facturacion_excel"), "Excel", size = "xs")
      }
      tagList(
        .factura_fichas(modelo, vista, ns(paste0("facturacion_", clave, "_", vista)), descarga),
        if (!nrow(modelo$facturas)) .nota("Sin facturas de exterior disponibles para este pedido.", "muted"),
        if (vista == "lote" && !any(!is.na(modelo$detalle$lote_clave))) {
          .nota("Sin lotes identificados para esta facturación.", "muted")
        },
        if (nrow(modelo$facturas)) .nota_pie_crm(paste(
          "Los totales corresponden a las facturas válidas al corte.",
          "En la vista por lote, cada ficha muestra únicamente los importes atribuibles.")))
    })
    if (requireNamespace("writexl", quietly = TRUE)) output$facturacion_excel <- downloadHandler(
      filename = function() paste0("pedido-", ficha()$pedido$PdcCod, "-facturacion.xlsx"),
      content = function(path) {
        writexl::write_xlsx(list(Facturas = exterior(), Lotes = facturas_lotes()),
                           path)
      })
    cartera <- reactive({
      hoy <- as.Date(Sys.time(), tz = "America/Bogota")
      corte <- as.Date(input$corte_cartera %||% hoy)
      req(!is.na(corte))
      .cartera_modelo(exterior(), ciclo("cartera_pedidos"), ficha()$pedido, corte)
    })
    resumen_cartera <- reactive(.cartera_resumen(cartera()))
    output$detalle_cartera <- renderUI({
      modelo <- cartera()
      vista <- input$vista_cartera %||% "pedido"
      req(vista %in% c("pedido", "factura"))
      clave <- paste(as.character(charToRaw(enc2utf8(ficha()$pedido$pedido_id))), collapse = "")
      descarga <- if (requireNamespace("writexl", quietly = TRUE)) {
        div(class = "text-right", racafeForms::racafeButtonDownload(ns("cartera_excel"), "Excel", size = "xs"))
      }
      tagList(descarga,
        .nota_pie_crm(c("Los saldos son observaciones históricas. Sus variaciones no identifican pagos ni ajustes.",
          "La fecha del Cuadro de embarques es una referencia operativa.",
          if (any(modelo$facturas$desactualizada)) "Hay facturas con una última observación anterior a la fecha de corte.")),
        if (vista == "factura") .cartera_por_factura(modelo,
          ns(paste("cartera", clave, modelo$corte, sep = "_"))) else .cartera_consolidada(modelo, resumen_cartera()))
    })
    if (requireNamespace("writexl", quietly = TRUE)) output$cartera_excel <- downloadHandler(
      filename = function() paste0("pedido-", ficha()$pedido$PdcCod, "-cartera-", cartera()$corte, ".xlsx"),
      content = function(path) {
        m <- cartera()
        f <- m$facturas
        referencias <- subconjunto(embarques(), c("fecha_pago_registrada", "referencia_pago"),
          c("consecutivo", "factura_referenciada", "referencia_pago", "fecha_pago_registrada"))
        referencias <- referencias[which(is.na(referencias$fecha_pago_registrada) |
          referencias$fecha_pago_registrada <= m$corte), , drop = FALSE]
        mov <- data.frame(Factura = .dp_col(f, "factura"), Fecha = f$emision, Movimiento = rep("Emisión", nrow(f)))
        anula <- mov[which(f$anulada), , drop = FALSE]
        anula$Fecha <- f$anulacion[f$anulada]
        anula$Movimiento <- rep("Anulación de factura", nrow(anula))
        writexl::write_xlsx(list(Resumen = resumen_cartera(), Facturas = f, Observaciones = m$observaciones,
          Saldos_conciliados = m$historial, Movimientos_identificados = rbind(mov, anula),
          Referencias_embarque = referencias,
          Validaciones = f[c("clave", "validacion", "desactualizada")]), path)
      })
    operaciones_logisticas <- reactive({
      d <- embarques()
      if (!nrow(d)) return(list())
      l <- lotes()
      li <- lineas()
      reserva <- trimws(.dp_col(d, "reserva"))
      naviera <- trimws(.dp_col(d, "linea_maritima"))
      falta <- is.na(naviera) | !nzchar(naviera)
      naviera[falta] <- .dp_col(d, "naviera")[falta]
      agrupable <- !is.na(reserva) & nzchar(reserva) & reserva != "0" & !is.na(naviera) & nzchar(naviera)
      clave <- paste0("registro-", seq_len(nrow(d)))
      clave[agrupable] <- paste0("reserva-", .prod_id(toupper(naviera[agrupable]), reserva[agrupable]))
      lapply(split(seq_len(nrow(d)), clave), function(filas) {
        registros <- d[filas, , drop = FALSE]
        vinculos <- lapply(seq_len(nrow(registros)), function(i) {
          registro <- registros[i, , drop = FALSE]
          linea <- li[which(li$PdcLin == registro$PdcLin), , drop = FALSE]
          lotes_registrados <- unlist(strsplit(.dp_col(registro, "lotes_registrados"), "[,;/[:space:]]+"))
          instruccion <- .dp_col(registro, "instruccion_despacho")
          asociados <- l[which(l$PdcLin == registro$PdcLin & l$lote %in% lotes_registrados &
                                l$instruccion_despacho == instruccion & nzchar(instruccion) & instruccion != "0"),
                        , drop = FALSE]
          varios <- sum(d$PdcLin == registro$PdcLin, na.rm = TRUE) > 1L
          data.frame(Línea = registro$PdcLin, Marca = .traza_campo(linea, "MrcNom"),
                     `Nombre comercial` = .traza_campo(linea, "MCNom"),
                     Lote = .traza_campo(asociados, "lote"), Sucursal = .traza_campo(asociados, "sucursal_nombre"),
                     Año = .dp_col(registro, "anio_embarque"), Consecutivo = .dp_col(registro, "consecutivo"),
                     Instrucción = instruccion,
                     `Sacos solicitados` = if (varios || !nrow(linea)) NA_real_ else .traza_peso(linea)[1L] / 70,
                     `Sacos registrados en embarque` = .dp_numero(.dp_col(registro, "sacos_operacion")),
                     Estado = .dp_col(registro, "estado"),
                     Validación = if (!nrow(asociados)) "Sin vínculo verificado con lote" else
                       if (isTRUE(registro$clave_repetida) || any(asociados$clave_repetida %in% TRUE)) "Clave repetida" else
                       if (isTRUE(registro$clave_incompleta) || any(asociados$clave_incompleta %in% TRUE)) {
                         "Clave incompleta"
                       } else "",
                     despacho = if (nrow(asociados) && !isTRUE(registro$clave_repetida) &&
                       !any(asociados$clave_repetida %in% TRUE)) {
                       .traza_fechas(asociados$fecha_despacho)
                     } else "Sin información", check.names = FALSE)
        })
        list(registros = registros, lotes = unique(unlist(strsplit(
               stats::na.omit(.dp_col(registros, "lotes_registrados")), "[,;/[:space:]]+"))), naviera = unique(naviera[filas]), vinculos = do.call(rbind, vinculos),
             lineas = li[li$PdcLin %in% registros$PdcLin, , drop = FALSE])
      })
    })
    output$logistica <- renderUI({
      req(ficha())
      operaciones <- operaciones_logisticas()
      if (!length(operaciones)) return(.nota("Sin registros en el Cuadro de embarques para este pedido.", "muted"))
      prefijo <- paste(as.character(charToRaw(enc2utf8(ficha()$pedido$pedido_id))), collapse = "")
      ficha_logistica <- function(operacion, i) {
        d <- operacion$registros
        li <- operacion$lineas
        v <- operacion$vinculos
        id <- ns(paste0("logistica_", prefijo, "_", i))
        reserva <- .traza_campo(d, "reserva")
        buque <- .traza_campo(d, "buque")
        campo <- function(x) .traza_campo(d, x)
        fecha <- function(x) .traza_fechas(d[[x]])
        despacho <- unique(v$despacho[v$despacho != "Sin información"])
        campos_ruta <- c("ISO2Ori", "PaisOri", "PuertoOri", "ISO2Dtn", "PaisDtn", "PuertoDtn")
        rutas <- li[match(d$PdcLin, li$PdcLin), intersect(campos_ruta, names(li)), drop = FALSE]
        fuentes_ruta <- c(PuertoOri = "puerto_origen", PuertoDtn = "puerto_destino", PaisDtn = "pais_destino")
        for (campo_ruta in names(fuentes_ruta)) {
          valor <- .dp_col(d, fuentes_ruta[[campo_ruta]])
          disponible <- !is.na(valor) & nzchar(trimws(valor))
          rutas[[campo_ruta]] <- replace(.dp_col(rutas, campo_ruta), disponible, valor[disponible])
        }
        rutas <- unique(rutas)
        extremo <- function(ruta, lado) {
          div(class = "crm-pedido-destino", .bandera_pais(.dp_col(ruta, paste0("ISO2", lado))[1L]),
            div(tags$strong(.traza_campo(ruta, paste0("Pais", lado))),
                tags$small(class = "d-block", .traza_campo(ruta, paste0("Puerto", lado)))))
        }
        ids <- c("despacho", "zarpe", "confirmacion", "documentos")
        pasos <- data.frame(id = ids, title = c("Despacho", "Zarpe efectivo", "Confirmación de embarque", "Documentos"),
          description = c(if (length(despacho)) paste(despacho, collapse = " · ") else "Sin información",
                          rep("Sin información", 3L)),
          status = c(if (length(despacho) && all(v$despacho != "Sin información")) "completed" else "pending",
                     rep("pending", 3L)),
          tooltip = c("Fecha de los lotes vinculados por línea, lote e instrucción.",
                      "Pendiente de validar la fuente de zarpe efectivo.",
                      "El número y el envío de confirmación se muestran en la ficha.",
                      "Pendiente de validar la fecha documental del ciclo."))
        pasos$icon <- ifelse(pasos$status == "completed", "✓", "?")
        conexiones <- data.frame(from = head(ids, -1L), to = tail(ids, -1L),
          title = paste("Ciclo", seq_len(3L)), value = rep("Sin información", 3L), color = "secondary")
        stepper <- if (.disponible_api("racafeShiny", "racafeStepper")) {
          args <- list(inputId = paste0(id, "_ciclo"), steps = pasos, selectable = FALSE)
          if ("connections" %in% names(formals(racafeShiny::racafeStepper))) args$connections <- conexiones
          do.call(racafeShiny::racafeStepper, args)
        } else tags$ol(class = "crm-pedido-pasos", lapply(seq_len(nrow(pasos)), function(j) {
          tags$li(title = pasos$tooltip[j], tags$strong(pasos$title[j]), tags$small(pasos$description[j]))
        }))
        atributos <- list(
          list("Agente de carga" = campo("agente_carga"), "Año de embarque" = campo("anio_embarque"),
               "Estado registrado" = campo("estado")),
          list("Mes programado" = indicadores_pedido()$valor[5L],
               "Fecha estimada" = .traza_fechas(li$fecha_estimada), "Fecha del buque" = fecha("fecha_buque"),
               "Embarque registrado" = fecha("fecha_embarque_registrada"), "Cierre en puerto" = fecha("fecha_cierre_puerto")),
          list("Despacho" = pasos$description[1L], "Instrucciones de despacho" = campo("instruccion_despacho"),
               "Zarpe efectivo" = pasos$description[2L], "Envío de confirmación" = fecha("fecha_envio_confirmacion")),
          list("Factura" = campo("factura_referenciada"), "Mensajería" = campo("mensajeria"),
               "Guía" = campo("guia"), "Envío de factura" = fecha("fecha_envio_documentos"),
               "Entrega de factura" = fecha("fecha_entrega_documentos"), "Fecha de pago registrada" = fecha("fecha_pago_registrada"))
        )
        detalle <- v[setdiff(names(v), "despacho")]
        tabla <- .traza_vancouver_completa(detalle)
        navieras <- unique(operacion$naviera[!is.na(operacion$naviera) & nzchar(operacion$naviera)])
        div(class = "crm-pedido-ficha",
          div(class = "text-right", tags$small(paste("Confirmación ·", campo("confirmacion")))),
          lapply(seq_len(nrow(rutas)), function(j) {
            ruta <- rutas[j, , drop = FALSE]
            div(class = "crm-logistica-ruta", extremo(ruta, "Ori"),
              div(class = "crm-logistica-buque", icon("ship"),
                tags$small(if (length(navieras)) paste(navieras, collapse = " · ") else "Naviera no disponible"),
                tags$strong(buque), tags$small(paste("Reserva", reserva))),
              extremo(ruta, "Dtn"))
          }),
          tags$section(class = "crm-pedido-seccion", tags$h6("Ciclo logístico de la operación"), stepper,
            .nota_pie_crm("Los tiempos de cumplimiento requieren validar las fechas efectivas con CicloNegocio.")),
          racafeShiny::racafeDetailColumns(stats::setNames(atributos,
            c("Operación marítima", "Programación", "Ejecución logística", "Fechas documentales")),
            c("ship", "calendar", "truck", "file")),
          tags$section(class = "crm-pedido-seccion", tags$h6("Líneas y lotes vinculados al embarque"),
            tags$small(paste(length(unique(d$PdcLin)), "líneas ·", length(operacion$lotes), "lotes registrados ·",
                             nrow(d), "registros de embarque")), tabla))
      }
      tagList(lapply(seq_along(operaciones), function(i) {
        operacion <- operaciones[[i]]
        contenido <- ficha_logistica(operacion, i)
        if (length(operaciones) == 1L) return(contenido)
        .traza_mercado_colapsable(ns(paste0("reserva_", prefijo, "_", i)),
          paste("Reserva", .traza_campo(operacion$registros, "reserva"), "·", .traza_campo(operacion$registros, "buque")),
          contenido)
      }), .traza_mercado_colapsable(ns(paste0("cuadro_", prefijo)), "Detalle completo del Cuadro de embarques",
        if (requireNamespace("writexl", quietly = TRUE)) {
          div(class = "text-right", racafeForms::racafeButtonDownload(ns("logistica_excel"), "Excel", size = "xs"))
        },
        if (.disponible_api("racafeModulos", "TablaVancouverUI")) {
          racafeModulos::TablaVancouverUI(ns("cuadro_embarques"), descargable = FALSE)
        } else .tabla_ui(ns("cuadro_embarques"))))
    })
    if (requireNamespace("writexl", quietly = TRUE)) output$logistica_excel <- downloadHandler(
      filename = function() paste0("pedido-", ficha()$pedido$PdcCod, "-logistica.xlsx"),
      content = function(path) {
        vinculos <- lapply(operaciones_logisticas(), function(op) {
          cbind(Reserva = .dp_col(op$registros, "reserva"), op$vinculos)
        })
        facturas_documentales <- subconjunto(exterior(), c("fecha_envio_documentos", "fecha_entrega_documentos", "guia"),
          c("prefijo", "factura", "fecha_envio_documentos", "fecha_entrega_documentos", "guia"))
        writexl::write_xlsx(list(Embarques = embarques(), Vínculos = do.call(rbind, vinculos),
          Facturas = facturas_documentales), path)
      })
    output$panel_oferta <- renderUI({
      d <- oferta()
      if (is.null(d)) return(.nota_pie_crm("Sin Offer List disponible a la fecha de creación del pedido."))
      tagList(tags$small(paste("Oferta del", .formato_fecha_crm(d$fecha[1L]))),
              .traza_vancouver_completa(detalle_oferta(), decimales = 0L))
    })
    output$detalle_mercado <- renderUI({
      d <- mercado()
      if (is.null(d)) return(.nota("Sin indicadores registrados para el día de creación.", "muted"))
      .traza_vancouver_completa(d[c("Indicador", "Valor", "Unidad")], decimales = NULL)
    })
    output$tablero_mercado <- renderUI({
      if (!nzchar(input$pedido %||% "") || !input$pedido %in% operativo()$pedidos$pedido_id) {
        return(.nota("Seleccione un pedido para consultar su mercado.", "muted"))
      }
      p <- ficha()$pedido
      clave_ui <- paste(as.character(charToRaw(enc2utf8(p$pedido_id))), collapse = "")
      tiene_plot <- requireNamespace("plotly", quietly = TRUE)
      div(class = "crm-mercado-pedido",
        div(class = "d-flex justify-content-between flex-wrap",
          tags$h5("Mercado al crear el pedido"),
          tags$small(paste(.traza_fechas(p$fecha_creacion), "· Pedido", p$PdcCod))),
        uiOutput(ns("kpis_mercado")), uiOutput(ns("contexto_mercado"), class = "crm-mercado-dimensiones"),
        div(class = "crm-mercado-pedido-grid crm-mercado-pedido-dos",
          racafeForms::racafePanel(title = "Offer List al crear el pedido", padding = "compact",
            uiOutput(ns("panel_oferta"))),
          racafeForms::racafePanel(title = "Comportamiento histórico", padding = "compact",
            racafeForms::racafeFormRow(
              racafeForms::racafeInputSelect(ns("indicador"), "Indicador",
                setNames(.IND_CLAVES_CANON, .IND_NOMBRES_VISIBLES), selected = "TRM", uppercase = FALSE, empty = FALSE),
              racafeForms::racafeInputSelect(ns("ventana"), "Ventana histórica",
                setNames(c("7", "15", "30", "60", "90", "180", "365"), paste(c(7, 15, 30, 60, 90, 180, 365), "días")),
                selected = "30", empty = FALSE), columns = 2L),
            if (tiene_plot) plotly::plotlyOutput(ns("historico"), height = "275px"))),
        .traza_mercado_colapsable(ns(paste0("indicadores_", clave_ui)), "Detalle completo de indicadores de mercado",
          if (requireNamespace("writexl", quietly = TRUE)) {
            div(class = "text-right", racafeForms::racafeButtonDownload(ns("mercado_excel"), "Excel", size = "xs"))
          },
          uiOutput(ns("detalle_mercado")))
      )
    })
    ventana_mercado <- reactive(as.integer(input$ventana %||% "30"))
    estadisticas <- reactive({
      req(identical(input$pestana, "mercado"))
      dias <- ventana_mercado()
      req(dias %in% c(7, 15, 30, 60, 90, 180, 365))
      serie <- historico()
      fecha <- ficha()$pedido$fecha_creacion
      setNames(lapply(.IND_CLAVES_CANON, function(clave) {
        .traza_estadisticas_mercado(serie, fecha, dias, clave)
      }), .IND_CLAVES_CANON)
    })
    indicadores_mercado <- reactive({
      d <- mercado()
      setNames((d$Valor %||% rep(NA_real_, length(.IND_CLAVES_CANON))), .IND_CLAVES_CANON)
    })
    for (clave in names(.traza_mercado_principales)) local({
      k <- clave
      if (.disponible_api("racafeModulos", "cajaValor_ui") && .disponible_api("racafeModulos", "cajaValor_server")) {
        racafeModulos::cajaValor_server(paste0("caja_mercado_", k),
          reactive(.traza_moneda_indicador(indicadores_mercado()[k], k)), formato = NULL,
          formatear = function(valor) tags$span(valor))
      }
    })
    output$kpis_mercado <- renderUI({
      valores <- indicadores_mercado()
      div(class = "crm-mercado-pedido-grid crm-mercado-pedido-kpis",
        lapply(names(.traza_mercado_principales), function(k) {
          .traza_caja(paste0("caja_mercado_", k), ns, .traza_mercado_principales[[k]], "chart-line",
                      .traza_moneda_indicador(valores[k], k), .IND_UNIDADES[[k]])
        }))
    })
    output$contexto_mercado <- renderUI({
      d <- mercado()
      valores <- setNames(d$Valor %||% numeric(), if (is.null(d)) character() else .IND_CLAVES_CANON)
      valor <- function(k) valores[k]
      grupos <- list("Mercado internacional" = c("TRM", "PrecioNY", "PrecioBolsa", "Diferencial"),
        "Mercado nacional" = c("PrecioCarga", "PrecioFNC", "UGCRacafe", "UGCFNC"),
        "Consumos y coproductos" = setdiff(.IND_CLAVES_CANON, names(.traza_mercado_principales)))
      grupos[[3L]] <- setdiff(grupos[[3L]], c("PrecioBolsa", "PrecioFNC"))
      tagList(
        racafeShiny::racafeDetailColumns(lapply(grupos, function(claves) {
          stats::setNames(lapply(claves, function(k) .traza_moneda_indicador(valor(k), k)),
                          .IND_NOMBRES_VISIBLES[claves])
        }), c("globe", "flag", "coffee")),
        .nota_pie_crm(if (is.null(d)) "Sin registro de mercado para el día de creación." else {
          "Valores históricos del día de creación. La hora exacta de cada cotización no está disponible."
        }))
    })
    if (requireNamespace("plotly", quietly = TRUE)) output$historico <- plotly::renderPlotly({
      k <- input$indicador %||% "TRM"
      e <- estadisticas()[[k]]
      req(!is.null(e))
      d <- historico()
      fecha <- ficha()$pedido$fecha_creacion
      dias <- ventana_mercado()
      desde <- fecha - dias
      hasta <- fecha + dias
      resumen_hover <- paste0("<br><b>Valor al crear</b> ", .traza_moneda_indicador(e$actual, k),
        "<br>Media previa ", .traza_moneda_indicador(e$promedio, k),
        "<br>Mínimo previo ", .traza_moneda_indicador(e$rango[1L], k),
        "<br>Máximo previo ", .traza_moneda_indicador(e$rango[5L], k),
        "<br>Percentil ", .traza_mercado_porcentaje(e$percentil),
        "<br>Variación previa ", .traza_mercado_porcentaje(e$diferencia), "<extra></extra>")
      filas <- which(d$FechaActualizacion >= desde & d$FechaActualizacion <= hasta & is.finite(d[[k]]))
      validate(need(length(filas), "Sin observaciones históricas verificables en esta ventana."))
      p <- plotly::plot_ly(x = d$FechaActualizacion[filas], y = d[[k]][filas], type = "scatter",
                           mode = if (length(filas) > 1L) "lines" else "markers",
                           line = list(color = "#25658A"),
                           text = vapply(d[[k]][filas], .traza_moneda_indicador, character(1), clave = k),
                           hovertemplate = paste0("%{x|%d/%m/%Y}<br><b>", .IND_NOMBRES_VISIBLES[[k]],
                                                  "</b> %{text}", resumen_hover))
      if (is.finite(e$actual)) p <- plotly::add_markers(p, x = fecha, y = e$actual, inherit = FALSE,
        marker = list(color = "#DA291C", size = 8), name = "Valor al crear", showlegend = FALSE,
        hovertemplate = paste0("%{x|%d/%m/%Y}", resumen_hover))
      zonas <- list(list(type = "line", x0 = fecha, x1 = fecha, y0 = 0, y1 = 1,
                         xref = "x", yref = "paper", line = list(color = "#DA291C", dash = "dot")))
      if (hasta > fecha) zonas <- c(zonas, list(list(type = "rect", x0 = fecha, x1 = hasta, y0 = 0, y1 = 1,
        xref = "x", yref = "paper", layer = "below", fillcolor = "#F4F6F8", line = list(width = 0))))
      if (is.finite(e$promedio)) zonas <- c(zonas, list(list(
        type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = e$promedio, y1 = e$promedio,
        line = list(dash = "dash", color = "#64748B"))))
      if (is.finite(e$rango[2L])) zonas <- c(zonas, list(list(
        type = "rect", xref = "paper", x0 = 0, x1 = 1, y0 = e$rango[2L], y1 = e$rango[4L],
        layer = "below", fillcolor = "rgba(100,116,139,.16)", line = list(width = 0))))
      tema <- if (.disponible_api("racafeGraph", "tema_racafe_plotly")) racafeGraph::tema_racafe_plotly() else list()
      opciones <- list(shapes = zonas, xaxis = .traza_eje_mercado(desde, hasta),
                       showlegend = FALSE,
                       yaxis = list(title = .IND_UNIDADES[[k]]), margin = list(l = 50, r = 8, t = 10, b = 42))
      p <- do.call(plotly::layout, c(list(p = p), utils::modifyList(tema, opciones)))
      plotly::config(p, displayModeBar = FALSE)
    })
    if (requireNamespace("writexl", quietly = TRUE)) output$mercado_excel <- downloadHandler(
      filename = function() paste0("pedido-", ficha()$pedido$PdcCod, "-mercado.xlsx"),
      content = function(path) writexl::write_xlsx(mercado() %||% data.frame(), path = path))
  })
}
