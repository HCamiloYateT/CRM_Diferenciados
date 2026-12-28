# Trazabilidad por compañía y pedido ----

.traza_nombres_eventos <- c(creacion = "Creación del pedido", cierre_comercial = "Cierre comercial registrado",
  embarque_programado = "Embarque programado", fecha_estimada_linea = "Fecha estimada de embarque",
  asignacion = "Asignación de lote", produccion = "Producción", despacho = "Despacho",
  fecha_cierre_puerto = "Cierre en puerto (referencia)", fecha_buque = "Fecha del buque (referencia)",
  embarque_registrado = "Embarque registrado", envio_confirmacion = "Envío de confirmación",
  zarpe_efectivo = "Zarpe efectivo", fecha_bl = "Fecha del BL",
  envio_documentos = "Envío de documentos", entrega_documentos = "Entrega de documentos",
  facturacion = "Emisión de factura", pago_registrado = "Fecha de pago en Cuadro de embarques (referencia)",
  periodo_pyg = "Corte del PyG (referencia)", referencia_factura_pyg = "Referencia de factura en PyG")

.traza_mes_bolsa <- function(x) {
  codigos <- c("F", "G", "H", "J", "K", "M", "N", "Q", "U", "V", "X", "Z")
  meses <- c("Enero", "Febrero", "Marzo", "Abril", "Mayo", "Junio",
             "Julio", "Agosto", "Septiembre", "Octubre", "Noviembre", "Diciembre")
  x <- toupper(trimws(as.character(x)))
  i <- match(x, codigos)
  if (is.na(i)) i <- match(suppressWarnings(as.numeric(x)), seq_along(codigos))
  if (!is.na(i)) paste(meses[i], codigos[i], paste0("Q", ceiling(i / 3)), sep = " · ")
}

.traza_vancouver_completa <- function(d, decimales = 2L) {
  if (!nrow(d)) return(.nota("Sin registros disponibles.", "muted"))
  if (.disponible_api("racafeShiny", "racafeTableVancouver")) {
    fechas <- vapply(d, inherits, logical(1), what = "Date")
    d[fechas] <- lapply(d[fechas], .formato_fecha_crm)
    etiquetas <- stats::setNames(.etiqueta_columna(names(d)), names(d))
    tabla <- racafeShiny::racafeTableVancouver(d, header_color = "#6B7280", decimals = decimales,
                                               labels = etiquetas, total_rows = FALSE, total_columns = FALSE)
    return(gt::sub_missing(tabla, missing_text = "—"))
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

# Interfaz de la consulta de pedido: selector, ficha y pestañas del ciclo.
.TrazabilidadUI <- function(id) {
  ns <- NS(id)
  div(class = "crm-pedido-detalle",
      div(class = "crm-pedido-selector",
          title = "Busca por número de pedido, referencia del cliente, código de cliente o razón social.",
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
        list(tabPanel("Cartera y pagos", value = "cartera", uiOutput(ns("detalle_cartera")))),
        list(tabPanel("Cierre financiero", value = "cierre", uiOutput(ns("margen_total"))),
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

.traza_caja <- function(id, ns, etiqueta, simbolo, valor, detalle = NULL, pie = NULL) {
  if (.disponible_api("racafeModulos", "cajaValor_ui") && .disponible_api("racafeModulos", "cajaValor_server")) {
    return(div(class = "crm-pedido-caja", racafeModulos::cajaValor_ui(ns(id), texto = etiqueta,
      icono = simbolo, detalle = detalle, compact = TRUE, mostrar_boton = FALSE,
      footer = pie, footer_position = if (is.null(pie)) "inside" else "outside")))
  }
  shiny::tagAppendAttributes(
    racafeForms::racafeMetric(valor, etiqueta, detail = paste(c(detalle, pie), collapse = " · "),
                              icon = simbolo, padding = "compact"),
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
  "Características del producto" = c(procod = "Código de producto", LinProNom = "Producto de origen",
                                     MrcNom = "Marca", MCNom = "Nombre comercial",
                                     producto_homologado = "Producto", preparacion = "Preparación", calidad = "Calidad",
                                     certificaciones = "Certificaciones"),
  "Cantidades y presentación" = c(cantidad = "Cantidad registrada", unidad_presentacion = "Unidad original",
                                  factor_kg = "Peso unitario (kg)", kg = "Peso neto (kg)", sacos_70 = "Sacos de 70 kg",
                                  participacion = "Participación"),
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

# Tarjetas de composición del pedido por línea de embarque.
.traza_tarjetas_lineas <- function(composicion, id, descarga = NULL) {
  d <- composicion$datos
  if (!nrow(d)) return(.nota("El pedido no tiene líneas visibles.", "muted"))
  d$procod <- .prod_codigo(d)
  visibles <- intersect(unlist(lapply(.traza_atributos_linea, names)), names(d))
  particulares <- vapply(d[visibles], function(x) length(unique(x)) > 1L, logical(1))
  visibles <- setdiff(union(c("procod", "LinProNom", "preparacion", "calidad", "cantidad",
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

# Resume por sucursal y lote las cantidades de cada etapa y los días de ciclo.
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

# Servidor de la consulta de pedido: ficha, avance, conciliación y pestañas del ciclo.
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
      historico <- publicaciones()$operacional$tablas$raw_pedidos
      origen <- match("EXPPEDID", historico$fuente)
      if (!is.na(origen)) {
        raw <- historico$datos[[origen]]
        fila <- which(raw$CiaCod == pedido$CiaCod & raw$PdcCod == pedido$PdcCod)
        campos <- c("PdcPrePes", "PdcSig", "PdcPtos", "PdcLotNyc", "PcLotNyc", "PdcBasMes")
        if (length(fila) == 1L) for (campo in intersect(campos, names(raw))) {
          if (is.na(.dp_col(pedido, campo))) pedido[[campo]] <- raw[[campo]][fila]
        }
      }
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
      d$procod <- .prod_codigo(d)
      nombres <- c(PdcLin = "Línea",
        preparacion = "Preparación", producto_homologado = "Producto", procod = "Código de producto",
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

    tablas <- list(cuadro_embarques = embarques)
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
      exterior_valido <- f[which(toupper(trimws(f$estado)) == "C" & !f$anulada_al_corte %in% TRUE &
                                   !is.na(f$fecha_factura)), ,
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
        l$fecha_produccion, l$fecha_despacho, c(f$fecha_factura, ciclo("facturas_nacionales_lotes")$fecha_factura),
        NULL)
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
      margen <- if (is.finite(financiera())) paste(.formato_moneda_crm(financiera()), "$COP")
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
      moneda_negociacion <- .dp_numero(as.character(.dp_col(p, "PdcPrePes")))
      signo <- trimws(.dp_col(p, "PdcSig"))
      puntos <- .dp_numero(as.character(.dp_col(p, "PdcPtos")))
      diferencial <- if (signo %in% c("+", "-") && is.finite(puntos)) {
        paste0(signo, .formato_cantidad(abs(puntos)))
      } else if (is.finite(.dp_numero(as.character(.dp_col(p, "diferencial_venta"))))) {
        numero <- .dp_numero(as.character(.dp_col(p, "diferencial_venta")))
        paste0(if (numero > 0) "+", .formato_cantidad(numero))
      }
      posiciones <- .dp_col(p, "PcLotNyc")
      if (is.na(posiciones) || !nzchar(trimws(posiciones))) posiciones <- .dp_col(p, "PdcLotNyc")
      d$procod <- .prod_codigo(d)
      bloques <- list(
        "Gestión comercial" = list("Asesor" = .traza_campo(p, "Asesor"),
                                   "Creado por" = .traza_campo(p, "UsuarioCreacion"),
          "Segmento" = .traza_campo(cliente, "Segmento"),
          "Creación" = .traza_fechas(p$fecha_creacion),
          "Cierre comercial" = if (cierre_con_margen()) "Cerrado · Margen registrado" else "Sin margen registrado"),
        "Producto" = list("Código de producto" = .traza_campo(d, "procod", por_linea = TRUE),
                          "Marcas" = .traza_campo(d, "MrcNom", por_linea = TRUE),
                          "Nombres comerciales" = .traza_campo(d, "MCNom", por_linea = TRUE),
                          "Origen" = .traza_campo(d, "PaisOri"),
                          "Unidades originales" = .traza_campo(d, "unidad_presentacion")),
        "Logística y embarque" = list("Puerto de origen" = .traza_campo(d, "PuertoOri"),
          "Fecha estimada" = .traza_fechas(d$fecha_estimada), "Fecha del buque" = .traza_fechas(e$fecha_buque),
          "Zarpe efectivo" = .traza_fechas(e$fecha_zarpe_efectivo), "Naviera" = .traza_campo(e, "naviera"),
          "Reserva" = .traza_campo(e, "reserva")),
        "Trilladora" = list("Sucursal" = .traza_campo(l, "sucursal_nombre"),
                            "Producción" = .traza_fechas(l$fecha_produccion),
                            "Despacho" = .traza_fechas(l$fecha_despacho)),
        "Condiciones financieras" = list("Forma de pago" = .traza_campo(p, "ForPagNom"),
          "Moneda de negociación" = if (is.finite(moneda_negociacion)) {
            if (moneda_negociacion == 0) "USD" else "COP"
          },
          "Diferencial" = diferencial, "Posiciones de bolsa" = posiciones,
          "Mes de bolsa" = .traza_mes_bolsa(.dp_col(p, "PdcBasMes")),
          "Facturación" = pasos()$description[6L], "Margen en PyG" = margen,
          "MCFF" = if (is.finite(mcff())) paste(.formato_cantidad(round(mcff(), 2)), "US¢/lb"),
          "Año de cierre referenciado" = .traza_campo(ciclo("cierres_financieros_ref"), "anio_cierre"))
      )
      panel <- racafeForms::racafePanel(padding = "compact",
        div(class = "crm-pedido-identidad",
            div(class = "crm-pedido-cliente", tags$span(class = "crm-pedido-icono", icon("ship")),
                div(tags$span(class = "crm-pedido-numero", paste("Pedido", numero)),
                    tags$div(class = "crm-pedido-nombre", nombre),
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
    indicadores_cierre <- reactive({
      m <- cierre_financiero()
      ratio <- .cierre_ratio(m[["reportado"]], m[["ingresos"]])
      usd <- .cierre_modelo(pyg(), "USD")[["reportado"]]
      tasa <- .cierre_tasa(pyg())
      data.frame(etiqueta = c("Ingresos netos", "Costos y gastos", "MNFCC", "MCFF", "Tasa financiera"),
        icono = c("coins", "receipt", "chart-line", "scale-balanced", "money-bill-transfer"),
        valor = c(.cierre_formato(m[["ingresos"]], "currency", 0L), .cierre_formato(m[["costos"]], "currency", 0L),
                  .cierre_formato(m[["reportado"]], "currency", 0L), .cierre_formato(mcff()), .cierre_formato(tasa)),
        detalle = c("$COP", "$COP",
          paste(c("$COP", if (is.finite(usd)) paste(.cierre_formato(usd), "USD"),
            if (is.finite(ratio)) paste(.cierre_formato(ratio, "percent"), "de ingresos netos")), collapse = " · "),
          "US¢/lb · MNFCC unitario", "$COP/USD · Tasa de factura ponderada por peso"))
    })
    if (.disponible_api("racafeModulos", "cajaValor_ui") && .disponible_api("racafeModulos", "cajaValor_server")) {
      for (i in seq_len(5L)) local({
        fila <- i
        racafeModulos::cajaValor_server(paste0("valor_cierre_", fila), reactive(indicadores_cierre()$valor[fila]),
                                        formato = NULL, formatear = function(valor) tags$span(valor))
      })
    }
    output$margen_total <- renderUI({
      d <- pyg()
      if (!nrow(d)) {
        fuente <- .tabla_fuente(publicaciones(), "margenes")
        return(.nota_pie_crm(if (is.null(fuente)) "El corte actual no incluye el PyG por lote." else
          "El PyG publicado no contiene lotes vinculados a este pedido."))
      }
      m <- cierre_financiero()
      indicadores <- indicadores_cierre()
      procedencia <- publicaciones()$operacional$manifiesto$procedencia
      origen <- unname(procedencia$fuentes["PYG"])
      graficas <- requireNamespace("plotly", quietly = TRUE)
      clave <- paste(as.character(charToRaw(enc2utf8(ficha()$pedido$pedido_id))), collapse = "")
      tagList(
        div(class = "d-flex justify-content-between flex-wrap align-items-center",
            tags$h5("Rentabilidad y cierre financiero"),
            tags$small(paste(c(if (length(origen) && !is.na(origen)) paste("Fuente", origen),
              if (inherits(procedencia$corte, "Date")) paste("Corte", .formato_fecha_crm(procedencia$corte))),
                             collapse = " · "))),
        div(class = "crm-pedido-kpis", lapply(seq_len(nrow(indicadores)), function(i) {
          .traza_caja(paste0("valor_cierre_", i), ns, indicadores$etiqueta[i], indicadores$icono[i],
                      indicadores$valor[i], indicadores$detalle[i])
        })),
        fluidRow(
          column(9L, class = "mt-3 mb-3", tags$h6("Construcción del margen financiero"),
                 if (graficas) plotly::plotlyOutput(ns("cascada_cierre"), width = "100%", height = "350px")),
          column(3L, class = "mt-3 mb-3", tags$h6("Estado de resultados del pedido"),
                 div(class = "table-responsive", .cierre_tabla_estado(m)))),
        .cierre_lotes(d, lotes(), ns(paste0("rentabilidad_", clave)), if (requireNamespace("writexl", quietly = TRUE)) {
          racafeForms::racafeButtonDownload(ns("cierre_excel"), "Excel", size = "xs")
        }))
    })
    if (requireNamespace("plotly", quietly = TRUE)) {
      output$cascada_cierre <- plotly::renderPlotly({
        p <- .cierre_cascada(cierre_financiero(), "COP")
        validate(need(!is.null(p), "El PyG del corte no contiene las partidas completas de la cascada."))
        p
      })
    }
    if (requireNamespace("writexl", quietly = TRUE)) output$cierre_excel <- downloadHandler(
      filename = function() paste0("pedido-", ficha()$pedido$PdcCod, "-cierre-financiero.xlsx"),
      content = function(path) writexl::write_xlsx(list(
        Estado_resultados = .cierre_estado(cierre_financiero()), PyG_por_lote = pyg(),
        Referencias_cierre = .traza_columnas(ciclo("cierres_financieros_ref"),
          c("prefijo", "factura", "sucursal", "lote", "numero_cierre", "anio_cierre"))), path))
    output$cronologia <- renderUI({
      pedido <- ficha()$pedido
      d <- ciclo("ciclo_pedido_eventos")
      # Completa cortes anteriores con las mismas fuentes, ya limitadas al pedido y sus líneas.
      fuentes <- list(pedidos = pedido, lineas_pedido = lineas(), lotes = lotes(), embarques = embarques(),
                      facturas_exterior = exterior(), facturas_nacionales_lotes = ciclo("facturas_nacionales_lotes"),
                      margenes = pyg())
      campos <- c("fecha", "etapa", "PdcLin")
      publicados <- if (all(campos %in% names(d))) d[campos] else NULL
      disponibles <- .dp_eventos_ciclo(fuentes)
      if (all(campos %in% names(disponibles))) publicados <- rbind(publicados, disponibles[campos])
      d <- unique(publicados)
      d <- d[which(d$etapa %in% names(.traza_nombres_eventos) & !is.na(d$fecha)), , drop = FALSE]
      if (!is.na(pedido$fecha_creacion)) d <- d[which(d$fecha >= pedido$fecha_creacion), , drop = FALSE]
      grupos <- list("Creación" = "creacion", "Programación" = c("embarque_programado", "fecha_estimada_linea"),
        "Asignación de lotes" = "asignacion", "Producción" = "produccion", "Despacho" = "despacho",
        "Fecha en puerto" = "fecha_cierre_puerto", "Zarpe" = c("zarpe_efectivo", "embarque_registrado", "fecha_buque"),
        "Fecha del BL" = "fecha_bl", "Confirmación de embarque" = "envio_confirmacion",
        "Documentos" = c("envio_documentos", "entrega_documentos"), "Emisión de factura" = "facturacion",
        "Pago" = "pago_registrado", "Margen" = c("cierre_comercial", "periodo_pyg", "referencia_factura_pyg"))
      items <- lapply(seq_along(grupos), function(i) {
        filas <- d[which(d$etapa %in% grupos[[i]]), , drop = FALSE]
        filas <- filas[order(filas$fecha, filas$etapa, filas$PdcLin), , drop = FALSE]
        tabla <- data.frame(Fecha = .formato_fecha_crm(.dp_fecha(as.character(filas$fecha))),
                            Evento = unname(.traza_nombres_eventos[filas$etapa]), Línea = as.character(filas$PdcLin))
        racafeShiny::racafeCollapsibleListItem(paste0("evento_", i), names(grupos)[i],
          .traza_vancouver_completa(tabla), marker = i,
          subtitle = if (nrow(tabla)) .traza_fechas(filas$fecha) else "Sin registros")
      })
      clave <- paste(as.character(charToRaw(enc2utf8(pedido$pedido_id))), collapse = "")
      racafeShiny::racafeItemList(ns(paste0("ciclo_", clave)), items, "Cronología del pedido")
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
          list("Fecha" = .traza_fechas(filas$fecha_produccion),
               "Cantidad original" = .traza_campo(filas, "sacos_produccion"),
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
        .nota_pie_crm(paste("El peso registrado en despacho corresponde al registro del lote.",
                            "Puede diferir de los sacos atribuidos al pedido.")))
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
      publicado <- publicaciones()$operacional$manifiesto$procedencia$corte
      corte <- .dp_fecha(as.character(publicado %||% hoy))
      if (length(corte) != 1L || is.na(corte)) corte <- hoy
      .cartera_modelo(exterior(), ciclo("cartera_pedidos"), ficha()$pedido, corte)
    })
    resumen_cartera <- reactive(.cartera_resumen(cartera()))
    indicadores_cartera <- reactive(.cartera_metricas(resumen_cartera()))
    if (.disponible_api("racafeModulos", "cajaValor_ui") && .disponible_api("racafeModulos", "cajaValor_server")) {
      cajas_registradas <- character()
      observe({
        indicadores <- do.call(rbind, indicadores_cartera())
        nuevas <- setdiff(indicadores$id, cajas_registradas)
        for (id in nuevas) local({
          caja <- id
          racafeModulos::cajaValor_server(caja, reactive({
            datos <- do.call(rbind, indicadores_cartera())
            indice <- match(caja, datos$id)
            if (is.na(indice)) "—" else datos$valor[indice]
          }), formato = NULL, formatear = function(valor) tags$span(valor))
        })
        cajas_registradas <<- union(cajas_registradas, nuevas)
      })
    }
    output$detalle_cartera <- renderUI({
      modelo <- cartera()
      descarga <- if (requireNamespace("writexl", quietly = TRUE)) {
        div(class = "text-right", racafeForms::racafeButtonDownload(ns("cartera_excel"), "Excel", size = "xs"))
      }
      tagList(descarga, .cartera_vista(modelo, indicadores_cartera(), ns),
        .nota_pie_crm(c("Los saldos son observaciones históricas. Sus variaciones no identifican pagos ni ajustes.",
                        "La fecha del Cuadro de embarques es una referencia operativa.",
                        "Cuando no hay pagos confirmados, se muestran como cero.",
                        if (any(modelo$facturas$desactualizada)) {
                          "Hay facturas con una última observación anterior al corte disponible."
                        })))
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
                       if (isTRUE(registro$clave_repetida) || any(asociados$clave_repetida %in% TRUE))
                         "Clave repetida" else
                       if (isTRUE(registro$clave_incompleta) || any(asociados$clave_incompleta %in% TRUE)) {
                         "Clave incompleta"
                       } else "",
                     despacho = if (nrow(asociados) && !isTRUE(registro$clave_repetida) &&
                       !any(asociados$clave_repetida %in% TRUE)) {
                       .traza_fechas(asociados$fecha_despacho)
                     } else "Sin información", check.names = FALSE)
        })
        list(registros = registros, lotes = unique(unlist(strsplit(
               stats::na.omit(.dp_col(registros, "lotes_registrados")), "[,;/[:space:]]+"))),
             naviera = unique(naviera[filas]), vinculos = do.call(rbind, vinculos),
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
        zarpe <- fecha("fecha_zarpe_efectivo")
        embarque <- fecha("fecha_embarque_registrada")
        confirmacion <- fecha("fecha_envio_confirmacion")
        envio <- fecha("fecha_envio_documentos")
        entrega <- fecha("fecha_entrega_documentos")
        sin_fecha <- "Sin información"
        documentos <- c(if (envio != sin_fecha) paste("Envío", envio, sep = " · "),
                        if (entrega != sin_fecha) paste("Entrega", entrega, sep = " · "))
        pasos <- data.frame(id = ids, title = c("Despacho", "Zarpe efectivo", "Confirmación de embarque", "Documentos"),
          description = c(if (length(despacho)) paste(despacho, collapse = " · ") else sin_fecha,
                          if (zarpe != sin_fecha) zarpe else
                            if (embarque != sin_fecha) paste("Embarque registrado ·", embarque) else sin_fecha,
                          confirmacion, if (length(documentos)) paste(documentos, collapse = " | ") else sin_fecha),
          status = ifelse(c(length(despacho) && all(v$despacho != sin_fecha), zarpe != sin_fecha,
                            confirmacion != sin_fecha, length(documentos) > 0L), "completed", "pending"),
          tooltip = c("Fecha de los lotes vinculados por línea, lote e instrucción.",
                      "El embarque registrado es una referencia del Cuadro de embarques.",
                      "Fecha de envío de la confirmación en el Cuadro de embarques.",
                      "Fechas de envío y entrega en el Cuadro de embarques."))
        pasos$icon <- ifelse(pasos$status == "completed", "✓", "?")
        stepper <- if (.disponible_api("racafeShiny", "racafeStepper")) {
          racafeShiny::racafeStepper(paste0(id, "_ciclo"), steps = pasos, selectable = FALSE)
        } else tags$ol(class = "crm-pedido-pasos", lapply(seq_len(nrow(pasos)), function(j) {
          tags$li(title = pasos$tooltip[j], tags$strong(pasos$title[j]), tags$small(pasos$description[j]))
        }))
        atributos <- list(
          list("Agente de carga" = campo("agente_carga"), "Año de embarque" = campo("anio_embarque"),
               "Estado registrado" = campo("estado")),
          list("Mes programado" = indicadores_pedido()$valor[5L],
               "Fecha estimada" = .traza_fechas(li$fecha_estimada), "Fecha del buque" = fecha("fecha_buque"),
               "Embarque registrado" = fecha("fecha_embarque_registrada"),
               "Cierre en puerto" = fecha("fecha_cierre_puerto")),
          list("Despacho" = pasos$description[1L], "Instrucciones de despacho" = campo("instruccion_despacho"),
               "Zarpe efectivo" = zarpe, "Fecha del BL" = fecha("fecha_bl"),
               "Envío de confirmación" = fecha("fecha_envio_confirmacion")),
          list("Factura" = campo("factura_referenciada"), "Mensajería" = campo("mensajeria"),
               "Guía" = campo("guia"), "Envío de factura" = fecha("fecha_envio_documentos"),
               "Entrega de factura" = fecha("fecha_entrega_documentos"),
               "Fecha de pago registrada" = fecha("fecha_pago_registrada"))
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
            tags$section(class = "crm-pedido-seccion", tags$h6("Ciclo logístico de la operación"), stepper),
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
        .traza_mercado_colapsable(ns(paste0("reserva_", prefijo, "_", i)),
                                  paste("Reserva", .traza_campo(operacion$registros, "reserva"), "·",
                                        .traza_campo(operacion$registros, "buque")),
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
        facturas_documentales <- subconjunto(exterior(),
                                             c("fecha_envio_documentos", "fecha_entrega_documentos", "guia"),
          c("prefijo", "factura", "fecha_envio_documentos", "fecha_entrega_documentos", "guia"))
        writexl::write_xlsx(list(Embarques = embarques(), Vínculos = do.call(rbind, vinculos),
                                 Facturas = facturas_documentales), path)
      })
    output$panel_oferta <- renderUI({
      d <- oferta()
      if (is.null(d)) return(.nota_pie_crm("Sin Offer List disponible a la fecha de creación del pedido."))
      .traza_vancouver_completa(detalle_oferta(), decimales = 0L)
    })
    output$detalle_mercado <- renderUI({
      d <- mercado()
      if (is.null(d)) return(.nota("Sin indicadores registrados para el día de creación.", "muted"))
      d$Valor <- vapply(seq_len(nrow(d)), function(i) {
        valor <- d$Valor[i]
        clave <- .IND_CLAVES_CANON[i]
        if (!is.finite(valor)) return("")
        simbolo <- if (startsWith(d$Unidad[i], "¢")) "¢" else "$"
        racafeShiny::racafeDetailValue(valor, "currency", digits = .IND_DECIMALES[[clave]], symbol = simbolo)
      }, character(1))
      .IndicadoresSinMayusculas(.traza_vancouver_completa(d[c("Indicador", "Valor", "Unidad")], decimales = NULL))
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
