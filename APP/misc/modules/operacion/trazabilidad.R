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
  div(class = "crm-pedido-detalle",
    div(class = "crm-pedido-selector", title = "Busca por número de pedido, referencia del cliente, código de cliente o razón social.",
        .selector_clientes(ns("pedido"), "Pedido", placeholder = "Buscar por pedido o cliente")),
    uiOutput(ns("ficha")),
    do.call(bs4Dash::tabsetPanel, c(list(id = ns("pestana")), list(
      tabPanel("Líneas de embarque", value = "lineas", div(class = "crm-lineas",
        shiny::tagAppendChildren(uiOutput(ns("composicion_lineas")),
          if (.disponible_api("racafeShiny", "racafePreloader")) {
            racafeShiny::racafePreloader("calculando", "Preparando composición…", show_logo = FALSE)$html
          }))),
      tabPanel("Mercado al crear el pedido", value = "mercado", shiny::tagAppendChildren(
        uiOutput(ns("tablero_mercado")), if (.disponible_api("racafeShiny", "racafePreloader")) {
          racafeShiny::racafePreloader("consultar", "Consultando histórico de mercado…", show_logo = FALSE)$html
        }))),
      lapply(names(.traza_etapas), function(clave) {
        etapa <- .traza_etapas[[clave]]
        tabPanel(etapa$titulo, value = clave, if (clave == "cierre") uiOutput(ns("margen_total")), lapply(names(etapa$tablas), function(tabla) {
          tagList(if (length(etapa$tablas) > 1L) tags$h6(etapa$tablas[[tabla]]), .traza_tabla_ui(ns(tabla)))
        }), if (!is.null(etapa$nota)) .nota_pie_crm(etapa$nota))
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
  "Características del producto" = c(LinProCod = "Código de producto", LinProNom = "Producto de origen",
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

.traza_tarjetas_lineas <- function(composicion, ids, ns, colapsable) {
  d <- composicion$datos
  if (!nrow(d)) return(.nota("El pedido no tiene líneas visibles.", "muted"))
  colores <- rep_len(c("#DA291C", "#64748B", "#9E2527", "#38485C", "#8D5354", "#56646B"), nrow(d))
  etiquetas <- unlist(.traza_atributos_linea, use.names = FALSE)
  names(etiquetas) <- unlist(lapply(.traza_atributos_linea, names), use.names = FALSE)
  visibles <- setdiff(intersect(names(etiquetas), names(d)),
    c("LinProNom", "MrcNom", "MCNom", "kg", "sacos_70", "participacion"))
  particulares <- vapply(d[visibles], function(x) length(unique(x)) > 1L, logical(1))
  visibles <- union(c("LinProCod", "preparacion", "calidad", "cantidad", "unidad_presentacion", "factor_kg"),
                    visibles[particulares])
  detalle <- function(i) {
    fila <- d[i, , drop = FALSE]
    campos <- visibles[vapply(visibles, function(campo) {
      valor <- fila[[campo]]
      if (campo == "cantidad" && isTRUE(all.equal(valor, fila$sacos_70))) return(FALSE)
      campo == "preparacion" || (length(valor) && !is.na(valor) && nzchar(trimws(as.character(valor))))
    }, logical(1))]
    div(class = "crm-lineas-cuerpo", lapply(campos, function(campo) {
      valor <- .traza_formato_linea(fila[[campo]], campo)
      racafeForms::racafeInfoItem(etiquetas[[campo]], if (valor == "—") "No disponible" else valor)
    }))
  }
  cuantificar <- function(sacos, kilos, porcentaje, barra = FALSE) {
    tagList(
      div(tags$strong(.traza_formato_linea(sacos, "sacos_70")), tags$small("Sacos")),
      div(tags$strong(.traza_formato_linea(kilos, "kg")), tags$small("kg netos")),
      div(tags$strong(.traza_formato_linea(porcentaje, "participacion")),
          if (barra && is.finite(porcentaje)) tags$progress(max = 1, value = porcentaje, title = "Participación")))
  }
  segmentos <- which(is.finite(d$participacion) & d$participacion > 0)
  tagList(
    div(class = "crm-lineas-toolbar",
        div(tags$h5("Composición del pedido"), tags$small(paste(nrow(d), "líneas de embarque"))),
        div(class = "crm-lineas-resumen",
            tags$strong(paste(.traza_formato_linea(composicion$sacos, "sacos_70"), "sacos")),
            tags$small(paste(.traza_formato_linea(composicion$kg, "kg"), "kg netos")))),
    if (length(segmentos)) div(class = "crm-lineas-barra", lapply(segmentos, function(i) {
      porcentaje <- .traza_formato_linea(d$participacion[i], "participacion")
      fila <- d[i, , drop = FALSE]
      ayuda <- paste("Línea", d$PdcLin[i], "·", .traza_campo(fila, "MrcNom"), "·",
        .traza_campo(fila, "MCNom"), "·", .traza_formato_linea(d$sacos_70[i], "sacos_70"), "sacos de 70 kg ·",
        .traza_formato_linea(d$kg[i], "kg"), "kg ·", porcentaje)
      tags$button(type = "button", class = "crm-lineas-segmento", title = ayuda, `aria-label` = ayuda,
        `aria-controls` = ns(ids[i]), `aria-expanded` = "false", `data-racafe-colapsable` = ns(ids[i]),
        `data-racafe-peso` = d$participacion[i], `data-racafe-color` = colores[i],
        if (d$participacion[i] >= 0.08) porcentaje)
    })) else .nota_pie_crm("Participación sin información para este pedido."),
    tags$ul(class = "crm-lineas-leyenda", lapply(seq_len(nrow(d)), function(i) {
      tags$li(tags$span(class = "crm-lineas-muestra", `data-racafe-color` = colores[i]),
              .traza_campo(d[i, , drop = FALSE], "MrcNom"))
    })),
    div(class = "crm-lineas-toolbar crm-lineas-separador", tags$h6("Líneas de embarque"),
      div(class = "crm-lineas-acciones",
        if (requireNamespace("writexl", quietly = TRUE)) {
          racafeForms::racafeButtonDownload(ns("lineas_completas"), "Excel", size = "xs")
        },
        tags$button(type = "button", class = "crm-lineas-toggle", `aria-controls` = ns("tarjetas_lineas"),
          `aria-expanded` = "false", `data-racafe-colapsables` = ns("tarjetas_lineas"),
          icon("angles-down"), tags$span(`data-racafe-etiqueta` = "", "Expandir todo")))),
    div(id = ns("tarjetas_lineas"), class = "crm-lineas", lapply(seq_len(nrow(d)), function(i) {
      fila <- d[i, , drop = FALSE]
      p <- d$participacion[i]
      cabecera <- div(class = "crm-lineas-cabecera",
        div(tags$strong(.traza_campo(fila, "MrcNom")),
            tags$small(paste(unique(c(.traza_campo(fila, "MCNom"), .traza_campo(fila, "LinProNom"))), collapse = " · "))),
        cuantificar(d$sacos_70[i], d$kg[i], p, barra = TRUE))
      numero <- as.character(d$PdcLin[i])
      if (grepl("^[0-9]$", numero)) numero <- paste0("0", numero)
      cuerpo <- detalle(i)
      tarjeta <- if (colapsable) {
        racafeShiny::racafeCollapsible(ns(ids[i]), numero, open = FALSE, cuerpo, color = colores[i],
                                      class = "crm-lineas-tarjeta", header_badge = cabecera)
      } else tags$details(id = ns(ids[i]), class = "crm-lineas-tarjeta",
                          tags$summary(tags$span(numero), cabecera), cuerpo)
      shiny::tagAppendAttributes(tarjeta, `data-racafe-color` = colores[i])
    })),
    div(class = "crm-lineas-total", div(tags$strong("Total del pedido"), tags$small(paste(nrow(d), "líneas de embarque"))),
        cuantificar(composicion$sacos, composicion$kg, if (length(segmentos)) 1 else NA_real_))
  )
}

.traza_mercado_principales <- c(TRM = "TRM", PrecioNY = "Precio NYC", PrecioCarga = "Precio por carga",
  Diferencial = "Diferencial de compra", UGCRacafe = "Costo UGQ Racafé", UGCFNC = "Costo UGQ FNC")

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
       diferencia = diferencia, previos = previos)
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

.traza_mercado_porcentaje <- function(valor) {
  if (is.finite(valor)) paste0(.traza_mercado_numero(100 * valor), "%") else "—"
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
        d$preparacion <- .dp_col(raw, "PdcPrep")[indice]
        d$calidad <- .dp_col(raw, "PdcCalClf")[indice]
      }
      d
    })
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
    composicion <- reactive({
      d <- lineas()
      catalogo <- publicaciones()$operacional$tablas$raw_unidades$datos
      unidades <- if (length(catalogo)) catalogo[[1L]]
      descripciones <- unidades$UMeNom[match(d$UMeCod, unidades$UMeCod)]
      d$unidad_presentacion <- if (length(descripciones)) {
        ifelse(!is.na(descripciones) & nzchar(trimws(descripciones)), descripciones, d$UMeCod)
      } else d$UMeCod
      .traza_composicion(d, kg())
    })
    ids_lineas <- reactive({
      clave <- paste(as.character(charToRaw(enc2utf8(ficha()$pedido$pedido_id))), collapse = "")
      paste0("embarque_", clave, "_", seq_len(nrow(lineas())))[seq_len(nrow(lineas()))]
    })
    colapsable <- .disponible_api("racafeShiny", "racafeCollapsible") &&
      "header_badge" %in% names(formals(racafeShiny::racafeCollapsible))
    output$composicion_lineas <- renderUI({
      if (!nzchar(input$pedido %||% "") || !input$pedido %in% operativo()$pedidos$pedido_id) {
        return(.nota("Seleccione un pedido para consultar su composición.", "muted"))
      }
      .traza_tarjetas_lineas(composicion(), ids_lineas(), ns, colapsable)
    })
    if (requireNamespace("writexl", quietly = TRUE)) output$lineas_completas <- downloadHandler(
      filename = function() paste0("pedido-", ficha()$pedido$PdcCod, "-lineas.xlsx"),
      content = function(path) writexl::write_xlsx(detalle_lineas(), path = path))

    tablas <- list(
      mercado = mercado, facturas = facturas, margen = pyg,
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
      descargar <- tabla != "mercado" && requireNamespace("writexl", quietly = TRUE)
      if (.disponible_api("racafeModulos", "TablaVancouverServer")) {
        racafeModulos::TablaVancouverServer(tabla, data = datos, descargable = descargar,
          columnas = if (tabla == "mercado") c("Indicador", "Valor", "Unidad"),
          col_specs = reactive({
            fechas <- names(Filter(function(x) inherits(x, "Date"), datos()))
            setNames(lapply(fechas, function(x) list(cell = function(valor) {
              if (is.na(valor)) "" else .formato_fecha_crm(valor)
            })), fechas)
          }),
          nombre_archivo = reactive(paste("pedido", ficha()$pedido$PdcCod, tabla, sep = "-")))
      } else {
        .tabla_server(tabla, if (tabla == "mercado") reactive(datos()[setdiff(names(datos()), c("Pedido", "Fecha"))])
                      else datos, output)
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
          "Preparación" = .traza_campo(d, "preparacion", por_linea = TRUE), "Origen" = .traza_campo(d, "PaisOri"),
          "Unidades originales" = .traza_campo(d, "UMeCod")),
        "Logística y embarque" = list("Puerto de origen" = .traza_campo(d, "PuertoOri"),
          "Fecha estimada" = .traza_fechas(d$fecha_estimada), "Fecha del buque" = .traza_fechas(e$fecha_buque),
          "Zarpe efectivo" = "Pendiente de integración", "Naviera" = .traza_campo(e, "naviera"),
          "Reserva" = .traza_campo(e, "reserva")),
        "Trilladora" = list("Sucursal" = .traza_campo(l, "sucursal"), "Producción" = .traza_fechas(l$fecha_produccion),
          "Despacho" = .traza_fechas(l$fecha_despacho)),
        "Condiciones financieras" = list("Forma de pago" = .traza_campo(p, "ForPagNom"),
          "Moneda de negociación" = .traza_campo(p, "moneda"),
          "Diferencial" = .traza_campo(p, "diferencial_venta"), "Posición de bolsa" = .traza_campo(p, "PdcLotNyc"),
          "Facturación" = pasos()$description[6L], "Margen en PyG" = margen,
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
        div(class = "crm-pedido-bloques", lapply(seq_along(bloques), function(i) {
          campos <- bloques[[i]]
          simbolos <- c("briefcase", "coffee", "ship", "industry", "coins")
          tags$section(tags$h6(icon(simbolos[i]), names(bloques)[i]), racafeForms::racafeInfoGrid(lapply(names(campos), function(etiqueta) {
            racafeForms::racafeInfoItem(etiqueta, campos[[etiqueta]])
          }), columns = 1L))
        })),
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
      cierre <- if (cierre_con_margen()) {
        monto <- financiera()
        tagList(if (is.finite(monto)) paste("Margen registrado en PyG ·", .formato_moneda_crm(monto), "COP."),
                "Fecha de cierre sin información.")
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
    if (.disponible_api("racafeModulos", "cajaValor_ui") && .disponible_api("racafeModulos", "cajaValor_server")) {
      for (i in seq_len(5L)) local({
        fila <- i
        racafeModulos::cajaValor_server(paste0("valor_pedido_", fila), reactive(indicadores_pedido()$valor[fila]),
          formato = NULL, formatear = function(valor) tags$span(valor))
      })
    }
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
        uiOutput(ns("kpis_mercado")), uiOutput(ns("contexto_mercado")),
        div(class = "crm-mercado-pedido-grid crm-mercado-pedido-dos",
          racafeForms::racafePanel(title = "Offer List al crear el pedido", padding = "compact",
            .nota_pie_crm("Conexión con Offer List pendiente.")),
          racafeForms::racafePanel(title = "Comportamiento histórico", padding = "compact",
            racafeForms::racafeFormRow(
              racafeForms::racafeInputSelect(ns("indicador"), "Indicador",
                setNames(.IND_CLAVES_CANON, .IND_NOMBRES_CORTOS), selected = "TRM", uppercase = FALSE, empty = FALSE),
              racafeForms::racafeInputSelect(ns("ventana"), "Ventana histórica",
                setNames(c("7", "15", "30", "60", "90", "180", "365"), paste(c(7, 15, 30, 60, 90, 180, 365), "días")),
                selected = "30", empty = FALSE), columns = 2L),
            racafeForms::racafeFormRow(
              racafeForms::racafeInputSelect(ns("periodo_mercado"), "Período",
                c("Alrededor de la creación" = "ambos", "Anterior" = "antes", "Posterior" = "despues"),
                selected = "ambos", uppercase = FALSE, empty = FALSE),
              racafeForms::racafeInputSwitch(ns("promedio_mercado"), "Mostrar promedio", value = FALSE),
              racafeForms::racafeInputSwitch(ns("bandas_mercado"), "Mostrar percentiles 25–75", value = FALSE),
              columns = 3L),
            uiOutput(ns("estadisticas_mercado")),
            if (tiene_plot) plotly::plotlyOutput(ns("historico"), height = "275px"))),
        .traza_mercado_colapsable(ns(paste0("estadisticas_", clave_ui)), "Contexto estadístico del mercado",
          if (requireNamespace("ggplot2", quietly = TRUE)) plotOutput(ns("cajas_mercado"), height = "290px"),
          .nota_pie_crm("Las distribuciones y el percentil se calculan con observaciones anteriores al pedido.")),
        .traza_mercado_colapsable(ns(paste0("indicadores_", clave_ui)), "Detalle completo de indicadores de mercado",
          if (requireNamespace("writexl", quietly = TRUE)) {
            div(class = "text-right", racafeForms::racafeButtonDownload(ns("mercado_excel"), "Excel", size = "xs"))
          },
          if (.disponible_api("racafeModulos", "TablaVancouverUI")) {
            racafeModulos::TablaVancouverUI(ns("mercado"), descargable = FALSE)
          } else .tabla_ui(ns("mercado"))),
        .traza_mercado_colapsable(ns(paste0("oferta_", clave_ui)), "Detalle completo del Offer List",
          .nota_pie_crm("Disponible cuando se conecte el histórico de ofertas."))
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
    for (clave in names(.traza_mercado_principales)) local({
      indicador <- clave
      observeEvent(input[[paste0("elegir_", indicador)]], {
        shinyWidgets::updatePickerInput(session, "indicador", selected = indicador)
      })
      if (requireNamespace("plotly", quietly = TRUE)) {
        output[[paste0("spark_", indicador)]] <- plotly::renderPlotly({
          req(identical(input$pestana, "mercado"))
          d <- historico()
          fecha <- ficha()$pedido$fecha_creacion
          filas <- which(d$FechaActualizacion >= fecha - 30 & d$FechaActualizacion <= fecha & is.finite(d[[indicador]]))
          req(length(filas))
          p <- plotly::plot_ly(x = d$FechaActualizacion[filas], y = d[[indicador]][filas], type = "scatter",
                               mode = if (length(filas) == 1L) "markers" else "lines", hoverinfo = "skip",
                               line = list(color = "#64748B", width = 1))
          p <- plotly::layout(p, xaxis = list(visible = FALSE), yaxis = list(visible = FALSE),
                              margin = list(l = 0, r = 0, t = 0, b = 0))
          plotly::config(p, staticPlot = TRUE, displayModeBar = FALSE)
        })
      }
    })
    output$kpis_mercado <- renderUI({
      req(identical(input$pestana, "mercado"))
      fecha <- ficha()$pedido$fecha_creacion
      div(class = "crm-mercado-pedido-grid crm-mercado-pedido-kpis", lapply(names(.traza_mercado_principales), function(k) {
        e <- .traza_estadisticas_mercado(historico(), fecha, 30L, k)
        div(
          shiny::tagAppendAttributes(conditionalPanel(sprintf("(input.indicador || 'TRM') === '%s'", k),
            ns = ns), class = "crm-mercado-pedido-activo"),
          racafeForms::racafeCard(title = .traza_mercado_principales[[k]], icon = "chart-line",
            id = ns(paste0("elegir_", k)), clickable = TRUE, padding = "compact",
            tags$strong(class = "rf-metric-value", .traza_mercado_numero(e$actual)),
            tags$small(class = "d-block text-muted", .IND_UNIDADES[[k]]),
            tags$small(title = "Variación frente a la observación anterior",
                       .traza_mercado_porcentaje(e$diferencia)),
            if (length(e$previos) || is.finite(e$actual)) {
              if (requireNamespace("plotly", quietly = TRUE)) plotly::plotlyOutput(ns(paste0("spark_", k)), height = "32px")
            }))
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
      comparar <- function(titulo, ks) {
        x <- unname(valores[ks])
        limite <- if (any(is.finite(x) & x > 0)) max(x[is.finite(x)]) else 1
        div(tags$strong(titulo), lapply(seq_along(ks), function(i) {
          v <- valor(ks[i])
          tagList(tags$small(paste(c("Racafé", "FNC")[i], .traza_mercado_numero(v), .IND_UNIDADES[[ks[i]]])),
            if (is.finite(v) && v >= 0) tags$progress(max = limite, value = v,
              class = if (i == 2L) "crm-mercado-fnc", title = .IND_NOMBRES_CORTOS[[ks[i]]]))
        }))
      }
      tagList(
        div(class = "crm-mercado-pedido-grid crm-mercado-pedido-contexto",
          lapply(names(grupos), function(titulo) {
            racafeForms::racafeDetailSection(titulo, racafeForms::racafeInfoGrid(lapply(grupos[[titulo]], function(k) {
              racafeForms::racafeInfoItem(.IND_NOMBRES_CORTOS[[k]], .traza_mercado_numero(valor(k)))
            }), columns = 1L))
          }),
          racafeForms::racafePanel(title = "Comparaciones Racafé / FNC", padding = "compact",
            comparar("Precio por carga", c("PrecioCarga", "PrecioFNC")),
            comparar("Costo UGQ", c("UGCRacafe", "UGCFNC")),
            tags$small("Diferencias pendientes de validar metodologías."))),
        .nota_pie_crm(if (is.null(d)) "Sin registro de mercado para el día de creación." else {
          "Valores históricos del día de creación. La hora exacta de cada cotización no está disponible."
        }))
    })
    output$estadisticas_mercado <- renderUI({
      e <- estadisticas()[[input$indicador %||% "TRM"]]
      req(!is.null(e))
      valores <- c("Valor al crear" = .traza_mercado_numero(e$actual),
        "Media previa" = .traza_mercado_numero(e$promedio), "Mínimo" = .traza_mercado_numero(e$rango[1L]),
        "Máximo" = .traza_mercado_numero(e$rango[5L]), "Percentil" = .traza_mercado_porcentaje(e$percentil),
        "Variación previa" = .traza_mercado_porcentaje(e$diferencia))
      racafeForms::racafeInfoGrid(lapply(names(valores), function(k) {
        racafeForms::racafeInfoItem(k, valores[[k]])
      }), columns = 3L)
    })
    if (requireNamespace("plotly", quietly = TRUE)) output$historico <- plotly::renderPlotly({
      k <- input$indicador %||% "TRM"
      e <- estadisticas()[[k]]
      req(!is.null(e))
      d <- historico()
      fecha <- ficha()$pedido$fecha_creacion
      dias <- ventana_mercado()
      modo <- input$periodo_mercado %||% "ambos"
      desde <- fecha - if (modo == "despues") 0 else dias
      hasta <- fecha + if (modo == "antes") 0 else dias
      filas <- which(d$FechaActualizacion >= desde & d$FechaActualizacion <= hasta & is.finite(d[[k]]))
      validate(need(length(filas), "Sin observaciones históricas verificables en esta ventana."))
      p <- plotly::plot_ly(x = d$FechaActualizacion[filas], y = d[[k]][filas], type = "scatter",
                           mode = if (length(filas) > 1L) "lines" else "markers",
                           line = list(color = "#25658A"),
                           hovertemplate = .plotly_hover_crm("%{x|%d/%m/%Y}", .IND_NOMBRES_CORTOS[[k]], "%{y:,.2f}"))
      if (is.finite(e$actual)) p <- plotly::add_markers(p, x = fecha, y = e$actual, inherit = FALSE,
        marker = list(color = "#DA291C", size = 8), name = "Valor al crear", showlegend = FALSE,
        hovertemplate = .plotly_hover_crm("%{x|%d/%m/%Y}", "Valor al crear", "%{y:,.2f}"))
      zonas <- list(list(type = "line", x0 = fecha, x1 = fecha, y0 = 0, y1 = 1,
                         xref = "x", yref = "paper", line = list(color = "#DA291C", dash = "dot")))
      if (hasta > fecha) zonas <- c(zonas, list(list(type = "rect", x0 = fecha, x1 = hasta, y0 = 0, y1 = 1,
        xref = "x", yref = "paper", layer = "below", fillcolor = "#F4F6F8", line = list(width = 0))))
      if (isTRUE(input$promedio_mercado) && is.finite(e$promedio)) zonas <- c(zonas, list(list(
        type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = e$promedio, y1 = e$promedio,
        line = list(dash = "dash", color = "#64748B"))))
      if (isTRUE(input$bandas_mercado) && is.finite(e$rango[2L])) zonas <- c(zonas, list(list(
        type = "rect", xref = "paper", x0 = 0, x1 = 1, y0 = e$rango[2L], y1 = e$rango[4L],
        layer = "below", fillcolor = "rgba(100,116,139,.16)", line = list(width = 0))))
      tema <- if (.disponible_api("racafeGraph", "tema_racafe_plotly")) racafeGraph::tema_racafe_plotly() else list()
      opciones <- list(shapes = zonas, xaxis = list(tickformat = "%d/%m/%Y"), showlegend = FALSE,
                       yaxis = list(title = .IND_UNIDADES[[k]]), margin = list(l = 50, r = 8, t = 10, b = 42))
      p <- do.call(plotly::layout, c(list(p = p), utils::modifyList(tema, opciones)))
      plotly::config(p, displayModeBar = FALSE)
    })
    if (requireNamespace("ggplot2", quietly = TRUE)) output$cajas_mercado <- renderPlot({
      e <- estadisticas()[names(.traza_mercado_principales)]
      serie <- do.call(rbind, lapply(names(e), function(k) {
        v <- e[[k]]
        if (!length(v$previos)) return(NULL)
        data.frame(indicador = .traza_mercado_principales[[k]], valor = v$previos,
          etiqueta = paste(.traza_mercado_principales[[k]], .IND_UNIDADES[[k]],
                           "· Percentil", .traza_mercado_porcentaje(v$percentil)),
          actual = v$actual)
      }))
      validate(need(nrow(serie %||% data.frame()), "Sin observaciones anteriores para el contexto estadístico."))
      ggplot2::ggplot(serie, ggplot2::aes(x = valor, y = 0)) +
        ggplot2::geom_boxplot(orientation = "y", coef = Inf, fill = "#E4E9EF") +
        ggplot2::geom_point(data = unique(serie[is.finite(serie$actual), c("etiqueta", "actual")]),
                            ggplot2::aes(x = actual, y = 0), color = "#DA291C", size = 2) +
        ggplot2::facet_wrap(~etiqueta, scales = "free_x", ncol = 3) +
        ggplot2::theme_minimal() + ggplot2::theme(axis.text.y = ggplot2::element_blank(),
          axis.title = ggplot2::element_blank(), panel.grid.major.y = ggplot2::element_blank())
    })
    if (requireNamespace("writexl", quietly = TRUE)) output$mercado_excel <- downloadHandler(
      filename = function() paste0("pedido-", ficha()$pedido$PdcCod, "-mercado.xlsx"),
      content = function(path) writexl::write_xlsx(mercado() %||% data.frame(), path = path))
  })
}
