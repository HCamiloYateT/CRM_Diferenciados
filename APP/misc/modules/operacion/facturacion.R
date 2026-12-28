# Facturación del pedido ----

.factura_llave <- function(d, campos) {
  partes <- lapply(campos, function(campo) {
    x <- trimws(as.character(.dp_col(d, campo)))
    x[!nzchar(x)] <- NA_character_
    x
  })
  Reduce(.prod_id, partes)
}

# Consolida cabeceras y detalle por factura, y marca las que tienen datos en conflicto.
.factura_modelo <- function(cab, detalle, lineas) {
  documento <- c("CiaCod", "pedido_id", "prefijo", "factura")
  clave_cab <- .factura_llave(cab, documento)
  clave_det <- .factura_llave(detalle, documento)
  clave_relacion <- .factura_llave(detalle, c(documento, "PdcLin", "sucursal", "lote"))
  repetidas <- duplicated(clave_relacion) | duplicated(clave_relacion, fromLast = TRUE)
  clave_lote <- .factura_llave(detalle, c("CiaCod", "pedido_id", "sucursal", "lote"))
  grupos <- split(seq_len(nrow(cab)), ifelse(is.na(clave_cab), paste0("incompleta-", seq_len(nrow(cab))), clave_cab))
  campos <- c("prefijo", "factura", "fecha_factura", "fecha_contabilizacion", "fecha_anulacion",
              "estado", "estado_contable", "anulada_al_corte", "kg_facturados", "valor", "moneda",
              "FctNroCufe", "FctNumFin")
  resumen <- lapply(grupos, function(filas) {
    registros <- cab[filas, , drop = FALSE]
    llave <- clave_cab[filas[1L]]
    valores <- lapply(campos, function(campo) {
      x <- unique(.dp_col(registros, campo))
      if (length(x) == 1L) x else x[NA_integer_]
    })
    valores <- as.data.frame(stats::setNames(valores, campos))
    bloqueada <- is.na(llave) || anyDuplicated(.factura_llave(registros, c(documento, "PdcLin"))) > 0L ||
      any(registros$clave_repetida %in% TRUE) ||
      any(registros$clave_incompleta %in% TRUE) ||
      any(vapply(c("kg_facturados", "valor", "moneda", "fecha_factura", "estado", "anulada_al_corte"), function(campo) {
        length(unique(.dp_col(registros, campo))) > 1L
      }, logical(1)))
    valores$valida <- !bloqueada && isTRUE(toupper(trimws(valores$estado)) == "C") &&
      !any(registros$anulada_al_corte %in% TRUE) && !is.na(valores$fecha_factura)
    valores$revisar <- bloqueada
    lineas_factura <- sort(unique(stats::na.omit(registros$PdcLin)))
    valores$lineas <- paste(lineas_factura, collapse = ", ")
    valores$n_lineas <- length(lineas_factura)
    valores
  })
  facturas <- if (length(resumen)) do.call(rbind, resumen) else data.frame()
  enlace <- match(clave_det, names(grupos))
  misma_linea <- .factura_llave(detalle, c(documento, "PdcLin")) %in%
    stats::na.omit(.factura_llave(cab, c(documento, "PdcLin")))
  enlace[!misma_linea] <- NA_integer_
  datos <- detalle
  transferir <- c("fecha_factura", "fecha_contabilizacion", "estado", "estado_contable", "anulada_al_corte", "moneda")
  for (campo in transferir) {
    datos[[campo]] <- .dp_col(facturas, campo)[enlace]
  }
  datos$documento <- ifelse(is.na(enlace), NA_character_, names(grupos)[enlace])
  datos$factura_visible <- paste(.dp_col(datos, "prefijo"), .dp_col(datos, "factura"), sep = "-")
  datos$lote_clave <- clave_lote
  datos$sucursal_nombre <- .dp_nombre_sucursal(.dp_col(datos, "sucursal"), .dp_col(datos, "sucursal_nombre"))
  indice <- match(.factura_llave(datos, c("pedido_id", "PdcLin")), .factura_llave(lineas, c("pedido_id", "PdcLin")))
  datos$marca <- .dp_col(lineas, "MrcNom")[indice]
  datos$nombre_comercial <- .dp_col(lineas, "MCNom")[indice]
  datos$anulacion_lote <- toupper(trimws(.dp_col(datos, "lote_anulado"))) %in% c("S", "SI")
  datos$revisar <- is.na(enlace) | is.na(clave_relacion) | repetidas |
    .dp_col(datos, "clave_repetida") %in% TRUE | .dp_col(datos, "clave_incompleta") %in% TRUE
  datos$valido <- !datos$revisar & .dp_col(facturas, "valida")[enlace] %in% TRUE & !datos$anulacion_lote
  list(facturas = facturas, detalle = datos, lineas = unique(stats::na.omit(c(cab$PdcLin, detalle$PdcLin))))
}

.factura_suma <- function(x) {
  if (length(x) && all(is.finite(x))) sum(x) else NA_real_
}

# Suma y presenta montos por moneda, sin mezclar monedas distintas.
.factura_monto <- function(valor, moneda) {
  moneda <- toupper(trimws(moneda))
  verificada <- !is.na(moneda) & grepl("^[A-Z]{3}$", moneda)
  grupos <- split(seq_along(valor), ifelse(verificada, moneda, "Sin verificar"))
  if (!length(grupos)) return("—")
  textos <- vapply(names(grupos), function(codigo) {
    filas <- grupos[[codigo]]
    if (codigo == "Sin verificar" && length(filas) > 1L) return("Moneda sin verificar")
    suma <- .factura_suma(valor[filas])
    if (!is.finite(suma)) return("—")
    simbolos <- c(COP = "$", USD = "$", EUR = "€", GBP = "£")
    if (codigo %in% names(simbolos)) {
      return(racafeShiny::racafeDetailValue(suma, "currency", currency = codigo, symbol = simbolos[[codigo]]))
    }
    monto <- racafeShiny::racafeDetailValue(suma, "number", digits = 2L)
    paste(monto, if (codigo == "Sin verificar") "· Moneda sin verificar" else codigo)
  }, character(1))
  tags$span(class = "rsh-detail-values", lapply(textos, tags$span))
}

.factura_indicadores <- function(kg, valor, moneda, estado = NULL, facturas = NULL) {
  c(list("Sacos facturados" = kg / 70, "kg facturados" = kg, "Valor facturado" = .factura_monto(valor, moneda)),
    if (!is.null(estado)) list("Estado / Contable" = estado),
    if (!is.null(facturas)) list("Facturas" = facturas))
}

# Tabla de detalle de una factura por lote, o de un lote por factura.
.factura_tabla <- function(d, vinculo) {
  formatos <- function(fecha) ifelse(is.na(fecha), "", .formato_fecha_crm(fecha))
  codigo_anulacion <- trimws(.dp_col(d, "lote_anulado"))
  estado <- ifelse(d$anulacion_lote, "Sí", ifelse(is.na(codigo_anulacion) | !nzchar(codigo_anulacion),
                                                  "—", codigo_anulacion))
  datos <- if (vinculo == "factura") {
    data.frame(Línea = d$PdcLin, Marca = d$marca, `Nombre comercial` = d$nombre_comercial,
               Sucursal = d$sucursal_nombre, Lote = d$lote, check.names = FALSE)
  } else {
    data.frame(Factura = d$factura_visible, Facturación = formatos(d$fecha_factura),
               Contabilización = formatos(d$fecha_contabilizacion), Estado = d$estado, Contable = d$estado_contable,
               `Factura anulada` = ifelse(d$anulada_al_corte %in% TRUE, "Sí", "—"), check.names = FALSE)
  }
  datos[["Sacos de 70 kg"]] <- .dp_col(d, "kg_facturados") / 70
  datos[["Peso (kg)"]] <- .dp_col(d, "kg_facturados")
  datos$Valor <- .dp_col(d, "valor")
  datos$Moneda <- ifelse(is.na(d$moneda) | !nzchar(d$moneda), "Sin verificar", d$moneda)
  datos[["Lote anulado"]] <- estado
  datos$Validación <- ifelse(d$revisar, "Clave incompleta, repetida o sin vínculo verificado", "")
  .traza_vancouver_completa(datos)
}

# Lista desplegable de facturas o de lotes con sus totales válidos.
.factura_fichas <- function(modelo, por, id, descarga = NULL) {
  f <- modelo$facturas
  d <- modelo$detalle
  lotes <- split(seq_len(nrow(d)), d$lote_clave)
  cuenta <- paste(nrow(f), "facturas ·", length(lotes), "lotes ·",
                  length(modelo$lineas), "líneas de embarque")
  activos <- which(f$valida %in% TRUE)
  kg_total <- .factura_suma(as.numeric(.dp_col(f, "kg_facturados")[activos]))
  totales <- .factura_indicadores(kg_total, as.numeric(.dp_col(f, "valor")[activos]), .dp_col(f, "moneda")[activos])
  items <- if (por == "factura") lapply(seq_len(nrow(f)), function(i) {
    fila <- f[i, , drop = FALSE]
    vinculados <- d[which(d$documento == rownames(f)[i]), , drop = FALSE]
    titulo <- if (anyNA(fila[c("prefijo", "factura")])) "Factura sin identificación completa" else {
      paste(fila$prefijo, fila$factura, sep = "-")
    }
    fecha <- function(campo) .traza_fechas(fila[[campo]])
    at <- list(Identificación = list(Prefijo = fila$prefijo, Número = fila$factura, Fecha = fecha("fecha_factura"),
                                     "Líneas de embarque" = fila$lineas, CUFE = fila$FctNroCufe),
               "Información contable" = list(Estado = fila$estado, "Estado contable" = fila$estado_contable,
                                             Contabilización = fecha("fecha_contabilizacion"),
                                             "Número financiero" = fila$FctNumFin),
               "Control de anulación" = list("Anulación confirmada" = if (isTRUE(fila$anulada_al_corte)) "Sí",
                                             "Fecha de anulación" = fecha("fecha_anulacion")))
    estado <- paste(ifelse(is.na(fila$estado), "—", fila$estado),
                    ifelse(is.na(fila$estado_contable), "—", fila$estado_contable), sep = " / ")
    racafeShiny::racafeCollapsibleListItem(paste0("f", i), titulo,
      racafeShiny::racafeDetailColumns(at, c("file", "calculator", "ban")),
      if (fila$revisar) racafeForms::racafeStatusBadge("Revisar claves o datos de cabecera"),
      tags$h6(class = "text-danger", icon("boxes"), "Lotes facturados"),
      if (nrow(vinculados)) .factura_tabla(vinculados, "factura") else .nota("Sin lotes vinculados.", "muted"),
      description = paste(fecha("fecha_factura"), "·", length(unique(stats::na.omit(vinculados$lote_clave))),
                          "lotes ·", fila$n_lineas, "líneas"),
      color = "#DA291C",
      metrics = .factura_indicadores(as.numeric(fila$kg_facturados), as.numeric(fila$valor), fila$moneda, estado))
  }) else lapply(seq_along(lotes), function(i) {
    lote <- d[lotes[[i]], , drop = FALSE]
    activos_lote <- lote[lote$valido, , drop = FALSE]
    linea <- sort(unique(stats::na.omit(as.character(lote$PdcLin))))
    racafeShiny::racafeCollapsibleListItem(paste0("l", i), paste("Lote", .traza_campo(lote, "lote")),
      tags$h6(class = "text-danger", icon("file-invoice"), "Facturas asociadas al lote"),
      .factura_tabla(lote, "lote"),
      subtitle = paste(.traza_campo(lote, "marca"), .traza_campo(lote, "nombre_comercial"), sep = " · "),
      description = paste("Línea", paste(linea, collapse = ", "), "·", .traza_campo(lote, "sucursal_nombre")),
      color_key = if (length(linea)) linea[1L] else names(lotes)[i],
      metrics = .factura_indicadores(.factura_suma(as.numeric(.dp_col(activos_lote, "kg_facturados"))),
                                     as.numeric(.dp_col(activos_lote, "valor")), activos_lote$moneda,
                                     facturas = length(unique(stats::na.omit(lote$documento)))))
  })
  racafeShiny::racafeItemList(id, items, "Facturación del pedido", subtitle = cuenta, download = descarga,
                              totals = if (nrow(f)) totales, total_title = "Total facturado",
                              total_subtitle = paste(nrow(f), "facturas ·", length(lotes), "lotes"))
}
