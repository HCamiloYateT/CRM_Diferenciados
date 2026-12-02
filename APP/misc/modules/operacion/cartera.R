# Cartera al corte y evolución de saldos observados ----

.cartera_fecha <- function(d, campo) .dp_fecha(as.character(.dp_col(d, campo)))

.cartera_moneda <- function(x) {
  x <- toupper(trimws(x))
  x[!grepl("^[A-Z]{3}$", x)] <- NA_character_
  x
}

.cartera_modelo <- function(cab, saldos, pedido, corte) {
  modelo <- .factura_modelo(cab, data.frame(), data.frame())
  f <- modelo$facturas
  f$clave <- rownames(f) %||% character()
  f$emision <- .cartera_fecha(f, "fecha_factura")
  f$anulacion <- .cartera_fecha(f, "fecha_anulacion")
  f <- f[which(f$emision <= corte), , drop = FALSE]
  f$anulada <- !is.na(f$anulacion) & f$anulacion <= corte
  f$vigente <- !f$anulada & !(.dp_col(f, "revisar") %in% TRUE) & toupper(trimws(.dp_col(f, "estado"))) %in% "C"
  f$moneda <- .cartera_moneda(.dp_col(f, "moneda"))

  # TESHCARE no publica prefijo. El número solo se vincula cuando identifica una cabecera inequívoca.
  numeros <- unique(cab[c(intersect(c("factura", "prefijo"), names(cab)))])
  ambiguos <- numeros$factura[duplicated(numeros$factura) | duplicated(numeros$factura, fromLast = TRUE)]
  indice <- match(.dp_col(saldos, "factura"), .dp_col(f, "factura"))
  candidato <- !.dp_col(saldos, "factura") %in% ambiguos & .dp_col(saldos, "CiaCod") %in% pedido$CiaCod &
    .dp_col(saldos, "PerCod") %in% pedido$PerCod & .dp_col(saldos, "pedido_id") %in% pedido$pedido_id
  indice[!candidato] <- NA_integer_
  fecha <- .cartera_fecha(saldos, "fecha_cartera")
  h <- data.frame(clave = f$clave[indice], fecha, moneda = .cartera_moneda(.dp_col(saldos, "moneda")),
    saldo = as.numeric(.dp_col(saldos, "saldo")), vence = .cartera_fecha(saldos, "fecha_vencimiento"))
  h <- unique(h[which(!is.na(h$clave) & fecha <= corte & fecha >= f$emision[indice]), , drop = FALSE])
  duplicadas <- duplicated(h[c("clave", "fecha", "moneda")]) |
    duplicated(h[c("clave", "fecha", "moneda")], fromLast = TRUE)
  h$valida <- !duplicadas & is.finite(h$saldo) & h$saldo >= 0
  h <- h[order(h$fecha), , drop = FALSE]

  f$vence <- .cartera_fecha(f, "fecha_vencimiento")
  if (nrow(f)) {
    claves <- .factura_llave(cab, c("CiaCod", "pedido_id", "prefijo", "factura"))
    vencimientos <- .cartera_fecha(cab, "fecha_vencimiento")
    f$vence <- as.Date(vapply(f$clave, function(clave) {
      x <- unique(stats::na.omit(vencimientos[which(claves == clave)]))
      if (length(x) == 1L) as.numeric(x) else NA_real_
    }, numeric(1)), origin = "1970-01-01")
  }
  f$saldo <- rep(NA_real_, nrow(f))
  f$observacion <- rep(as.Date(NA), nrow(f))
  f$moneda_saldo <- rep(NA_character_, nrow(f))
  f$validacion <- ifelse(.dp_col(f, "revisar") %in% TRUE, "Cabecera por revisar", rep("", nrow(f)))
  for (i in seq_len(nrow(f))) {
    x <- h[which(h$clave == f$clave[i] & h$valida), , drop = FALSE]
    if (f$anulada[i]) x <- x[which(x$fecha <= f$anulacion[i]), , drop = FALSE]
    moneda <- f$moneda[i]
    if (!is.na(moneda)) x <- x[which(x$moneda == moneda), , drop = FALSE]
    if (!nrow(x)) {
      if (any(h$clave == f$clave[i])) f$validacion[i] <- "Sin observaciones válidas en la moneda de la factura"
      next
    }
    u <- x[x$fecha == max(x$fecha), , drop = FALSE]
    if (nrow(u) != 1L) {
      f$validacion[i] <- "Más de un saldo o moneda en la última observación"
      next
    }
    f$saldo[i] <- u$saldo
    f$observacion[i] <- u$fecha
    f$moneda_saldo[i] <- u$moneda
    if (any(h$clave == f$clave[i] & h$fecha > u$fecha & !h$valida)) {
      f$validacion[i] <- "Observación posterior en conflicto; se conserva el último saldo válido"
    }
    if (!is.na(u$vence)) f$vence[i] <- u$vence
  }
  f$vence[which(f$vence < f$emision)] <- NA
  f$mora <- as.integer(corte - f$vence)
  f$estado_financiero <- ifelse(f$anulada, "Anulada",
    ifelse(!f$vigente | is.na(f$saldo), "Información insuficiente", ifelse(f$saldo == 0, "Sin saldo observado",
      ifelse(is.na(f$mora), "Vencimiento no disponible", ifelse(f$mora > 0, "Vencida", "Abierta no vencida")))))
  f$pagado_confirmado <- rep(NA_real_, nrow(f))
  f$desactualizada <- !is.na(f$observacion) & f$observacion < corte
  saldos$documento_vinculado <- f$clave[indice]
  saldos$validacion_vinculo <- ifelse(is.na(indice), "Sin vínculo inequívoco con factura", "")
  list(facturas = f, historial = h, observaciones = saldos[which(is.na(fecha) | fecha <= corte), , drop = FALSE],
       corte = corte)
}

.cartera_resumen <- function(modelo) {
  f <- modelo$facturas
  f <- f[which(f$vigente), , drop = FALSE]
  monedas <- sort(unique(stats::na.omit(c(f$moneda, f$moneda_saldo))))
  filas <- lapply(monedas, function(moneda) {
    fact <- f[which(f$moneda == moneda), , drop = FALSE]
    sal <- f[which(f$moneda_saldo == moneda), , drop = FALSE]
    data.frame(moneda = moneda, facturado = .factura_suma(as.numeric(fact$valor)), pagado = NA_real_,
      no_vencida = if (nrow(sal)) sum(sal$saldo[which(sal$mora <= 0)]) else NA_real_,
      vencida = if (nrow(sal)) sum(sal$saldo[which(sal$mora > 0)]) else NA_real_,
      sin_vencimiento = if (nrow(sal)) sum(sal$saldo[is.na(sal$mora)]) else NA_real_,
      saldo = .factura_suma(sal$saldo), facturas_observadas = nrow(sal))
  })
  if (length(filas)) do.call(rbind, filas) else data.frame()
}

.cartera_tabla_movimientos <- function(f, h) {
  fecha <- c(f$emision, h$fecha)
  data.frame(Fecha = format(fecha, "%d/%m/%Y"),
    Movimiento = c("Emisión", if (nrow(h)) c("Observación de saldo",
      ifelse(diff(h$saldo) != 0, "Variación de saldo sin identificar", "Observación de saldo"))),
    Referencia = paste(f$prefijo, f$factura, sep = "-"), `Valor aplicado` = NA_real_,
    `Saldo anterior` = c(NA_real_, if (nrow(h)) c(NA_real_, head(h$saldo, -1L))),
    `Saldo resultante` = c(NA_real_, h$saldo), Moneda = c(f$moneda, h$moneda),
    Oportunidad = "Sin verificar", check.names = FALSE)
}

.cartera_serie <- function(f, h, corte, moneda) {
  if (!nrow(f)) return(data.frame())
  fechas <- sort(unique(c(f$emision, h$fecha, f$anulacion[f$anulada], corte)))
  h <- h[which(h$valida & if (is.na(moneda)) is.na(h$moneda) else h$moneda == moneda), , drop = FALSE]
  indice <- split(seq_len(nrow(h)), h$clave)
  saldo <- vapply(seq_along(fechas), function(i) {
    activos <- f$clave[which(f$emision <= fechas[i] & (is.na(f$anulacion) | f$anulacion > fechas[i]))]
    valores <- vapply(activos, function(clave) {
      x <- indice[[clave]]
      x <- x[h$fecha[x] <= fechas[i]]
      if (length(x)) h$saldo[tail(x, 1L)] else NA_real_
    }, numeric(1))
    if (!length(activos)) 0 else .factura_suma(valores)
  }, numeric(1))
  facturado <- vapply(seq_along(fechas), function(i) {
    filas <- which(f$emision <= fechas[i])
    if (is.na(moneda) || !all(f$moneda[filas] %in% moneda)) return(NA_real_)
    .factura_suma(as.numeric(f$valor[filas]))
  }, numeric(1))
  referencias <- vapply(seq_along(fechas), function(i) {
    claves <- unique(c(f$clave[f$emision == fechas[i]], h$clave[h$fecha == fechas[i]],
                       f$clave[which(f$anulacion == fechas[i])]))
    filas <- match(claves, f$clave)
    etiquetas <- paste(f$prefijo[filas], f$factura[filas], sep = "-")
    if (length(filas)) paste(etiquetas, collapse = ", ") else "Fecha de corte"
  }, character(1))
  data.frame(fecha = fechas, saldo, facturado, referencia = referencias)
}

# La misma gráfica representa una factura o un conjunto de facturas.
.cartera_grafica <- function(serie, moneda, corte, vence = as.Date(NA)) {
  if (!requireNamespace("plotly", quietly = TRUE) || !nrow(serie)) {
    return(.nota("Evolución sin saldos verificables para graficar.", "muted"))
  }
  if (!any(is.finite(serie$saldo)) && !any(is.finite(serie$facturado))) {
    return(.nota("Evolución sin saldos verificables para graficar.", "muted"))
  }
  p <- plotly::plot_ly()
  agregar <- function(p, campo, titulo, color, dash = "solid") {
    n <- sum(is.finite(serie[[campo]]))
    if (!n) return(p)
    plotly::add_trace(p, data = serie, x = ~fecha, y = serie[[campo]], text = ~referencia,
      type = "scatter", mode = if (n == 1L) "markers" else "lines",
      name = titulo, connectgaps = FALSE, marker = if (n == 1L) list(color = color),
      line = if (n > 1L) list(shape = "hv", color = color, dash = dash),
      hovertemplate = paste0("%{x|%d/%m/%Y}<br><b>", titulo, "</b> %{y:,.2f}<br>%{text}<extra></extra>"))
  }
  p <- agregar(p, "saldo", "Saldo observado", "#2563AB")
  p <- agregar(p, "facturado", "Facturación acumulada", "#6B7280", "dot")
  vertical <- function(fecha, color) list(type = "line", x0 = fecha, x1 = fecha, xref = "x", yref = "paper",
    y0 = 0, y1 = 1, line = list(color = color, dash = "dot"))
  formas <- list(vertical(corte, "#6B7280"))
  if (!is.na(vence) && vence >= min(serie$fecha) && vence <= corte) {
    formas <- c(formas, list(vertical(vence, "#B91C1C")))
    con_saldo <- which(serie$saldo > 0 & serie$fecha <= corte)
    if (length(con_saldo) && max(serie$fecha[con_saldo]) > vence) {
      formas <- c(formas, list(list(type = "rect", xref = "x", yref = "paper", x0 = vence,
        x1 = max(serie$fecha[con_saldo]), y0 = 0, y1 = 1, fillcolor = "rgba(185,28,28,.08)",
        layer = "below", line = list(width = 0))))
    }
  }
  ultimo <- tail(serie$saldo, 1L)
  etiqueta <- if (is.finite(ultimo)) list(x = corte, y = ultimo, showarrow = FALSE,
    text = paste("Al corte", .formato_cantidad(round(ultimo, 2)))) else NULL
  desde <- min(serie$fecha)
  fin <- if (desde == corte) corte + 1 else corte
  salida <- plotly::layout(p, xaxis = .traza_eje_mercado(desde, fin),
    yaxis = list(title = if (is.na(moneda)) "Moneda sin verificar" else moneda),
    shapes = formas, annotations = etiqueta, legend = list(orientation = "h"))
  htmltools::as.tags(plotly::config(salida, displayModeBar = FALSE))
}

.cartera_antiguedad <- function(f, moneda) {
  if (!requireNamespace("plotly", quietly = TRUE)) return(NULL)
  f <- f[which(f$saldo > 0), , drop = FALSE]
  if (!nrow(f)) return(.nota("Sin saldo observado para analizar la antigüedad.", "muted"))
  etiquetas <- c("No vencida", "1–30 días", "31–60 días", "61–90 días", "Más de 90 días",
                 "Vencimiento no disponible")
  grupo <- as.integer(cut(f$mora, c(-Inf, 0, 30, 60, 90, Inf)))
  grupo[is.na(grupo)] <- 6L
  montos <- vapply(seq_along(etiquetas), function(i) sum(f$saldo[grupo == i]), numeric(1))
  filas <- which(montos > 0)
  p <- plotly::plot_ly(x = montos[filas], y = etiquetas[filas], type = "bar", orientation = "h",
    marker = list(color = c("#2563AB", "#E98686", "#D85C5C", "#B91C1C", "#861818", "#6B7280")[filas]),
    text = paste0(round(100 * montos[filas] / sum(montos), 1), "%"),
    hovertemplate = "%{y}<br><b>Saldo</b> %{x:,.2f}<br>%{text}<extra></extra>")
  htmltools::as.tags(plotly::config(plotly::layout(p, xaxis = list(title = moneda),
    yaxis = list(title = "", autorange = "reversed", automargin = TRUE)), displayModeBar = FALSE))
}

.cartera_monto <- function(valor, moneda) {
  if (!is.finite(valor)) return("Sin verificar")
  paste(.formato_cantidad(round(valor, 2)), if (is.na(moneda)) "· Moneda sin verificar" else moneda)
}

.cartera_columnas <- function(f, corte, saldo = NA_real_) {
  observadas <- f[which(!is.na(f$saldo)), , drop = FALSE]
  vencidas <- observadas[which(observadas$saldo > 0 & observadas$mora > 0), , drop = FALSE]
  futuras <- observadas$vence[which(observadas$saldo > 0 & observadas$vence >= corte)]
  fecha <- function(x, fn) if (length(stats::na.omit(x))) fn(x, na.rm = TRUE) else as.Date(NA)
  racafeShiny::racafeDetailColumns(list(
    Facturación = list("Facturas emitidas" = nrow(f), "Facturas con saldo" = sum(observadas$saldo > 0),
      "Primera emisión" = fecha(f$emision, min), "Última emisión" = fecha(f$emision, max)),
    "Comportamiento de pago" = list("Primer pago" = NA, "Último pago" = NA, "Número de pagos" = NA,
      "Tiempo medio de pago" = NA, "Tiempo ponderado de pago" = NA),
    Vencimientos = list("Próximo vencimiento" = fecha(futuras, min), "Facturas vencidas" = nrow(vencidas),
      "Mayor antigüedad" = if (nrow(vencidas)) max(vencidas$mora),
      "Vencimiento más antiguo" = fecha(vencidas$vence, min)),
    "Cumplimiento financiero" = list("Porcentaje pagado" = NA, "Pagado oportunamente" = NA,
      "Vencido sobre saldo observado" = if (isTRUE(saldo > 0)) {
        racafeShiny::racafeDetailValue(sum(vencidas$saldo) / saldo, "percent")
      })), c("file", "coins", "calendar", "chart-line"))
}

.cartera_composicion <- function(r) {
  if (!isTRUE(r$saldo > 0)) return(NULL)
  cantidades <- c(r$no_vencida, r$vencida, r$sin_vencimiento)
  etiquetas <- c("No vencida", "Vencida", "Vencimiento no disponible")
  colores <- c("bg-primary", "bg-danger", "bg-secondary")
  porcentajes <- 100 * cantidades / r$saldo
  tagList(tags$h6("Composición del saldo observado"), div(class = "progress mb-3",
    lapply(which(porcentajes > 0), function(i) {
      texto <- paste(etiquetas[i], .cartera_monto(cantidades[i], r$moneda), paste0(round(porcentajes[i], 1), "%"),
                     sep = " · ")
      div(class = paste("progress-bar", colores[i]), role = "progressbar", title = texto,
          `aria-label` = texto, `aria-valuenow` = porcentajes[i], `aria-valuemin` = 0, `aria-valuemax` = 100,
          style = paste0("width:", porcentajes[i], "%"),
          if (porcentajes[i] >= 12) paste0(round(porcentajes[i], 1), "%"))
    })))
}

.cartera_consolidada <- function(modelo, resumen) {
  f <- modelo$facturas
  f <- f[which(f$vigente), , drop = FALSE]
  if (!nrow(resumen)) {
    resumen <- data.frame(moneda = NA_character_, facturado = NA_real_, pagado = NA_real_,
                          no_vencida = NA_real_, vencida = NA_real_, saldo = NA_real_)
  }
  tagList(lapply(seq_len(nrow(resumen)), function(i) {
    r <- resumen[i, , drop = FALSE]
    sal <- f[which(f$moneda_saldo == r$moneda), , drop = FALSE]
    emitir <- f[which(f$moneda == r$moneda | f$moneda_saldo == r$moneda), , drop = FALSE]
    h <- modelo$historial[modelo$historial$clave %in% emitir$clave, , drop = FALSE]
    serie <- .cartera_serie(emitir, h, modelo$corte, r$moneda)
    indicadores <- c("Valor facturado", "Valor pagado", "Cartera abierta no vencida", "Cartera vencida", "Saldo pendiente")
    medidas <- c(r$facturado, r$pagado, r$no_vencida, r$vencida, r$saldo)
    colores <- c("", "text-success", "text-primary", "text-danger", "")
    div(class = "mb-3", tags$h5(if (is.na(r$moneda)) "Sin importes con moneda verificada" else r$moneda),
      div(class = "row row-cols-1 row-cols-sm-2 row-cols-lg-5",
        lapply(seq_along(medidas), function(j) {
          div(class = "col mb-2", racafeForms::racafeMetric(
            tags$span(class = colores[j], .cartera_monto(medidas[j], r$moneda)), indicadores[j], padding = "compact"))
        })),
      .cartera_composicion(r),
      div(class = "row",
        div(class = "col-lg-8", tags$h6("Evolución del saldo del pedido"),
            .cartera_grafica(serie, r$moneda, modelo$corte)),
        div(class = "col-lg-4", tags$h6("Antigüedad de cartera"), .cartera_antiguedad(sal, r$moneda))),
      .cartera_columnas(if (is.na(r$moneda)) f else emitir, modelo$corte, r$saldo))
  }))
}

.cartera_por_factura <- function(modelo, id) {
  f <- modelo$facturas
  items <- lapply(seq_len(nrow(f)), function(i) {
    x <- f[i, , drop = FALSE]
    h <- modelo$historial[which(modelo$historial$clave == x$clave & modelo$historial$valida &
      if (is.na(x$moneda_saldo)) is.na(modelo$historial$moneda) else modelo$historial$moneda == x$moneda_saldo),
      , drop = FALSE]
    hasta <- if (x$anulada) x$anulacion else modelo$corte
    h <- h[which(h$fecha <= hasta), , drop = FALSE]
    moneda_grafica <- if (is.na(x$moneda_saldo)) x$moneda else x$moneda_saldo
    serie <- .cartera_serie(x, h, hasta, moneda_grafica)
    if (x$anulada) serie$saldo[serie$fecha == hasta] <- NA_real_
    dias <- if (!is.na(x$mora) && isTRUE(x$saldo > 0) && !x$anulada) {
      if (x$mora > 0) paste(x$mora, "días de mora") else paste("Vence en", -x$mora, "días")
    }
    titulo <- if (anyNA(x[c("prefijo", "factura")])) "Factura sin identificación completa" else {
      paste(x$prefijo, x$factura, sep = "-")
    }
    atributos <- list("Días de crédito" = as.integer(x$vence - x$emision), "Tiempo hasta primer pago" = NA,
      "Tiempo hasta pago total" = NA, "Días promedio ponderados de pago" = NA,
      "Pagos registrados" = NA, "Días de mora" = if (isTRUE(x$saldo > 0) && !x$anulada) max(0L, x$mora),
      "Pagado dentro del plazo" = NA, "Pagado después del plazo" = NA, "Fecha de último pago" = NA,
      "Última observación" = x$observacion)
    racafeShiny::racafeCollapsibleListItem(paste0("factura_", i), titulo,
      div(class = "row",
        div(class = "col-lg-8", .cartera_grafica(serie, moneda_grafica, hasta, x$vence)),
        div(class = "col-lg-4", racafeShiny::racafeDetailColumns(list("Comportamiento de pago" = atributos), "coins"))),
      tags$h6("Historial de movimientos y observaciones"), .traza_vancouver_completa(.cartera_tabla_movimientos(x, h)),
      if (nzchar(x$validacion)) .nota_pie_crm(x$validacion),
      if (x$desactualizada) .nota_pie_crm(paste("Último saldo observado", .formato_fecha_crm(x$observacion))),
      description = paste("Emisión", .traza_fechas(x$emision), "· Vence", .traza_fechas(x$vence)), color = "#DA291C",
      metrics = list(Facturado = .cartera_monto(as.numeric(x$valor), x$moneda), Pagado = "Sin verificar",
        Saldo = .cartera_monto(x$saldo, x$moneda_saldo), Estado = paste(c(x$estado_financiero, dias), collapse = " · ")))
  })
  racafeShiny::racafeItemList(id, items, "Cartera por factura", subtitle = paste(nrow(f), "facturas al corte"))
}
