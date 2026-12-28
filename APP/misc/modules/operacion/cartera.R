# Cartera al corte y evolución de saldos observados ----

.cartera_fecha <- function(d, campo) .dp_fecha(as.character(.dp_col(d, campo)))

.cartera_moneda <- function(x) {
  x <- toupper(trimws(x))
  x[!grepl("^[A-Z]{3}$", x)] <- NA_character_
  x
}

# Vincula facturas y saldos observados al corte para calcular exposición y mora.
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
  f$pagado_confirmado <- rep(0, nrow(f))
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
    data.frame(moneda = moneda, facturado = .factura_suma(as.numeric(fact$valor)), pagado = sum(fact$pagado_confirmado),
               no_vencida = if (nrow(sal)) sum(sal$saldo[which(sal$mora <= 0)]) else NA_real_,
               vencida = if (nrow(sal)) sum(sal$saldo[which(sal$mora > 0)]) else NA_real_,
               sin_vencimiento = if (nrow(sal)) sum(sal$saldo[is.na(sal$mora)]) else NA_real_,
               saldo = .factura_suma(sal$saldo), facturas_observadas = nrow(sal))
  })
  if (length(filas)) do.call(rbind, filas) else data.frame()
}

.cartera_metricas <- function(resumen) {
  campos <- c("saldo", "no_vencida", "vencida", "sin_vencimiento", "pagado")
  lapply(seq_len(nrow(resumen)), function(i) {
    moneda <- resumen$moneda[i]
    montos <- unlist(resumen[i, campos], use.names = FALSE)
    data.frame(id = paste("cartera", moneda, campos, sep = "_"), moneda,
               etiqueta = c("Saldo expuesto", "Por vencer", "Vencido", "Sin vencimiento", "Pagos registrados"),
               icono = c("wallet", "clock", "calendar-times", "calendar", "coins"),
               valor = vapply(montos, function(x) {
                 if (is.finite(x)) paste(racafeShiny::racafeDetailValue(x, "number", digits = 2L), moneda) else "—"
               }, character(1)))
  })
}

# Presenta los indicadores por moneda y el saldo expuesto de cada factura.
.cartera_vista <- function(modelo, indicadores, ns) {
  f <- modelo$facturas
  f <- f[which(f$vigente), , drop = FALSE]
  if (!nrow(f)) return(.nota("Sin facturas vigentes para este pedido.", "muted"))
  d <- data.frame(Factura = paste(f$prefijo, f$factura, sep = "-"),
                  Vencimiento = .formato_fecha_crm(f$vence), `Días al vencimiento` = as.character(-f$mora),
                  `Saldo expuesto` = f$saldo, Moneda = f$moneda_saldo, Pagado = f$pagado_confirmado,
                  `Último saldo observado` = .formato_fecha_crm(f$observacion), check.names = FALSE)
  tagList(
    lapply(indicadores, function(cajas) {
      tags$section(tags$h6(cajas$moneda[1L]), div(class = "crm-pedido-kpis",
        lapply(seq_len(nrow(cajas)), function(i) {
          .traza_caja(cajas$id[i], ns, cajas$etiqueta[i], cajas$icono[i], cajas$valor[i])
        })))
    }),
    tags$h6(class = "mt-3", "Saldo expuesto por factura"),
    .traza_vancouver_completa(d, decimales = 2L))
}
