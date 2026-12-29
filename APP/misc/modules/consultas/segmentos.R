# Segmentación de cuentas y valor futuro del margen ----

.comercial_potencial <- "Potencial comercial en construcción con datos de SICEX"

# Historia de compras de cada cliente al corte, con las medidas que necesita el modelo BG/NBD.
.comercial_compras <- function(margenes, corte) {
  d <- margenes[which(margenes$fecha <= corte & !is.na(margenes$PerCod)), , drop = FALSE]
  dias <- dplyr::summarise(dplyr::group_by(d, PerCod, fecha),
                           sacos = .dp_suma(sacos_cierre_70), margen = .dp_suma(MNFCC), .groups = "drop")
  compras <- dias[which(dias$sacos > 0), , drop = FALSE]
  x <- dplyr::summarise(dplyr::group_by(compras, PerCod), Primera = min(fecha), Ultima = max(fecha),
                        Compras = dplyr::n(), SacosTotal = sum(sacos), .groups = "drop")
  margen <- .dp_agregar(dias$PerCod, dias$margen, x$PerCod)
  x$RecenciaDias <- as.integer(corte - x$Ultima)
  x$Frecuencia <- x$Compras - 1L
  x$tx <- as.numeric(x$Ultima - x$Primera) / 7
  x$T <- as.numeric(corte - x$Primera) / 7
  x$MargenPorCompra <- margen / x$Compras
  x
}

# Compras esperadas acumuladas al final de cada mes futuro: una fila por cliente y una columna por mes.
.clv_compras <- function(compras, corte, meses, ajuste = racafeForecast::AjustarBGNBD(compras)) {
  limites <- lubridate::add_with_rollback(corte, lubridate::period(month = seq_len(meses)))
  matrix(vapply(as.list(limites), function(limite) {
    racafeForecast::PredecirBGNBD(compras, ajuste, as.numeric(limite - corte) / 7)$ComprasEsperadas
  }, numeric(nrow(compras))), nrow = nrow(compras))
}

# Valor presente del margen esperado: las compras de cada mes, por el margen medio, con la tasa anual de descuento.
.clv_valor <- function(acumuladas, margen, tasa) {
  por_mes <- acumuladas - cbind(0, acumuladas[, -ncol(acumuladas), drop = FALSE])
  drop(por_mes %*% (1 + tasa)^(-seq_len(ncol(acumuladas)) / 12)) * margen
}

# Reúne cohorte, segmento, tier y CLV por cliente; informa lo que falta para el CLV.
.comercial_segmentos <- function(publicaciones) {
  clientes <- .tabla_fuente(publicaciones, "clientes")
  d <- data.frame(PerCod = as.character(clientes$PerCod))
  cohortes <- .tabla_fuente(publicaciones, "primer_pedido_cliente")
  d$Cohorte <- as.character(cohortes$cohorte)[match(d$PerCod, cohortes$PerCod)]
  d$Segmento <- .dp_col(d, "Segmento")
  if ("Segmento" %in% names(clientes)) d$Segmento <- clientes$Segmento
  d$Tier <- rep(NA_character_, nrow(d))
  tiers <- .tabla_fuente(publicaciones, "tiers")
  if (all(c("PerCod", "tier") %in% names(tiers))) {
    valores <- split(as.character(tiers$tier), tiers$PerCod)
    tier <- vapply(valores, function(x) {
      x <- unique(stats::na.omit(x))
      if (length(x) == 1L) x else NA_character_
    }, character(1))
    d$Tier <- unname(tier[d$PerCod])
  }
  d$`CLV de margen ($COP)` <- rep(NA_real_, nrow(d))
  margenes <- .tabla_fuente(publicaciones, "margenes")
  corte <- .dp_fecha(as.character(publicaciones$operacional$manifiesto$procedencia$corte))
  campos <- c("PerCod", "fecha", "sacos_cierre_70", "MNFCC")
  if (!all(campos %in% names(margenes)) || length(corte) != 1L || is.na(corte)) {
    return(list(tabla = d, estado = "CLV pendiente de compras y margen conciliados en el PyG."))
  }
  compras <- .comercial_compras(margenes, corte)
  i <- match(d$PerCod, compras$PerCod)
  rfmv <- .rfmv_base(.ana_ventas(margenes), corte, .ana_ventana(12L), .ana_ventana(6L))
  d$RFMV <- rfmv$Segmento[match(d$PerCod, rfmv$PerCod)]
  d$`Días desde última compra` <- compras$RecenciaDias[i]
  d$`Días con compras` <- compras$Compras[i]
  estado <- "CLV estimado a 12 meses, con descuento anual del 12 % y margen por día de compra del PyG."
  if (!.disponible_api("racafeForecast", "AjustarBGNBD") || !.disponible_api("racafeForecast", "PredecirBGNBD")) {
    return(list(tabla = d, estado = "CLV pendiente del modelo BG/NBD de Racafé."))
  }
  pred <- tryCatch(.clv_valor(.clv_compras(compras, corte, 12L), compras$MargenPorCompra, 0.12), error = identity)
  if (inherits(pred, "error")) {
    return(list(tabla = d, estado = paste("CLV no disponible.", conditionMessage(pred))))
  }
  d$`CLV de margen ($COP)` <- pred[i]
  list(tabla = d, estado = estado)
}
