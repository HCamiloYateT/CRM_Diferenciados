# Ejecución contractual y financiera ----

.presupuesto_factor <- 1.54322
.presupuesto_meses <- toupper(.meses_abreviados_crm)

.presupuesto_texto <- function(datos, campo) .prod_texto(datos, campo)
.presupuesto_numero <- function(datos, campo) {
  x <- .dp_col(datos, campo)
  if (is.numeric(x)) as.numeric(x) else .dp_numero(as.character(x))
}
.presupuesto_suma <- function(x) if (any(is.finite(x))) sum(x[is.finite(x)]) else NA_real_

.presupuesto_razon <- function(real, meta) {
  real / replace(meta, !is.finite(meta) | meta <= 0, NA_real_)
}

.presupuesto_cabeceras <- function(pedidos, tablas) {
  raw <- tablas$raw_pedidos$datos[[1L]]
  indice <- match(pedidos$pedido_id, .prod_id(raw$CiaCod, raw$PdcCod))
  cantidad <- .presupuesto_numero(pedidos, "cantidad_cabecera")
  unidad <- .presupuesto_texto(pedidos, "unidad_cabecera")
  if (!is.null(raw)) {
    cantidad <- .prod_coalesce(cantidad, .presupuesto_numero(raw, "PdcCanTot")[indice])
    unidad <- .prod_coalesce(unidad, .presupuesto_texto(raw, "UMeCod")[indice])
  }
  catalogo <- tablas$unidades
  factor <- if (is.null(catalogo)) rep(NA_real_, nrow(pedidos)) else
    .presupuesto_numero(catalogo, "factor_kg")[match(unidad, catalogo$UMeCod)]
  sacos <- cantidad * factor / 70
  sacos[!is.finite(sacos) | !is.finite(factor) | factor <= 0 | cantidad < 0] <- NA_real_
  data.frame(pedido_id = pedidos$pedido_id, cantidad, unidad, factor, sacos)
}

# Reparte los sacos de cada pedido entre sus líneas según el peso y les asigna el mes de embarque.
.presupuesto_contratos <- function(operativo, corte, tablas) {
  p <- operativo$pedidos
  d <- operativo$lineas_pedido
  if (is.null(p) || is.null(d)) return(NULL)
  i <- match(d$pedido_id, p$pedido_id)
  fecha <- .dp_fecha(as.character(.dp_col(d, "fecha_embarque_linea")))
  mes <- .presupuesto_texto(p, "periodo_cabecera")[i]
  mes[!grepl("^[0-9]{4}-(0[1-9]|1[0-2])$", mes)] <- NA_character_
  cab <- .presupuesto_cabeceras(p, tablas)
  original <- tablas$lineas_pedido
  llave <- .prod_id(d$pedido_id, d$PdcLin)
  llave_original <- .prod_id(original$pedido_id, original$PdcLin)
  kilos <- .presupuesto_numero(original, "kg")
  kilos[!is.finite(kilos) | kilos < 0] <- NA_real_
  o <- match(original$pedido_id, cab$pedido_id)
  unidades <- .presupuesto_texto(original, "UMeCod")
  cantidades <- .presupuesto_numero(original, "cantidad")
  mismo <- which(is.na(kilos) & unidades == cab$unidad[o] & is.finite(cantidades) & cantidades >= 0)
  kilos[mismo] <- cantidades[mismo] * cab$factor[o[mismo]]
  total_kg <- .dp_agregar(original$pedido_id, kilos, p$pedido_id)
  lineas_pedido <- as.integer(table(original$pedido_id)[p$pedido_id])
  peso <- kilos[match(llave, llave_original)]
  repartir <- is.finite(total_kg) & total_kg > 0
  sacos <- rep(0, nrow(d))
  filas <- which(repartir[i])
  sacos[filas] <- cab$sacos[i[filas]] * peso[filas] / total_kg[i[filas]]
  unicas <- which(lineas_pedido[i] == 1L)
  sacos[unicas] <- cab$sacos[i[unicas]]
  sin_peso <- which(!repartir[i] & lineas_pedido[i] > 1L & !duplicated(d$pedido_id) & is.finite(cab$sacos[i]))
  sacos[is.na(cab$sacos[i])] <- NA_real_
  clientes <- operativo$clientes
  per <- p$PerCod[i]
  pos <- match(per, clientes$PerCod)
  nombre <- if ("PerRazSoc" %in% names(clientes)) clientes$PerRazSoc[pos] else rep(NA_character_, length(per))
  segmento <- if ("Segmento" %in% names(clientes)) clientes$Segmento[pos] else rep(NA_character_, length(per))
  referencia <- .traza_referencia(p)
  raw <- tablas$raw_pedidos$datos[[1L]]
  if (!is.null(raw)) {
    indice <- match(p$pedido_id, .prod_id(raw$CiaCod, raw$PdcCod))
    referencia <- .prod_coalesce(.presupuesto_texto(raw, "PdcRefCli")[indice], referencia)
  }
  salida <- data.frame(llave = .prod_id(d$pedido_id, d$PdcLin), pedido_id = d$pedido_id, linea = d$PdcLin,
    compania = p$CiaCod[i], pedido = p$PdcCod[i], PerCod = per, Cliente = .cliente_etiqueta(per, nombre),
    Asesor = .presupuesto_texto(p, "Asesor")[i], Segmento = segmento,
    País = .presupuesto_texto(d, "PaisDtn"),
    Marca = .presupuesto_texto(d, "MrcNom"), `Nombre comercial` = .presupuesto_texto(d, "MCNom"),
    Preparación = .presupuesto_texto(d, "preparacion"), mes, creacion = p$fecha_creacion[i],
    referencia = referencia[i], mes_embarque = mes, fecha_pactada = fecha,
    estado = toupper(trimws(p$estado_original[i])), sacos,
    peso_pactado = .presupuesto_numero(d, "kg"), cantidad = .presupuesto_numero(d, "cantidad"),
    unidad = .presupuesto_texto(d, "unidad_presentacion"), factor = .presupuesto_numero(d, "factor_kg"),
    check.names = FALSE)
  # El saldo sin reparto conserva la cabecera y evita atribuir volumen a una línea arbitraria.
  if (length(sin_peso) && !isTRUE(operativo$por_linea)) {
    saldo <- salida[sin_peso, , drop = FALSE]
    for (campo in c("linea", "País", "Marca", "Nombre comercial", "Preparación")) {
      saldo[[campo]] <- NA_character_
    }
    saldo$llave <- .prod_id(saldo$pedido_id, "sin_reparto")
    saldo$sacos <- cab$sacos[i[sin_peso]]
    saldo$cantidad <- cab$cantidad[i[sin_peso]]
    saldo$unidad <- cab$unidad[i[sin_peso]]
    saldo$peso_pactado <- saldo$sacos * 70
    salida <- rbind(salida, saldo)
  }
  salida[salida$estado %in% "A" & !is.na(salida$creacion) & salida$creacion <= corte, , drop = FALSE]
}

# Reasigna contratos y cierres al mes de la fecha de factura.
.presupuesto_por_factura <- function(d) {
  f <- d$financiero
  c <- d$contratos
  if (is.null(f)) return(list(contratos = c[FALSE, , drop = FALSE], financiero = NULL))
  i <- match(f$llave, c$llave)
  fecha <- .dp_fecha(as.character(.dp_col(f, "fecha")))
  filas <- which(!is.na(i) & !is.na(fecha))
  f <- f[filas, , drop = FALSE]
  c <- c[i[filas], , drop = FALSE]
  f$mes <- c$mes <- format(fecha[filas], "%Y-%m")
  f$periodo_financiero <- fecha[filas]
  c$sacos <- f$sacos_cierre
  c$peso_pactado <- f$kilos_pyg
  c$fecha_factura <- fecha[filas]
  c$factura <- f$factura
  list(contratos = c, financiero = f)
}

.presupuesto_llave_lote <- function(d, factura = FALSE) {
  campos <- c("sucursal", "lote", if (factura) "factura")
  Reduce(.prod_id, c(list(d$pedido_id), lapply(campos, function(x) .dp_clave_pyg(.dp_col(d, x)))))
}

# Vincula los registros del PyG con líneas de pedido por lote y factura inequívocos.
.presupuesto_pyg <- function(pyg, contratos, lineas, facturas, lotes, corte) {
  if (is.null(contratos) || is.null(lineas) || is.null(pyg)) return(NULL)
  fecha <- .dp_fecha(as.character(.dp_col(pyg, "fecha")))
  periodo <- .dp_fecha(as.character(.dp_col(pyg, "periodo_pyg")))
  monto <- .presupuesto_numero(pyg, "MNFCC")
  d <- pyg[which(fecha <= corte & (is.na(periodo) | periodo <= corte) & is.finite(monto)), , drop = FALSE]
  if (!nrow(d)) return(NULL)
  d$MNFCC <- .presupuesto_numero(d, "MNFCC")
  d$corte_archivo <- .dp_fecha(as.character(.dp_col(d, "periodo_pyg")))
  periodo_factura <- .presupuesto_texto(d, "periodo_factura_pyg")
  d$periodo_financiero <- .dp_fecha(ifelse(is.na(periodo_factura), NA_character_, paste0(periodo_factura, "-01")))
  d$kilos_pyg <- .presupuesto_numero(d, "kilos_pyg")
  d$tasa_factura <- .presupuesto_numero(d, "tasa_factura")
  d$sacos_cierre <- ifelse(d$kilos_pyg > 0, d$kilos_pyg / 70, NA_real_)
  d$llave <- rep(NA_character_, nrow(d))
  d$lote_llave <- .presupuesto_llave_lote(d)
  exacto <- .presupuesto_llave_lote(d, factura = TRUE)
  puente <- function(fuente, llave, factura = FALSE) {
    if (is.null(fuente) || !nrow(fuente)) return(rep(NA_character_, length(llave)))
    validos <- !(.dp_col(fuente, "clave_repetida") %in% TRUE | .dp_col(fuente, "clave_incompleta") %in% TRUE)
    clave <- .presupuesto_llave_lote(fuente, factura)
    filas <- which(validos & !is.na(clave))
    mapa <- unique(data.frame(clave = clave[filas], linea = fuente$PdcLin[filas]))
    duplicada <- duplicated(mapa$clave) | duplicated(mapa$clave, fromLast = TRUE)
    mapa <- mapa[!duplicada, , drop = FALSE]
    mapa$linea[match(llave, mapa$clave)]
  }
  linea_factura <- puente(facturas, exacto, TRUE)
  linea_lote <- puente(lotes, d$lote_llave)
  conflicto <- which(!is.na(linea_factura) & !is.na(linea_lote) & linea_factura != linea_lote)
  linea <- .prod_coalesce(as.character(linea_factura), as.character(linea_lote))
  lineas_pedido <- table(lineas$pedido_id)
  unica <- match(d$pedido_id, lineas$pedido_id)
  suplir <- which(is.na(linea) & lineas_pedido[d$pedido_id] == 1L)
  linea[suplir] <- as.character(lineas$PdcLin[unica[suplir]])
  linea[conflicto] <- NA_character_
  d$llave <- .prod_id(d$pedido_id, linea)
  i <- match(d$llave, contratos$llave)
  d$mes <- contratos$mes[i]
  d$linea <- linea
  d$compania <- contratos$compania[i]
  d
}

# Fecha de corte de la publicación, sin pasar de hoy.
.presupuesto_corte <- function(pub) {
  corte <- .dp_fecha(as.character(pub$operacional$manifiesto$procedencia$corte))
  if (length(corte) == 1L && !is.na(corte)) min(corte, .HoyProductos()) else .HoyProductos()
}

# Pedidos vigentes y cierres del PyG vinculados a sus líneas, para un universo ya filtrado.
.presupuesto_base <- function(pub, operativo) {
  corte <- .presupuesto_corte(pub)
  contratos <- .presupuesto_contratos(operativo, corte, pub$operacional$tablas)
  financiero <- .presupuesto_pyg(.margenes_filtrados(pub, operativo$pedidos), contratos,
                                 .tabla_fuente(pub, "lineas_pedido"), .tabla_fuente(pub, "facturas_exterior_lotes"),
                                 .tabla_fuente(pub, "lotes"), corte)
  list(contratos = contratos, financiero = financiero, corte = corte)
}

.presupuesto_convertible <- function(d) {
  is.finite(d$sacos_cierre) & d$sacos_cierre > 0 & is.finite(d$tasa_factura) &
    d$tasa_factura > 0 & is.finite(d$MNFCC)
}

.presupuesto_finanzas <- function(d) {
  if (is.null(d)) d <- data.frame(MNFCC = numeric(), sacos_cierre = numeric(), tasa_factura = numeric())
  valido <- .presupuesto_convertible(d)
  sacos <- .presupuesto_suma(d$sacos_cierre)
  convertibles <- if (is.finite(sacos)) sum(d$sacos_cierre[valido]) else NA_real_
  base <- sum(d$sacos_cierre[valido] * d$tasa_factura[valido])
  margen <- .presupuesto_suma(d$MNFCC[valido])
  c(cop = .presupuesto_suma(d$MNFCC), sacos_cierre = sacos, convertibles = convertibles,
    tasa = .presupuesto_razon(base, convertibles), cop_valido = margen,
    unitario = .presupuesto_razon(margen, .presupuesto_factor * base))
}

# Lo que hay detrás de un margen en US¢/lb: los sacos, el MNFCC y la tasa promedio de los cierres con peso y tasa.
.presupuesto_detalle_unitario <- function(sacos, cop, tasa) {
  texto <- function(x, tipo) vapply(x, .presupuesto_formato, character(1), tipo, USE.NAMES = FALSE)
  ifelse(is.finite(tasa), paste0(texto(sacos, "entero"), " sacos · MNFCC ", texto(cop, "moneda_entera"),
                                 " · tasa ", texto(tasa, "moneda_unitaria")), "Sin cierres con peso y tasa")
}

.presupuesto_meta <- function(contratos, financiero, oficial = NULL) {
  if (!is.null(oficial)) {
    if (!nrow(oficial)) return(c(sacos = NA_real_, cop = NA_real_, unitario = NA_real_, trm = NA_real_))
    ponderar <- function(x, pesos) {
      if (!all(is.finite(x) & is.finite(pesos) & pesos >= 0) || sum(pesos) <= 0) return(NA_real_)
      stats::weighted.mean(x, pesos)
    }
    return(c(sacos = .dp_suma(oficial$sacos), cop = .dp_suma(oficial$MNFCC),
             unitario = ponderar(oficial$mcff, oficial$sacos * oficial$trm),
             trm = ponderar(oficial$trm, oficial$sacos)))
  }
  f <- .presupuesto_finanzas(financiero)
  c(sacos = if (length(contratos$sacos)) .dp_suma(contratos$sacos) else NA_real_, cop = unname(f["cop"]),
    unitario = unname(f["unitario"]), trm = NA_real_)
}

.presupuesto_acumulado <- function(x) {
  total <- cumsum(replace(x, is.na(x), 0))
  total[cumsum(is.finite(x)) == 0L] <- NA_real_
  total
}

# Construye la serie mensual y acumulada de sacos y margen, con su meta.
.presupuesto_serie <- function(c, f, oficial = NULL, meses = 1:12, por_factura = FALSE) {
  periodos <- sprintf("%02d", meses)
  meta <- .presupuesto_meta(c, f, oficial)
  if (por_factura && is.null(oficial)) meta["sacos"] <- .presupuesto_suma(c$sacos)
  c <- c[which(substr(c$mes, 6L, 7L) %in% periodos), , drop = FALSE]
  f <- f[which(substr(f$mes, 6L, 7L) %in% periodos), , drop = FALSE]
  mes <- function(d, m) d[which(substr(d$mes, 6, 7) == m), , drop = FALSE]
  sacos <- vapply(periodos, function(m) {
    x <- mes(c, m)
    if (!nrow(x)) return(if (!por_factura && nrow(c)) 0 else NA_real_)
    if (por_factura) .presupuesto_suma(x$sacos) else .dp_suma(x$sacos)
  }, numeric(1))
  if (!nrow(c)) sacos[] <- NA_real_
  fin <- do.call(rbind, lapply(periodos, function(m) .presupuesto_finanzas(mes(f, m))))
  sacos_acum <- if (por_factura) .presupuesto_acumulado(sacos) else cumsum(sacos)
  por_mes <- data.frame(sacos, sacos_acum, fin, check.names = FALSE)
  por_mes$cop_acum <- .presupuesto_acumulado(por_mes$cop)
  volumen <- if (por_factura) .presupuesto_suma(c$sacos) else if (length(c$sacos)) .dp_suma(c$sacos) else NA_real_
  list(mes = por_mes, meta = meta, anual = c(sacos = volumen, .presupuesto_finanzas(f)), meses = meses)
}

# Une año actual, año anterior y metas en la tabla de seguimiento mensual.
.presupuesto_tablero <- function(actual, anterior) {
  a <- actual$mes
  b <- anterior$mes
  filas <- seq_along(actual$meses)
  meta <- actual$meta
  real <- actual$anual
  previo <- anterior$anual
  total <- function(x, y) c(x, unname(y))
  metas <- function(campo) total(rep(meta[campo] / 12, length(filas)), meta[campo] * length(filas) / 12)
  acumulado <- function(campo) total(meta[campo] * filas / 12, meta[campo] * length(filas) / 12)
  unidad <- rep(meta["unitario"], length(filas) + 1L)
  es <- total(a$sacos, real["sacos"])
  esa <- total(a$sacos_acum, real["sacos"])
  em <- total(a$cop, real["cop"])
  ema <- total(a$cop_acum, real["cop"])
  u <- total(a$unitario, real["unitario"])
  etiqueta <- if (length(filas) == 12L) "TOTAL ANUAL" else "TOTAL DEL PERÍODO"
  data.frame(Mes = c(.presupuesto_meses[actual$meses], etiqueta),
             ant_s = total(b$sacos, previo["sacos"]), ant_sa = total(b$sacos_acum, previo["sacos"]),
             ant_m = total(b$cop, previo["cop"]), ant_ma = total(b$cop_acum, previo["cop"]),
             ant_u = total(b$unitario, previo["unitario"]),
             s_meta = metas("sacos"), s_real = es, s_pct = .presupuesto_razon(es, metas("sacos")),
             sa_meta = acumulado("sacos"), sa_real = esa, sa_pct = .presupuesto_razon(esa, acumulado("sacos")),
             m_meta = metas("cop"), m_real = em, m_pct = .presupuesto_razon(em, metas("cop")),
             ma_meta = acumulado("cop"), ma_real = ema, ma_pct = .presupuesto_razon(ema, acumulado("cop")),
             u_trm = total(a$tasa, real["tasa"]),
             u_meta = unidad, u_real = u, u_pct = .presupuesto_razon(u, unidad))
}

.presupuesto_ritmo <- function(real, meta, meses) {
  if (!is.finite(real) || !is.finite(meta)) return(NA_real_)
  # La tolerancia cubre las diferencias de redondeo entre sumas equivalentes.
  if (real >= meta - 1e-9 * abs(meta)) return(0)
  if (meses > 0L) (meta - real) / meses else NA_real_
}

.presupuesto_ritmo_minimo <- function(real, meta, meses, minimo = meta / 12) {
  if (!is.finite(minimo)) return(NA_real_)
  ritmo <- .presupuesto_ritmo(real, meta, meses)
  max(minimo, ritmo, na.rm = TRUE)
}

.presupuesto_ritmo_pendiente <- function(d, medida) {
  prefijo <- if (medida == "cop") "m" else "s"
  meta <- d[[paste0(prefijo, "_meta")]]
  real <- d[[paste0(prefijo, "_real")]]
  acumulado <- d[[paste0(prefijo, "a_real")]]
  observado <- if (medida == "sacos") is.finite(real) & real != 0 else is.finite(real)
  ultimo <- max(c(0L, which(observado)))
  pendientes <- which(seq_len(nrow(d)) > ultimo)
  resultado <- rep(NA_real_, nrow(d))
  if (!length(pendientes) || any(!is.finite(meta))) return(resultado)
  base <- if (ultimo) acumulado[ultimo] else 0
  mensual <- .presupuesto_ritmo(base, sum(meta), length(pendientes))
  resultado[pendientes] <- base + cumsum(pmax(meta[pendientes], mensual))
  resultado
}

.presupuesto_ritmo_actual <- function(d, fecha, medida, corte) {
  mes <- as.Date(format(corte, "%Y-%m-01"))
  ventana <- rev(format(seq(mes, by = "-1 month", length.out = 4)[-1L], "%Y-%m"))
  periodos <- format(fecha, "%Y-%m")
  valores <- .dp_agregar(periodos, d[[medida]], ventana)
  if (!any(is.finite(valores))) return(NA_real_)
  if (medida == "sacos") valores[is.na(valores)] <- 0
  presentes <- which(is.finite(valores))
  stats::weighted.mean(valores[presentes], presentes)
}

# Resume ejecución, meta, brecha y ritmo requerido de un valor de la dimensión.
.presupuesto_fila_dimension <- function(c, f, corte, restantes, meta_oficial = NULL,
                                        meses = 1:12, por_factura = FALSE) {
  serie <- .presupuesto_serie(c, f, meta_oficial, meses, por_factura)
  meta <- serie$meta
  meta[c("sacos", "cop")] <- meta[c("sacos", "cop")] * length(meses) / 12
  fin <- serie$anual
  al_corte <- meses <= as.integer(format(corte, "%m"))
  n <- sum(al_corte)
  acumulado <- function(x) if (n) x[n] else NA_real_
  resumen <- function(real, presupuesto, acumulado, requerido) {
    c(ejecucion = unname(real), presupuesto = unname(presupuesto),
      cumplimiento = unname(.presupuesto_razon(real, presupuesto)), brecha = unname(real - presupuesto),
      requerido = unname(requerido),
      cumplimiento_acum = unname(.presupuesto_razon(acumulado, presupuesto * n / length(meses))))
  }
  periodos <- sprintf("%02d", meses)
  c <- c[which(substr(c$mes, 6L, 7L) %in% periodos), , drop = FALSE]
  f <- f[which(substr(f$mes, 6L, 7L) %in% periodos), , drop = FALSE]
  fecha_sacos <- if (por_factura) c$fecha_factura %||% as.Date(character()) else c$creacion
  cop_minimo <- serie$meta["cop"] / 12
  unidad_al_corte <- .presupuesto_finanzas(f[which(substr(f$mes, 6L, 7L) %in% periodos[al_corte]), , drop = FALSE])
  list(sacos = resumen(fin["sacos"], meta["sacos"], acumulado(serie$mes$sacos_acum),
                       .presupuesto_ritmo_minimo(fin["sacos"], meta["sacos"], restantes,
                                                 serie$meta["sacos"] / 12)),
       cop = resumen(fin["cop"], meta["cop"], acumulado(serie$mes$cop_acum),
                     .presupuesto_ritmo_minimo(fin["cop"], meta["cop"], restantes, cop_minimo)),
       unitario = unname(c(fin[c("convertibles", "cop_valido", "tasa")], meta["unitario"], fin["unitario"])),
       margen = resumen(fin["unitario"], meta["unitario"], unidad_al_corte["unitario"], meta["unitario"]),
       ritmo_s = .presupuesto_ritmo_actual(c, fecha_sacos, "sacos", corte),
       ritmo_m = if (nrow(f %||% data.frame())) .presupuesto_ritmo_actual(f, f$periodo_financiero, "MNFCC", corte))
}
