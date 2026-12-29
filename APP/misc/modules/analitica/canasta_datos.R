# Canasta de productos: cálculo ----

.can_unidades <- c("Cliente y mes" = "mes", "Cliente y trimestre" = "trimestre", "Cliente y período" = "periodo",
                   "Cliente y día" = "dia", "Pedido" = "pedido", "Factura" = "factura")

# Movimientos por línea con el producto elegido. Por factura se usan los cierres del PyG; en las demás unidades, los
# pedidos vigentes con el margen de sus cierres. `cerrados` son los sacos que ya tienen margen.
.can_movimientos <- function(base, unidad, nivel) {
  d <- base$contratos
  f <- base$financiero
  if (is.null(d)) return(NULL)
  if (unidad == "factura") {
    if (is.null(f)) return(NULL)
    i <- match(f$llave, d$llave)
    x <- data.frame(clave = as.character(f$factura), PerCod = d$PerCod[i], fecha = f$fecha, producto = d[[nivel]][i],
                    sacos = f$sacos_cierre, margen = f$MNFCC, cerrados = f$sacos_cierre, .ana_centavos(f))
    return(x[!is.na(i), , drop = FALSE])
  }
  sumar <- function(x) if (is.null(f)) NA_real_ else .dp_agregar(f$llave, x, d$llave)
  margen <- sumar(f$MNFCC)
  data.frame(clave = d$pedido_id, PerCod = d$PerCod, fecha = d$creacion, producto = d[[nivel]], sacos = d$sacos,
             margen = margen, cerrados = ifelse(is.na(margen), NA, d$sacos),
             if (is.null(f)) data.frame(cop = NA_real_, base = NA_real_) else lapply(.ana_centavos(f), sumar))
}

# Un renglón por canasta y producto con sacos positivos, dentro del período.
.can_canastas <- function(x, unidad, desde, hasta) {
  x <- x[which(x$fecha >= desde & x$fecha <= hasta & !is.na(x$PerCod) & !is.na(x$producto)), , drop = FALSE]
  tiempo <- switch(unidad, mes = .historico_periodo(x$fecha, "mes"),
                   trimestre = .historico_periodo(x$fecha, "trimestre"), dia = as.character(x$fecha),
                   periodo = rep("", nrow(x)))
  x$canasta <- if (is.null(tiempo)) x$clave else paste(x$PerCod, tiempo, sep = "|")
  d <- dplyr::summarise(dplyr::group_by(x, canasta, PerCod, producto), fecha = max(fecha),
                        sacos = sum(sacos, na.rm = TRUE), margen = sum(margen, na.rm = TRUE),
                        cerrados = sum(cerrados, na.rm = TRUE), cop = sum(cop, na.rm = TRUE),
                        base = sum(base, na.rm = TRUE), .groups = "drop")
  as.data.frame(d[d$sacos > 0, , drop = FALSE])
}

# Medidas de una asociación a partir de sus conteos.
.can_medidas <- function(n, a, b, ab) {
  data.frame(Soporte = .presupuesto_razon(ab, n), Confianza = .presupuesto_razon(ab, a),
             Lift = .presupuesto_razon(ab * n, a * b), Leverage = .presupuesto_razon(ab, n) -
               .presupuesto_razon(a, n) * .presupuesto_razon(b, n))
}

# Canastas que tienen todos los productos indicados.
.can_con <- function(d, productos) {
  Reduce(intersect, lapply(productos, function(x) unique(d$canasta[d$producto == x])), unique(d$canasta))
}

# Reglas con un solo consecuente y hasta tres productos. `limites` trae soporte, confianza, lift, canastas y clientes.
.can_reglas <- function(d, limites, previas = d[0, ]) {
  productos <- sort(unique(d$producto))
  cestas <- unique(d$canasta)
  if (length(productos) < 2L || length(cestas) < limites$canastas) return(NULL)
  membresia <- data.frame(Cesta = match(d$canasta, cestas), Item = match(d$producto, productos))
  modelo <- racafeForecast::ConjuntosFrecuentes(membresia, seq_along(cestas), limites$soporte, limites$canastas, 3L)
  r <- racafeForecast::ReglasAsociacion(modelo, limites$confianza, limites$lift)
  r <- r[!grepl(",", r$Consecuente) & r$Lift > limites$lift, , drop = FALSE]
  if (!nrow(r)) return(NULL)
  de_canasta <- d$PerCod[match(cestas, d$canasta)]
  antes <- list(n = length(unique(previas$canasta)))
  filas <- lapply(seq_len(nrow(r)), function(i) {
    a <- productos[as.integer(strsplit(r$Antecedente[i], ",")[[1L]])]
    b <- productos[as.integer(r$Consecuente[i])]
    x <- d[d$canasta %in% .can_con(d, c(a, b)), , drop = FALSE]
    xa <- x[x$producto %in% a, , drop = FALSE]
    xb <- x[x$producto == b, , drop = FALSE]
    compran_a <- unique(d$PerCod[d$canasta %in% .can_con(d, a)])
    previo <- .can_medidas(antes$n, length(.can_con(previas, a)), length(.can_con(previas, b)),
                           length(.can_con(previas, c(a, b))))
    data.frame(Antecedente = paste(a, collapse = " + "), Consecuente = b, Canastas = r$CestasAmbos[i],
      Clientes = length(unique(x$PerCod)), .can_medidas(modelo$n, r$CestasAntecedente[i], r$CestasConsecuente[i],
                                                        r$CestasAmbos[i]), ValorQ = r$Qvalor[i],
      SacosA = sum(xa$sacos), SacosB = sum(xb$sacos), Sacos = sum(xa$sacos) + sum(xb$sacos), MargenA = sum(xa$margen),
      MargenB = sum(xb$margen), Margen = sum(xa$margen) + sum(xb$margen),
      MargenLibra = .presupuesto_razon(sum(xa$cop) + sum(xb$cop), sum(xa$base) + sum(xb$base)),
      Relacion = .presupuesto_razon(sum(xb$sacos), sum(xa$sacos)),
      Potenciales = length(setdiff(compran_a, d$PerCod[d$producto == b])), LiftPrevio = previo$Lift,
               Productos = I(list(a)))
  })
  r <- do.call(rbind, filas)
  r <- r[r$Clientes >= limites$clientes, , drop = FALSE]
  if (!nrow(r)) return(NULL)
  r$LiftMinimo <- .can_remuestreo(d, r)
  r$Estado <- ifelse(r$LiftMinimo <= 1, "Por confirmar",
                     ifelse(is.na(r$LiftPrevio), "Nueva", ifelse(r$LiftPrevio > 1, "Consolidada", "Emergente")))
  r <- r[order(-r$Lift, -r$Confianza), , drop = FALSE]
  data.frame(Regla = seq_len(nrow(r)), Nombre = paste(r$Antecedente, "→", r$Consecuente), r, row.names = NULL)
}

# Lift que se supera en el 95 % de 300 muestras de clientes. Se sortean clientes completos porque las canastas de uno
# mismo se parecen entre sí.
.can_remuestreo <- function(d, reglas) {
  cestas <- unique(d$canasta)
  cliente <- factor(d$PerCod[match(cestas, d$canasta)])
  contar <- function(productos) as.vector(table(cliente[cestas %in% .can_con(d, productos)]))
  n <- as.vector(table(cliente))
  pesos <- shiny::repeatable(function() stats::rmultinom(300L, length(n), rep(1, length(n))), seed = 7L)()
  total <- function(x) drop(crossprod(pesos, x))
  vapply(seq_len(nrow(reglas)), function(i) {
    a <- reglas$Productos[[i]]
    b <- reglas$Consecuente[i]
    lift <- .can_medidas(total(n), total(contar(a)), total(contar(b)), total(contar(c(a, b))))$Lift
    unname(stats::quantile(replace(lift, is.na(lift), 0), 0.05))
  }, numeric(1))
}

# Portafolio ----

# Penetración, volumen y margen de cada producto.
.can_productos <- function(d) {
  clientes <- length(unique(d$PerCod))
  x <- dplyr::summarise(dplyr::group_by(d, Producto = producto), Clientes = dplyr::n_distinct(PerCod),
                        Canastas = dplyr::n(), Sacos = sum(sacos), Margen = sum(margen), cerrados = sum(cerrados),
                        MargenLibra = .presupuesto_razon(sum(cop), sum(base)), .groups = "drop")
  x$Parte <- .presupuesto_razon(x$Clientes, clientes)
  as.data.frame(x)
}

# Un renglón por cliente con su portafolio.
.can_clientes <- function(d) {
  x <- dplyr::summarise(dplyr::group_by(d, PerCod), Productos = dplyr::n_distinct(producto),
                        Portafolio = paste(sort(unique(producto)), collapse = ", "),
                        Canastas = dplyr::n_distinct(canasta), Ultima = max(fecha), Sacos = sum(sacos),
                        Margen = sum(margen), cop = sum(cop), base = sum(base), .groups = "drop")
  x$MargenLibra <- .presupuesto_razon(x$cop, x$base)
  x$Diversidad <- .can_diversidad[findInterval(x$Productos, c(1, 2, 3, 5))]
  as.data.frame(x)
}
.can_diversidad <- c("Monoproducto (1)", "Baja (2)", "Media (3 a 4)", "Alta (5 o más)")

.can_diversificacion <- function(clientes) {
  x <- .prosp_agrupar(clientes, clientes$Diversidad, function(d) {
    data.frame(Clientes = nrow(d), Parte = nrow(d) / nrow(clientes), Sacos = sum(d$Sacos), Margen = sum(d$Margen),
               MargenLibra = .presupuesto_razon(sum(d$cop), sum(d$base)), Canastas = mean(d$Canastas))
  })
  x[order(match(x$Grupo, c(.can_diversidad, "TOTAL"))), , drop = FALSE]
}

# Matriz de los productos principales. En la diagonal va la magnitud de cada uno; en confianza y lift queda vacía.
.can_matriz <- function(d, medida, productos, minimo) {
  n <- length(unique(d$canasta))
  propias <- lapply(stats::setNames(nm = productos), function(x) .can_con(d, x))
  valor <- function(a, b) {
    juntas <- intersect(propias[[a]], propias[[b]])
    if (medida %in% c("Confianza", "Lift")) {
      if (a == b) return(NA_real_)
      if (length(juntas) < minimo) return(-Inf)
      return(.can_medidas(n, length(propias[[a]]), length(propias[[b]]), length(juntas))[[medida]])
    }
    x <- d[d$canasta %in% juntas & d$producto %in% c(a, b), , drop = FALSE]
    switch(medida, Canastas = length(juntas), Clientes = length(unique(x$PerCod)), Soporte = length(juntas) / n,
           Sacos = sum(x$sacos), Margen = sum(x$margen) / 1e6)
  }
  m <- vapply(productos, function(b) vapply(productos, valor, numeric(1), b), numeric(length(productos)))
  matrix(m, length(productos), dimnames = list(productos, productos))
}

# Medidas de una regla en cada mes o trimestre.
.can_evolucion <- function(movimientos, unidad, grano, hasta, a, b) {
  tipo <- if (grano == "mes") "month" else "quarter"
  inicio <- lubridate::floor_date(hasta, tipo)
  desde <- rev(seq(inicio, by = if (grano == "mes") "-1 month" else "-3 months", length.out = 9L))[-1L]
  filas <- lapply(seq_along(desde), function(i) {
    fin <- if (i < length(desde)) desde[i + 1L] - 1 else hasta
    d <- .can_canastas(movimientos, unidad, desde[i], fin)
    juntas <- .can_con(d, c(a, b))
    x <- d[d$canasta %in% juntas & d$producto %in% c(a, b), , drop = FALSE]
    data.frame(Grupo = .historico_periodo(desde[i], grano), Canastas = length(juntas),
               Clientes = length(unique(x$PerCod)), .can_medidas(length(unique(d$canasta)), length(.can_con(d, a)),
                                                                 length(.can_con(d, b)), length(juntas)),
               Sacos = sum(x$sacos), Margen = sum(x$margen))
  })
  x <- do.call(rbind, filas)
  if (grano == "mes") x$Grupo <- .etiquetas_mes_crm(x$Grupo)
  x
}

# Oportunidades ----

# Cliente y producto que se le puede ofrecer, sin repetir: si varias reglas llevan al mismo, queda la de más confianza.
# `todo` es la historia completa, para separar a quien nunca lo compró de quien dejó de comprarlo.
.can_oportunidades <- function(d, reglas, todo, clientes, adopcion) {
  if (is.null(reglas)) return(NULL)
  unitario <- .can_productos(d)
  filas <- lapply(seq_len(nrow(reglas)), function(i) {
    a <- reglas$Productos[[i]]
    b <- reglas$Consecuente[i]
    con_a <- unique(d$PerCod[d$canasta %in% .can_con(d, a)])
    faltan <- intersect(setdiff(con_a, d$PerCod[d$producto == b]), clientes$PerCod[clientes$gestionable])
    if (!length(faltan)) return(NULL)
    x <- d[d$PerCod %in% faltan & d$producto %in% a, , drop = FALSE]
    propia <- clientes$region[match(faltan, clientes$PerCod)]
    regiones <- clientes$region[clientes$PerCod %in% d$PerCod[d$canasta %in% .can_con(d, c(a, b))]]
    sacos <- .ana_sumar(x$PerCod, x$sacos, faltan)
    data.frame(PerCod = faltan, Origen = reglas$Antecedente[i], Recomendado = b, Regla = reglas$Regla[i],
      Confianza = reglas$Confianza[i], Lift = reglas$Lift[i], Soporte = reglas$Soporte[i],
      SacosOrigen = sacos, MargenOrigen = .ana_sumar(x$PerCod, x$margen, faltan),
      SacosRef = sacos * reglas$Relacion[i] * adopcion, MismaRegion = ifelse(propia %in% regiones, "Sí", "No"),
      Historia = ifelse(faltan %in% todo$PerCod[which(todo$producto == b & todo$sacos > 0)], "Dejó de comprarlo",
                        "Nunca lo compró"))
  })
  x <- do.call(rbind, filas)
  if (is.null(x)) return(NULL)
  por_saco <- .presupuesto_razon(unitario$Margen, unitario$cerrados)
  x$MargenRef <- x$SacosRef * por_saco[match(x$Recomendado, unitario$Producto)]
  x <- x[order(-x$Confianza, -x$Lift), , drop = FALSE]
  x <- x[!duplicated(x[c("PerCod", "Recomendado")]), , drop = FALSE]
  rownames(x) <- NULL
  x
}

.can_resumen_oportunidades <- function(x, claves) {
  d <- dplyr::summarise(dplyr::group_by(x, dplyr::across(dplyr::all_of(claves))),
    Clientes = dplyr::n_distinct(PerCod), Nunca = sum(Historia == "Nunca lo compró"),
    Confianza = max(Confianza), Lift = max(Lift), SacosOrigen = sum(SacosOrigen), MargenOrigen = sum(MargenOrigen),
    SacosRef = sum(SacosRef), MargenRef = .presupuesto_suma(MargenRef), .groups = "drop")
  as.data.frame(d[order(-d$Clientes, -d$Confianza), , drop = FALSE])
}
