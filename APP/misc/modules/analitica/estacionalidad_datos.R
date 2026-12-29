# Estacionalidad y pronóstico de sacos: cálculo ----

.sea_meses <- .etiquetas_mes_crm(sprintf("2000-%02d", 1:12))

# Suma de sacos por fila (cliente o grupo) y mes, sin meses faltantes. Las devoluciones restan.
.sea_matriz <- function(filas, meses, sacos, calendario) {
  x <- tapply(sacos, list(filas, factor(meses, calendario)), sum, na.rm = TRUE, default = 0)
  matrix(x, nrow(x), dimnames = unname(dimnames(x)))
}

# Último mes terminado a la fecha de corte.
.sea_cerrado <- function(corte) {
  inicio <- as.Date(format(corte, "%Y-%m-01"))
  terminado <- format(corte + 1, "%Y-%m") != format(corte, "%Y-%m")
  if (terminado) inicio else seq(inicio, by = "-1 month", length.out = 2L)[2L]
}
.sea_calendario <- function(desde, hasta) format(seq(desde, hasta, by = "month"), "%Y-%m")

# Años con los 12 meses dentro de la historia.
.sea_completos <- function(meses) {
  n <- table(substr(meses, 1L, 4L))
  names(n)[n == 12L]
}

# Perfil de un año típico: índice = 12 × sacos del mes ÷ total del año, promediado entre años completos.
.sea_indices <- function(y, meses) {
  anios <- .sea_completos(meses)
  m <- vapply(anios, function(a) as.numeric(y[substr(meses, 1L, 4L) == a]), numeric(12L))
  m <- matrix(m, 12L, dimnames = list(.sea_meses, anios))
  m[, colSums(m) > 0, drop = FALSE]
}
.sea_perfil <- function(y, meses) {
  m <- .sea_indices(y, meses)
  if (!ncol(m)) return(NULL)
  i <- 12 * sweep(m, 2L, colSums(m), "/")
  data.frame(Mes = .sea_meses, Promedio = rowMeans(m), Mediana = apply(m, 1L, stats::median),
             Desviacion = if (ncol(m) > 1L) apply(m, 1L, stats::sd) else NA_real_, Participacion = rowMeans(i) / 12,
             Indice = rowMeans(i), Minimo = apply(i, 1L, min), Maximo = apply(i, 1L, max),
             Altos = rowSums(i > 1), Anios = ncol(m), row.names = NULL)
}

# Parte de la variación que explica la época del año (0 a 1), sin la tendencia. Necesita tres años.
.sea_fuerza <- function(y) {
  if (length(y) < 36L || stats::sd(y) == 0) return(NA_real_)
  x <- stats::stl(stats::ts(y, frequency = 12), "periodic", robust = TRUE)$time.series
  max(0, 1 - stats::var(x[, "remainder"]) / stats::var(x[, "remainder"] + x[, "seasonal"]))
}

# Pronóstico ----

# Cada candidato recibe la serie mensual y el número de meses, y entrega los valores esperados.
.sea_serie <- function(y) stats::ts(y, frequency = 12)
.sea_candidatos <- list(
  `Último mes` = function(y, h) rep(utils::tail(y, 1L), h),
  `Promedio de 3 meses` = function(y, h) rep(mean(utils::tail(y, 3L)), h),
  `Promedio de 12 meses` = function(y, h) rep(mean(utils::tail(y, 12L)), h),
  `Mismo mes del año anterior` = function(y, h) utils::tail(y, 12L)[(seq_len(h) - 1L) %% 12L + 1L],
  `Demanda intermitente` = function(y, h) {
    probabilidad <- mean(y > 0)
    tamano <- mean(y[y > 0])
    for (v in y) {
      probabilidad <- probabilidad + 0.1 * ((v > 0) - probabilidad)
      if (v > 0) tamano <- tamano + 0.1 * (v - tamano)
    }
    rep(probabilidad * tamano, h)
  },
  `Suavizado exponencial` = function(y, h) {
    forecast::forecast(forecast::ets(.sea_serie(y), damped = FALSE), h = h)$mean
  },
  `Descomposición y suavizado` = function(y, h) forecast::stlf(.sea_serie(y), h = h)$mean,
  # Búsqueda corta de órdenes: la completa tarda varias veces más y se repite en cada corte.
  `Autorregresivo estacional` = function(y, h) {
    modelo <- forecast::auto.arima(.sea_serie(y), approximation = TRUE, max.p = 2, max.q = 2, max.order = 3)
    forecast::forecast(modelo, h = h)$mean
  })

# Candidatos según la historia y los meses sin compras. Los modelos completos solo se usan para una serie a la vez.
.sea_elegibles <- function(y, completos) {
  n <- length(y)
  c("Último mes", "Promedio de 3 meses", if (n >= 12L) "Promedio de 12 meses",
    if (n >= 24L) "Mismo mes del año anterior", if (mean(y <= 0) > 0.25 && any(y > 0)) "Demanda intermitente",
    if (completos && n >= 24L) "Suavizado exponencial",
    if (completos && n >= 36L) c("Descomposición y suavizado", "Autorregresivo estacional"))
}

# Un modelo que no se puede ajustar queda por fuera de la comparación.
.sea_calcular <- function(modelo, y, h) {
  x <- tryCatch(suppressWarnings(as.numeric(.sea_candidatos[[modelo]](y, h))), error = function(e) rep(NA_real_, h))
  pmax(0, x)
}

# Compara los candidatos en cortes pasados, cada uno con lo conocido entonces, y pronostica con el de menor error.
# Las bandas salen de esos errores: la del acumulado usa errores acumulados, porque los de meses seguidos se parecen.
.sea_pronosticar <- function(y, h, completos = TRUE) {
  y <- as.numeric(y)
  n <- length(y)
  modelos <- .sea_elegibles(y, completos)
  # Hasta 8 cortes que dejen 12 meses para ajustar y todo el horizonte para comparar.
  cortes <- if (n - h >= 12L) seq(max(12L, n - h - 7L), n - h) else integer()
  errores <- lapply(stats::setNames(nm = modelos), function(modelo) {
    vapply(cortes, function(o) {
      if (!modelo %in% .sea_elegibles(y[seq_len(o)], completos)) return(rep(NA_real_, h))
      .sea_calcular(modelo, y[seq_len(o)], h) - y[o + seq_len(h)]
    }, numeric(h))
  })
  errores <- lapply(errores, matrix, nrow = h)
  mae <- vapply(errores, function(e) if (length(e) && !anyNA(e)) mean(abs(e)) else NA_real_, numeric(1))
  # Sin cortes para comparar se usa el promedio más largo disponible.
  elegido <- if (any(is.finite(mae))) names(which.min(mae)) else
    intersect(c("Promedio de 12 meses", "Promedio de 3 meses"), modelos)[1L]
  punto <- .sea_calcular(elegido, y, h)
  e <- errores[[elegido]]
  if (!length(e) || anyNA(e)) e <- matrix(NA_real_, h, 1L)
  ancho <- function(x) cummax(1.2816 * sqrt(rowMeans(x^2)))
  acumulado <- matrix(apply(e, 2L, cumsum), h)
  reales <- vapply(cortes, function(o) y[o + seq_len(h)], numeric(h))
  # Cobertura: cada corte se compara con una banda hecha con los demás.
  dentro <- if (ncol(e) > 2L) vapply(seq_len(ncol(e)), function(i) {
    mean(abs(e[, i]) <= ancho(e[, -i, drop = FALSE]))
  }, numeric(1)) else NA_real_
  escala <- if (n > 12L) mean(abs(diff(y, 12L))) else NA_real_
  tabla <- data.frame(Modelo = modelos, MAE = mae,
    WAPE = .presupuesto_razon(vapply(errores, function(x) sum(abs(x)), numeric(1)), sum(abs(reales))),
    MASE = .presupuesto_razon(mae, escala),
    Sesgo = .presupuesto_razon(vapply(errores, sum, numeric(1)), sum(abs(reales))), row.names = NULL)
  tabla[!is.finite(tabla$MAE), c("WAPE", "MASE", "Sesgo")] <- NA_real_
  list(modelo = elegido, punto = punto, banda = ancho(e), banda_acumulada = ancho(acumulado),
       comparacion = tabla[order(tabla$MAE), , drop = FALSE], cobertura = mean(dentro), cortes = length(cortes),
       error = tabla$WAPE[tabla$Modelo == elegido])
}

# Pronóstico de cada cliente, llevado a que la suma sea la del total. Los descartados quedan en cero.
.sea_por_cliente <- function(matriz, total, h, descartados) {
  filas <- lapply(rownames(matriz), function(cliente) {
    y <- matriz[cliente, ]
    y <- y[which(y != 0)[1L]:length(y)]
    fuera <- cliente %in% descartados
    p <- if (!fuera) .sea_pronosticar(y, h, completos = FALSE)
    data.frame(PerCod = cliente, Historia = length(y), ConVentas = sum(y > 0), Modelo = if (fuera) "Descartado" else
      p$modelo, Error = if (fuera) NA_real_ else p$error, Banda = if (fuera) 0 else p$banda_acumulada[h],
      Previsto = I(matrix(if (fuera) rep(0, h) else p$punto, 1L)))
  })
  x <- do.call(rbind, filas)
  suma <- colSums(x$Previsto)
  # Si nadie tiene pronóstico en un mes, ese mes no se reparte.
  factor <- replace(.presupuesto_razon(total, suma), suma == 0, 0)
  x$Previsto <- I(sweep(unclass(x$Previsto), 2L, factor, "*"))
  x$Banda <- x$Banda * .presupuesto_razon(sum(total), sum(suma))
  x
}

.sea_calidad <- function(error) {
  x <- c("Buena", "Aceptable", "Baja")[findInterval(error, c(0, 0.3, 0.6))]
  ifelse(is.na(x), "Sin validar", x)
}
