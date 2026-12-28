# Banderas y cohortes ----

.bandera_pais <- function(iso) {
  if (length(iso) != 1L || is.na(iso) || !grepl("^[A-Z]{2}$", iso)) return(NULL)
  tags$img(src = paste0(.url_banderas, "/", tolower(iso), ".svg"), alt = "",
           width = 24, height = 18, loading = "lazy")
}

.cohortes_operacion <- function(primeros, pedidos) {
  if (is.null(primeros) || is.null(pedidos) || !nrow(primeros)) return(NULL)
  d <- pedidos[which(!is.na(pedidos$fecha_creacion) & pedidos$PerCod %in% primeros$PerCod), , drop = FALSE]
  pos <- match(d$PerCod, primeros$PerCod)
  d$cohorte <- primeros$cohorte[pos]
  d$mes <- format(d$fecha_creacion, "%Y-%m")
  d <- d[which(d$mes >= d$cohorte), , drop = FALSE]
  denominador <- table(primeros$cohorte)
  filas <- lapply(split(d, paste(d$cohorte, d$mes)), function(x) {
    clientes <- length(unique(x$PerCod))
    data.frame(Cohorte = x$cohorte[1L], Mes = x$mes[1L], Clientes = clientes,
               RetencionPct = 100 * clientes / denominador[[x$cohorte[1L]]], Pedidos = nrow(x),
               Frecuencia = nrow(x) / clientes, Sacos = .dp_suma(x$sacos))
  })
  do.call(rbind, filas)
}
