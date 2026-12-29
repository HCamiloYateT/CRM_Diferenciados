# Rentabilidad y conciliación del PyG ----

.cierre_importes <- c(facturacion = "VR_FACTURA_COMER", llamados = "LLAM_MARG_COMER", ingresos = "ingresos_cop",
  ventas = "COSTO_VENTAS_COMER", comerciales = "gastos_comerciales_cop", financieros = "gastos_financieros_cop",
  costos = "costos_cop", calculado = "mnfcc_calculado_cop", reportado = "MNFCC")

.cierre_suma <- function(x) {
  if (is.numeric(x) && length(x) && all(is.finite(x))) sum(x) else NA_real_
}

.cierre_ratio <- function(x, base) if (isTRUE(is.finite(base) && base > 0)) x / base else NA_real_

.cierre_modelo <- function(datos, unidad = "COP") {
  tasa <- .dp_col(datos, "tasa_factura")
  peso <- .cierre_suma(.dp_col(datos, "libras_pyg"))
  factor <- switch(unidad, COP = 1, USD = 1 / suppressWarnings(as.numeric(tasa)),
                   "US¢/lb" = 100 / (suppressWarnings(as.numeric(tasa)) * peso))
  if (unidad != "COP") factor[!is.finite(factor) | factor <= 0] <- NA_real_
  valor <- vapply(.cierre_importes, function(campo) {
    x <- .dp_col(datos, campo)
    if (is.numeric(x)) .cierre_suma(x * factor) else NA_real_
  }, numeric(1), USE.NAMES = FALSE)
  names(valor) <- names(.cierre_importes)
  c(valor, bruto = unname(valor["ingresos"] - valor["ventas"]),
    diferencia = unname(valor["reportado"] - valor["calculado"]))
}

.cierre_formato <- function(x, tipo = "number", decimales = 2L) {
  if (!is.finite(x)) return("—")
  racafeShiny::racafeDetailValue(x, tipo, digits = decimales)
}

.cierre_estado <- function(m) {
  campos <- c("facturacion", "llamados", "ingresos", "ventas", "bruto", "comerciales", "financieros",
              "calculado", "reportado", "diferencia")
  etiquetas <- c("Facturación comercial", "Llamados de margen", "Ingresos netos", "Costo de ventas",
                 "Margen bruto", "Gastos comerciales", "Gastos financieros y de administración", "MNFCC calculado",
                 "MNFCC reportado en PyG", "Diferencia frente al cálculo")
  data.frame(Concepto = etiquetas, `Valor ($COP)` = unname(m[campos]), check.names = FALSE)
}

.cierre_tabla_estado <- function(m) {
  d <- .cierre_estado(m)
  tabla <- .traza_vancouver_completa(d)
  if (!inherits(tabla, "gt_tbl")) return(tabla)
  gt::tab_style(tabla, gt::cell_text(weight = "bold"),
                gt::cells_body(rows = which(d$Concepto %in% c("Ingresos netos", "Margen bruto", "MNFCC calculado",
                                                              "MNFCC reportado en PyG"))))
}

.cierre_tasa <- function(d) {
  tasa <- suppressWarnings(as.numeric(.dp_col(d, "tasa_factura")))
  peso <- suppressWarnings(as.numeric(.dp_col(d, "kilos_pyg")))
  if (!length(tasa) || any(!is.finite(tasa) | tasa <= 0 | !is.finite(peso) | peso <= 0)) return(NA_real_)
  stats::weighted.mean(tasa, peso)
}

# Gráfica de cascada desde la facturación comercial hasta el MNFCC.
.cierre_cascada <- function(m, unidad) {
  conceptos <- c("Facturación comercial", "Llamados de margen", "Ingresos netos", "Costo de ventas",
                 "Gastos comerciales", "Gastos financieros y administrativos")
  medidas <- c("absolute", "relative", "total", "relative", "relative", "relative")
  valores <- unname(m["facturacion"])
  valores <- c(valores, m["llamados"], 0, -m[c("ventas", "comerciales", "financieros")])
  if (is.finite(m["diferencia"]) && abs(m["diferencia"]) > 1e-7) {
    conceptos <- c(conceptos, "Conciliación con PyG")
    medidas <- c(medidas, "relative")
    valores <- c(valores, m["diferencia"])
  }
  titulo <- if (is.finite(m["reportado"])) "MNFCC reportado" else "MNFCC calculado"
  if (!all(is.finite(valores))) return(NULL)
  conceptos <- c(conceptos, titulo)
  # El último paso se dibuja desde cero con una barra de color propio.
  medidas <- c(medidas, "relative")
  valores <- c(valores, 0)
  if (unidad == "COP") valores <- valores / 1e6
  eje <- if (unidad == "COP") "$COP (MM)" else unidad
  if (.disponible_api("racafeGraph", "racafeWaterfallChart")) {
    p <- racafeGraph::racafeWaterfallChart(conceptos, valores, medidas, eje)
    p <- plotly::style(p, totals = list(marker = list(color = "#881F24")))
  } else {
    p <- plotly::plot_ly(x = conceptos, y = unname(valores), measure = medidas, type = "waterfall",
      increasing = list(marker = list(color = "#64748B")), decreasing = list(marker = list(color = "#DA291C")),
      totals = list(marker = list(color = "#881F24")))
  }
  p <- plotly::add_bars(p, x = titulo, y = sum(valores), width = .8,
                        marker = list(color = "#198754"), name = titulo, showlegend = FALSE, inherit = FALSE,
                        hovertemplate = "%{x}<br><b>%{y:,.2f}</b><extra></extra>")
  etiquetas <- vapply(conceptos, function(x) paste(strwrap(x, width = 17L), collapse = "<br>"), character(1))
  plotly::config(plotly::layout(p, barmode = "overlay", bargap = .2, yaxis = list(title = eje, automargin = TRUE),
    xaxis = list(title = "", type = "category", categoryorder = "array", categoryarray = conceptos,
                 tickmode = "array", tickvals = conceptos, ticktext = etiquetas, tickangle = 0, automargin = TRUE)),
                 displayModeBar = FALSE)
}

# Lista desplegable con el cierre financiero de cada lote.
.cierre_lotes <- function(d, operativos, id, descarga = NULL) {
  llaves <- .prod_id(.dp_clave_pyg(.dp_col(operativos, "sucursal")), .dp_clave_pyg(.dp_col(operativos, "lote")))
  grupos <- split(seq_len(nrow(d)), .prod_id(as.character(d$sucursal), as.character(d$lote)))
  items <- lapply(seq_along(grupos), function(i) {
    x <- d[grupos[[i]], , drop = FALSE]
    m <- .cierre_modelo(x)
    mcff <- .cierre_modelo(x, "US¢/lb")[["reportado"]]
    llave <- .prod_id(.dp_clave_pyg(x$sucursal[1L]), .dp_clave_pyg(x$lote[1L]))
    lineas <- unique(stats::na.omit(.dp_col(operativos, "PdcLin")[which(llaves == llave)]))
    linea <- if (length(lineas) == 1L) as.character(lineas) else NULL
    racafeShiny::racafeCollapsibleListItem(paste0("lote_", i), paste("Lote", x$lote[1L]),
      .cierre_tabla_estado(m),
      subtitle = .traza_campo(x, "marca_pyg"),
      description = paste(.traza_campo(data.frame(sucursal = .dp_nombre_sucursal(x$sucursal)), "sucursal"),
                          "· Factura", .traza_campo(x, "factura")),
      marker = linea, color_key = linea %||% as.character(i),
      metrics = list("Ingresos · $COP MM" = .cierre_formato(m[["ingresos"]] / 1e6),
        "Margen bruto · $COP MM" = .cierre_formato(m[["bruto"]] / 1e6),
        "MNFCC · $COP MM" = .cierre_formato(m[["reportado"]] / 1e6),
        "Sacos de 70 kg" = .cierre_formato(.cierre_suma(.dp_col(x, "kilos_pyg")) / 70),
        "Tasa · $COP/USD" = .cierre_formato(.cierre_tasa(x)), "MCFF · US¢/lb" = .cierre_formato(mcff)))
  })
  racafeShiny::racafeItemList(id, items, "Rentabilidad por lote", subtitle = paste(length(items), "lotes en PyG"),
                              download = descarga)
}
