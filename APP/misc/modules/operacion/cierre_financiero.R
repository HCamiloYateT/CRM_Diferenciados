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
  data.frame(Concepto = etiquetas, `Valor (COP)` = unname(m[campos]),
    `% ingresos netos` = vapply(m[campos], function(x) .cierre_formato(.cierre_ratio(x, m[["ingresos"]]), "percent"),
                                 character(1)), check.names = FALSE)
}

.cierre_tabla_estado <- function(m) {
  d <- .cierre_estado(m)
  tabla <- .traza_vancouver_completa(d)
  if (!inherits(tabla, "gt_tbl")) return(tabla)
  gt::tab_style(tabla, gt::cell_text(weight = "bold"),
    gt::cells_body(rows = which(d$Concepto %in% c("Ingresos netos", "Margen bruto", "MNFCC calculado",
                                                 "MNFCC reportado en PyG"))))
}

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
  medidas <- c(medidas, "total")
  valores <- c(valores, 0)
  if (unidad == "COP") valores <- valores / 1e6
  eje <- if (unidad == "COP") "Millones de COP" else unidad
  if (.disponible_api("racafeGraph", "racafeWaterfallChart")) {
    return(racafeGraph::racafeWaterfallChart(conceptos, valores, medidas, eje))
  }
  p <- plotly::plot_ly(x = conceptos, y = unname(valores), measure = medidas, type = "waterfall",
    decreasing = list(marker = list(color = "#DA291C")), totals = list(marker = list(color = "#25658A")))
  plotly::config(plotly::layout(p, yaxis = list(title = eje), xaxis = list(title = "", automargin = TRUE)),
                 displayModeBar = FALSE)
}

.cierre_composicion <- function(m) {
  valores <- m[c("ventas", "comerciales", "financieros", "calculado")]
  if (any(!is.finite(valores)) || any(valores < 0) || sum(valores) <= 0) return(NULL)
  p <- plotly::plot_ly(labels = c("Costo de ventas", "Gastos comerciales", "Gastos financieros y administrativos",
    "Margen financiero calculado"), values = unname(valores), type = "pie", hole = .65, sort = FALSE,
    marker = list(colors = c("#64748B", "#94A3B8", "#CBD5E1", "#198754")),
    textinfo = "none", hovertemplate = "%{label}<br>COP %{value:,.2f} · %{percent}<extra></extra>")
  plotly::config(plotly::layout(p, legend = list(orientation = "h"),
    annotations = list(list(x = .5, y = .5, showarrow = FALSE,
      text = .cierre_formato(.cierre_ratio(m[["calculado"]], m[["ingresos"]]), "percent")))), displayModeBar = FALSE)
}

.cierre_productos <- function(d, indicador) {
  marca <- trimws(as.character(.dp_col(d, "marca_pyg")))
  marca[is.na(marca) | !nzchar(marca)] <- "Producto sin identificar"
  grupos <- split(seq_len(nrow(d)), marca)
  pedido <- .cierre_modelo(d)
  valores <- vapply(grupos, function(i) {
    x <- d[i, , drop = FALSE]
    m <- .cierre_modelo(x)
    switch(indicador, bruto = m[["bruto"]], mnfcc = m[["reportado"]],
      mcff = .cierre_modelo(x, "US¢/lb")[["reportado"]],
      contribucion = if (isTRUE(is.finite(pedido[["reportado"]]) && pedido[["reportado"]] != 0)) {
        m[["reportado"]] / pedido[["reportado"]]
      } else NA_real_)
  }, numeric(1))
  etiqueta <- switch(indicador, bruto = "Margen bruto (COP)", mnfcc = "MNFCC (COP)",
                    mcff = "MCFF (US¢/lb)", contribucion = "Contribución al MNFCC")
  tabla <- data.frame(Producto = names(valores), valor = unname(valores))
  if (indicador == "bruto") tabla[["Margen bruto %"]] <- vapply(grupos, function(i) {
    m <- .cierre_modelo(d[i, , drop = FALSE])
    .cierre_formato(.cierre_ratio(m[["bruto"]], m[["ingresos"]]), "percent")
  }, character(1))
  names(tabla)[2] <- etiqueta
  tabla
}

.cierre_lotes <- function(d, id, descarga = NULL) {
  grupos <- split(seq_len(nrow(d)), .prod_id(as.character(d$sucursal), as.character(d$lote)))
  items <- lapply(seq_along(grupos), function(i) {
    x <- d[grupos[[i]], , drop = FALSE]
    m <- .cierre_modelo(x)
    mcff <- .cierre_modelo(x, "US¢/lb")[["reportado"]]
    racafeShiny::racafeCollapsibleListItem(paste0("lote_", i), paste("Lote", x$lote[1L]),
      .cierre_tabla_estado(m),
      subtitle = .traza_campo(x, "marca_pyg"),
      description = paste(.traza_campo(data.frame(sucursal = .dp_nombre_sucursal(x$sucursal)), "sucursal"),
                          "· Factura", .traza_campo(x, "factura")),
      metrics = list("Ingresos · M COP" = .cierre_formato(m[["ingresos"]] / 1e6),
        "Costo de ventas · M COP" = .cierre_formato(m[["ventas"]] / 1e6),
        "Margen bruto · M COP" = .cierre_formato(m[["bruto"]] / 1e6),
        "Margen bruto %" = .cierre_formato(.cierre_ratio(m[["bruto"]], m[["ingresos"]]), "percent"),
        "MNFCC · M COP" = .cierre_formato(m[["reportado"]] / 1e6), "MCFF · US¢/lb" = .cierre_formato(mcff)))
  })
  racafeShiny::racafeItemList(id, items, "Rentabilidad por lote", subtitle = paste(length(items), "lotes en PyG"),
    download = descarga)
}
