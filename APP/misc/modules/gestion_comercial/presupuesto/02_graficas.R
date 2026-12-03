# Gráficas de ejecución presupuestal ----

.presupuesto_plot <- function(p, ejes) {
  tema <- if (.disponible_api("racafeGraph", "tema_racafe_plotly")) racafeGraph::tema_racafe_plotly()
  p <- do.call(plotly::layout, c(list(p = p), utils::modifyList(tema %||% list(), ejes)))
  plotly::config(p, displayModeBar = FALSE)
}

.presupuesto_grafica <- function(d, prefijo, medida, acumulado, finanzas) {
  meta <- d[[paste0(prefijo, "_meta")]]
  real <- d[[paste0(prefijo, "_real")]]
  porcentaje <- d[[paste0(prefijo, "_pct")]]
  validate(need(any(is.finite(c(meta, real))), "Sin registros disponibles para esta medida."))
  color_real <- "#DA291C"
  color_meta <- "#48515A"
  base <- if (medida == "cop") 1e6 else 1
  tooltip <- vapply(seq_len(nrow(d)), function(i) {
    texto <- paste0(d$Mes[i], "<br>Presupuesto: ", .presupuesto_formato(meta[i]),
                    "<br>Ejecución: ", .presupuesto_formato(real[i]),
                    "<br>Cumplimiento: ", .presupuesto_formato(porcentaje[i], "percent"))
    if (medida != "sacos") {
      texto <- paste0(texto, "<br>Sacos válidos: ", .presupuesto_formato(finanzas$convertibles[i]),
        "<br>Tasa factura: ", .presupuesto_formato(finanzas$tasa[i]), " COP/USD",
        "<br>MNFCC convertible: ", .presupuesto_formato(finanzas$cop_valido[i], "currency"),
        "<br>Cobertura financiera: ", .presupuesto_formato(finanzas$cobertura_financiera[i], "percent"),
        "<br>Cobertura conversión: ", .presupuesto_formato(finanzas$cobertura_conversion[i], "percent"))
    }
    texto
  }, character(1))
  meses <- seq_len(nrow(d))
  p <- plotly::plot_ly()
  agregar <- function(p, y, nombre, color, linea, discontinua = FALSE) {
    if (!any(is.finite(y))) return(p)
    ids <- if (linea) meses else which(is.finite(y))
    valores <- y[ids] / base
    if (linea) {
      plotly::add_trace(p, x = meses[ids], y = valores, type = "scatter", mode = "lines",
        name = nombre, hovertext = tooltip[ids], hovertemplate = "%{hovertext}<extra></extra>",
        line = list(color = color, dash = if (discontinua) "dash" else "solid"), connectgaps = FALSE)
    } else {
      plotly::add_bars(p, x = meses[ids], y = valores, name = nombre, marker = list(color = color),
        hovertext = tooltip[ids], hovertemplate = "%{hovertext}<extra></extra>", textposition = "none")
    }
  }
  p <- agregar(p, meta, "Presupuesto", color_meta, acumulado || medida == "unitario", discontinua = TRUE)
  p <- agregar(p, real, "Ejecución", color_real, acumulado)
  .presupuesto_plot(p, list(barmode = "group", legend = list(orientation = "h", y = -0.2),
    xaxis = list(title = "", type = "linear", tickmode = "array", tickvals = meses, ticktext = d$Mes,
                 range = c(0.5, length(meses) + 0.5)),
    yaxis = list(title = if (medida == "cop") "Millones de COP" else .presupuesto_medidas[[medida]],
                 zeroline = TRUE)))
}

.presupuesto_cuadrantes <- function(filas, medida) {
  filas <- head(filas, -1L)
  series <- lapply(filas, function(fila) fila[[medida]])
  extraer <- function(i) vapply(series, `[[`, numeric(1), i)
  x <- 100 * extraer(6L)
  y <- 100 * extraer(10L)
  meta <- extraer(8L)
  indices <- which(is.finite(x) & is.finite(y) & is.finite(meta) & meta > 0)
  validate(need(length(indices) > 0L, "Sin metas comparables para mostrar los cuadrantes."))
  clase <- (x[indices] >= 100) + 2L * (y[indices] >= 100)
  color <- c("#DA291C", "#D8A145", "#627284", "#198754")[clase + 1L]
  texto <- paste0(htmltools::htmlEscape(names(filas)[indices]), "<br>Meta anual: ",
    vapply(meta[indices], .presupuesto_formato, character(1)), "<br>Ejecución anual: ",
    vapply(extraer(9L)[indices], .presupuesto_formato, character(1)), "<br>Brecha acumulada: ",
    vapply(extraer(7L)[indices], .presupuesto_formato, character(1)))
  p <- plotly::plot_ly(x = x[indices], y = y[indices], text = texto, type = "scatter", mode = "markers",
    hovertemplate = "%{text}<br>Acumulado: %{x:.1f}%<br>Anual: %{y:.1f}%<extra></extra>",
    marker = list(size = meta[indices], sizemode = "area", sizemin = 7, color = color,
                  sizeref = 2 * max(meta[indices]) / 38^2))
  linea <- list(type = "line", line = list(color = "#6B7280", dash = "dot"))
  formas <- list(c(linea, list(x0 = 100, x1 = 100, y0 = 0, y1 = 1, yref = "paper")),
                 c(linea, list(y0 = 100, y1 = 100, x0 = 0, x1 = 1, xref = "paper")))
  limites_x <- range(c(0, 115, x[indices]))
  limites_y <- range(c(0, 115, y[indices]))
  corte_x <- c(limites_x[1], 100, limites_x[2])
  corte_y <- c(limites_y[1], 100, limites_y[2])
  fondos <- lapply(0:3, function(i) {
    ix <- i %% 2L + 1L
    iy <- i %/% 2L + 1L
    list(type = "rect", x0 = corte_x[ix], x1 = corte_x[ix + 1L], y0 = corte_y[iy], y1 = corte_y[iy + 1L],
         layer = "below", fillcolor = c("#FCF0EF", "#FFF5DC", "#EEF2F6", "#E8F5ED")[i + 1L],
         line = list(width = 0))
  })
  .presupuesto_plot(p, list(shapes = c(fondos, formas), showlegend = FALSE,
    xaxis = list(title = "Cumplimiento acumulado (%)", range = limites_x),
    yaxis = list(title = "Cumplimiento anual (%)", range = limites_y)))
}

.presupuesto_bullet <- function(filas, medida) {
  filas <- head(filas, -1L)
  posiciones <- if (medida == "sacos") c(9L, 8L, 12L) else c(9L, 8L, 11L)
  ritmo <- if (medida == "sacos") "ritmo_s" else "ritmo_m"
  actual <- vapply(filas, function(x) x[[ritmo]] %||% NA_real_, numeric(1))
  rr <- lapply(filas, function(x) x[[medida]][posiciones])
  requerido <- vapply(rr, `[[`, numeric(1), 3L)
  meta <- vapply(rr, `[[`, numeric(1), 2L)
  eje <- names(filas)
  incluir <- which(is.finite(actual) | is.finite(requerido))
  validate(need(length(incluir) > 0L, "No disponible · Sin base para calcular el ritmo."))
  base <- if (medida == "cop") 1e6 else 1
  etiqueta <- htmltools::htmlEscape(eje[incluir])
  actual <- actual[incluir]
  requerido <- requerido[incluir]
  meta <- meta[incluir]
  # El fondo usa la meta mensual si el ritmo adicional requerido es cero.
  referencia <- ifelse(is.finite(requerido) & requerido > 0, requerido, meta / 12)
  mostrar <- which(is.finite(referencia) & referencia > 0)
  p <- plotly::plot_ly()
  limites <- c(0.70, 1, 1.25)
  rangos <- c("#F8E7E6", "#FAF0D6", "#E1F0E6")
  if (length(mostrar)) for (i in rev(seq_along(rangos))) {
    p <- plotly::add_bars(p, x = limites[i] * referencia[mostrar] / base, y = etiqueta[mostrar],
      orientation = "h", width = 0.7, marker = list(color = rangos[i]), showlegend = FALSE, hoverinfo = "skip")
  }
  detalle <- vapply(seq_along(etiqueta), function(i) {
    paste0(etiqueta[i], "<br>Ritmo actual: ", .presupuesto_formato(actual[i]),
      "<br>Ritmo adicional requerido: ", .presupuesto_formato(requerido[i]),
      if (is.finite(requerido[i]) && requerido[i] == 0) "<br>Meta alcanzada")
  }, character(1))
  medido <- which(is.finite(actual))
  if (length(medido)) {
    p <- plotly::add_bars(p, y = etiqueta[medido], x = actual[medido] / base, orientation = "h", width = 0.34,
      marker = list(color = "#48515A"), name = "Ritmo actual", textposition = "none",
      hovertext = detalle[medido], hovertemplate = "%{hovertext}<extra></extra>")
  }
  objetivo <- which(is.finite(requerido))
  if (length(objetivo)) {
    p <- plotly::add_markers(p, x = requerido[objetivo] / base, y = etiqueta[objetivo],
      name = "Ritmo requerido", marker = list(symbol = "line-ns-open", size = 16, color = "#A27015"),
      hovertext = detalle[objetivo], hovertemplate = "%{hovertext}<extra></extra>")
  }
  .presupuesto_plot(p, list(barmode = "overlay", legend = list(orientation = "h", y = -0.2),
    yaxis = list(title = "", automargin = TRUE, categoryorder = "array", categoryarray = rev(etiqueta)),
    xaxis = list(title = if (medida == "cop") "Millones COP/mes" else "Sacos/mes")))
}
