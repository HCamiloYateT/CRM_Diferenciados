# Gráficas de ejecución presupuestal ----

.presupuesto_colores_grafica <- c(meta = "#48515A", real = "#DA291C", ritmo = "#97702E")

.presupuesto_plot <- function(p, ejes) {
  tema <- if (.disponible_api("racafeGraph", "tema_racafe_plotly")) racafeGraph::tema_racafe_plotly()
  hover <- list(align = "left", bgcolor = "#FFFFFF", bordercolor = "#CBD2D9", namelength = 0L,
                font = list(color = "#212529", size = 12L))
  opciones <- utils::modifyList(tema %||% list(), list(hovermode = "x unified", hoverlabel = hover,
    margin = list(l = 54, r = 10, t = 8, b = 36), legend = list(borderwidth = 0L)))
  opciones <- utils::modifyList(opciones, ejes)
  for (eje in c("xaxis", "yaxis")) {
    opciones[[eje]] <- utils::modifyList(opciones[[eje]] %||% list(),
                                         list(showgrid = FALSE, zeroline = FALSE, showline = FALSE))
  }
  p <- do.call(plotly::layout, c(list(p = p), opciones))
  plotly::config(p, displayModeBar = FALSE)
}

.presupuesto_hover <- function(campos) {
  paste0("<b>", htmltools::htmlEscape(names(campos)), "</b>: ",
         htmltools::htmlEscape(unname(campos)), collapse = "<br>")
}

.presupuesto_marcas_eje <- function(valores, moneda = FALSE, unitario = FALSE) {
  validos <- valores[is.finite(valores)]
  marcas <- pretty(range(c(0, validos)), n = 5L)
  texto <- vapply(marcas, function(x) {
    if (unitario) return(.presupuesto_formato(x, "moneda_unitaria"))
    escala <- if (moneda && abs(x) >= 1e6) 1e6 else if (moneda && abs(x) >= 1e3) 1e3 else 1
    sufijo <- if (escala == 1e6) " MM" else if (escala == 1e3) " M" else ""
    paste0(.formato_cantidad(round(x / escala, 2)), sufijo)
  }, character(1))
  list(tickmode = "array", tickvals = marcas, ticktext = texto, automargin = TRUE)
}

# Gráfica mensual o acumulada de ejecución frente a la meta de una medida.
.presupuesto_grafica <- function(d, prefijo, medida, acumulado, finanzas) {
  meta <- d[[paste0(prefijo, "_meta")]]
  real <- d[[paste0(prefijo, "_real")]]
  ritmo <- if (acumulado) .presupuesto_ritmo_pendiente(d, medida) else rep(NA_real_, nrow(d))
  color_ritmo <- .presupuesto_colores_grafica[["ritmo"]]
  porcentaje <- d[[paste0(prefijo, "_pct")]]
  validate(need(any(is.finite(c(meta, real))), "Sin registros disponibles para esta medida."))
  color_real <- .presupuesto_colores_grafica[["real"]]
  color_meta <- .presupuesto_colores_grafica[["meta"]]
  tipo <- switch(medida, sacos = "entero", cop = "currency", unitario = "moneda_unitaria")
  nombre_real <- switch(medida, sacos = "Sacos", cop = "MNFCC", unitario = "US¢/lb")
  simbolo_meta <- if (acumulado || medida == "unitario") "┄" else "■"
  simbolo_real <- if (acumulado) "━" else "■"
  convencion <- function(simbolo, color) paste0('<span style="color:', color, '">', simbolo, "</span> ")
  tooltip <- vapply(seq_len(nrow(d)), function(i) {
    presupuesto <- .presupuesto_hover(c(Presupuesto = .presupuesto_formato(meta[i], tipo)))
    observado <- .presupuesto_hover(stats::setNames(.presupuesto_formato(real[i], tipo), nombre_real))
    campos <- c(Cumplimiento = .presupuesto_formato(porcentaje[i], "percent"))
    if (medida != "sacos") {
      campos <- c(campos, `Sacos cerrados del mes` = .presupuesto_formato(finanzas$convertibles[i], "entero"),
                  `Tasa del mes ($COP/USD)` = .presupuesto_formato(finanzas$tasa[i], "moneda_unitaria"))
    }
    if (medida == "unitario") {
      campos <- c(campos, `MNFCC cerrado del mes` = .presupuesto_formato(finanzas$cop[i], "currency"))
    }
    if (is.finite(ritmo[i])) {
      campos <- c(campos, `Ritmo requerido acumulado` = .presupuesto_formato(ritmo[i], tipo))
    }
    paste0("<b>", htmltools::htmlEscape(d$Mes[i]), "</b><br>",
           convencion(simbolo_meta, color_meta), presupuesto, "<br>",
           convencion(simbolo_real, color_real), observado, "<br>", .presupuesto_hover(campos))
  }, character(1))
  meses <- seq_len(nrow(d))
  p <- plotly::plot_ly(height = .presupuesto_altura_grafica)
  agregar <- function(p, y, nombre, color, linea, discontinua = FALSE) {
    if (!any(is.finite(y))) return(p)
    ids <- if (linea) meses else which(is.finite(y))
    valores <- y[ids]
    if (linea) {
      plotly::add_trace(p, x = meses[ids], y = valores, type = "scatter", mode = "lines",
                        name = nombre, hoverinfo = "skip",
                        line = list(color = color, dash = if (discontinua) "dash" else "solid"), connectgaps = FALSE)
    } else {
      plotly::add_bars(p, x = meses[ids], y = valores, name = nombre, marker = list(color = color),
                       hoverinfo = "skip", textposition = "none")
    }
  }
  p <- agregar(p, meta, "Presupuesto", color_meta, acumulado || medida == "unitario", discontinua = TRUE)
  p <- agregar(p, real, "Real", color_real, acumulado)
  proyectados <- which(is.finite(ritmo))
  if (length(proyectados)) {
    p <- plotly::add_trace(p, x = meses[proyectados], y = ritmo[proyectados], type = "scatter",
                           mode = "lines+markers", name = "Ritmo requerido", hoverinfo = "skip",
                           line = list(color = color_ritmo, dash = "dot"), marker = list(size = 5, color = color_ritmo))
  }
  disponibles <- which(is.finite(real) | is.finite(meta) | is.finite(ritmo))
  ancla <- ifelse(is.finite(real[disponibles]), real[disponibles], meta[disponibles])
  ancla <- ifelse(is.finite(ritmo[disponibles]), ritmo[disponibles], ancla)
  p <- plotly::add_markers(p, x = meses[disponibles], y = ancla, marker = list(color = "rgba(0,0,0,0)"),
    showlegend = FALSE, hovertext = tooltip[disponibles], hovertemplate = "%{hovertext}<extra></extra>")
  moneda <- medida == "cop"
  titulo_eje <- if (moneda) "$COP" else if (medida == "unitario") "US¢/lb" else "Sacos de 70 kg"
  eje <- c(list(title = list(text = titulo_eje, standoff = 14L), ticklabelposition = "outside"),
           .presupuesto_marcas_eje(c(meta, real, ritmo), moneda, unitario = medida == "unitario"))
  .presupuesto_plot(p, list(barmode = "group", showlegend = FALSE,
    hovermode = "x", hoverdistance = -1L, margin = list(l = 88L, t = 8L, b = 43L, autoexpand = FALSE),
    xaxis = list(title = "", type = "linear", tickfont = list(size = 10L), tickmode = "array", tickvals = meses,
                 ticktext = d$Mes,
                 range = c(0.5, length(meses) + 0.5)), yaxis = eje))
}

# Mapa de árbol por dimensión. El área mide el tamaño, el gris la magnitud y el rojo los valores negativos.
.presupuesto_arbol <- function(filas, medida) {
  filas <- head(filas, -1L)
  serie <- function(campo, posicion) vapply(filas, function(x) as.numeric(x[[campo]][[posicion]]), numeric(1))
  valor <- if (medida == "unitario") serie("unitario", 4L) else serie(medida, "ejecucion")
  area <- if (medida == "unitario") serie("unitario", 1L) else abs(valor)
  visibles <- which(is.finite(valor) & is.finite(area) & area > 0)
  validate(need(length(visibles) > 0L, "Sin registros disponibles para esta medida."))
  # Sin nombres: plotly convertiría un vector con nombres en objeto y perdería las áreas.
  valor <- unname(valor[visibles])
  area <- unname(area[visibles])
  tipo <- switch(medida, sacos = "entero", cop = "moneda_entera", unitario = "moneda_unitaria")
  tono <- pmax(valor, 0) / max(valor, 1e-9)
  color <- grDevices::rgb(grDevices::colorRamp(c("#DEE2E6", "#343A40"))(pmin(tono, 1)), maxColorValue = 255)
  color[valor < 0] <- .presupuesto_colores_grafica[["real"]]
  cifra <- vapply(valor, .presupuesto_formato, character(1), tipo)
  # Solo los sacos tienen participación: en MNFCC los negativos impiden sumar partes de un total.
  if (medida == "sacos") {
    cifra <- paste(cifra, "·", vapply(area / sum(area), .presupuesto_formato, character(1), "percent"))
  }
  detalle <- if (medida == "unitario") paste("<br>Sacos cerrados:",
                                             vapply(area, .presupuesto_formato, character(1), "entero"))
  # Las listas conservan la forma de arreglo aunque haya un solo elemento.
  texto <- ifelse(valor < 0 | tono > 0.45, "#FFFFFF", "#212529")
  p <- plotly::plot_ly(type = "treemap", height = 300L, textfont = list(color = as.list(texto)),
                       labels = as.list(htmltools::htmlEscape(names(filas)[visibles])),
                       parents = as.list(rep("", length(visibles))), values = as.list(area),
                       text = as.list(paste0(cifra, detalle)), texttemplate = as.list(paste0("%{label}<br>", cifra)),
                       hovertemplate = "<b>%{label}</b><br>%{text}<extra></extra>", tiling = list(pad = 2),
                       pathbar = list(visible = FALSE), marker = list(colors = as.list(color), line = list(width = 0)))
  .presupuesto_plot(p, list(hovermode = "closest", margin = list(l = 0, r = 0, t = 4, b = 4),
                            uniformtext = list(minsize = 10, mode = "hide")))
}

# Compara el cumplimiento acumulado y el anual de cada valor de la dimensión.
.presupuesto_cuadrantes <- function(filas, medida) {
  filas <- head(filas, -1L)
  series <- lapply(filas, function(fila) fila[[medida]])
  extraer <- function(campo) vapply(series, `[[`, numeric(1), campo)
  x <- 100 * extraer("cumplimiento_acum")
  y <- 100 * extraer("cumplimiento")
  meta <- extraer("presupuesto")
  ejecucion <- extraer("ejecucion")
  brecha <- extraer("brecha")
  indices <- which(is.finite(x) & is.finite(y) & is.finite(meta) & meta > 0)
  validate(need(length(indices) > 0L, "Sin metas comparables para mostrar los cuadrantes."))
  clase <- (x[indices] >= 100) + 2L * (y[indices] >= 100)
  color <- c("#DA291C", "#D8A145", "#627284", "#198754")[clase + 1L]
  tipo <- switch(medida, cop = "currency", margen = "moneda_unitaria", "entero")
  texto <- vapply(indices, function(i) {
    .presupuesto_hover(c(Dimensión = names(filas)[i], `Meta del período` = .presupuesto_formato(meta[i], tipo),
                         `Ejecución del período` = .presupuesto_formato(ejecucion[i], tipo),
                         `Brecha del período` = .presupuesto_formato(brecha[i], tipo),
                         `Cumplimiento acumulado` = .presupuesto_formato(x[i] / 100, "percent"),
                         `Cumplimiento del período` = .presupuesto_formato(y[i] / 100, "percent")))
  }, character(1))
  p <- plotly::plot_ly(x = x[indices], y = y[indices], hovertext = texto, type = "scatter", mode = "markers",
                       hovertemplate = "%{hovertext}<extra></extra>",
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
                            yaxis = list(title = "Cumplimiento del período (%)", range = limites_y)))
}

# Compara el ritmo mensual actual con el requerido para llegar a la meta.
.presupuesto_bullet <- function(filas, medida) {
  filas <- head(filas, -1L)
  ritmo <- if (medida == "sacos") "ritmo_s" else "ritmo_m"
  actual <- if (medida == "margen") vapply(filas, function(x) x$margen[["ejecucion"]], numeric(1)) else
    vapply(filas, function(x) x[[ritmo]] %||% NA_real_, numeric(1))
  rr <- lapply(filas, function(x) x[[medida]])
  requerido <- vapply(rr, `[[`, numeric(1), "requerido")
  meta <- vapply(rr, `[[`, numeric(1), "presupuesto")
  eje <- names(filas)
  incluir <- which(is.finite(actual) | is.finite(requerido))
  validate(need(length(incluir) > 0L, "No disponible · Sin base para calcular el ritmo."))
  etiqueta <- eje[incluir]
  actual <- actual[incluir]
  requerido <- requerido[incluir]
  meta <- meta[incluir]
  # El fondo usa la meta mensual si el ritmo adicional requerido es cero.
  referencia <- if (medida == "margen") meta else ifelse(is.finite(requerido) & requerido > 0, requerido, meta / 12)
  etiqueta_real <- if (medida == "margen") "Margen del período" else "Ritmo actual"
  etiqueta_meta <- if (medida == "margen") "Presupuesto unitario" else "Ritmo requerido"
  mostrar <- which(is.finite(referencia) & referencia > 0)
  p <- plotly::plot_ly()
  limites <- c(0.70, 1, 1.25)
  rangos <- c("#F8E7E6", "#FAF0D6", "#E1F0E6")
  if (length(mostrar)) for (i in rev(seq_along(rangos))) {
    p <- plotly::add_bars(p, x = limites[i] * referencia[mostrar], y = etiqueta[mostrar],
      orientation = "h", width = 0.7, marker = list(color = rangos[i]), showlegend = FALSE, hoverinfo = "skip")
  }
  tipo <- switch(medida, cop = "currency", margen = "moneda_unitaria", "entero")
  detalle <- vapply(seq_along(etiqueta), function(i) {
    campos <- stats::setNames(c(.presupuesto_formato(actual[i], tipo), .presupuesto_formato(requerido[i], tipo)),
                              c(etiqueta_real, etiqueta_meta))
    .presupuesto_hover(c(Dimensión = etiqueta[i], campos))
  }, character(1))
  etiqueta <- htmltools::htmlEscape(etiqueta)
  medido <- which(is.finite(actual))
  if (length(medido)) {
    p <- plotly::add_bars(p, y = etiqueta[medido], x = actual[medido], orientation = "h", width = 0.34,
                          marker = list(color = "#48515A"), name = etiqueta_real, textposition = "none",
                          hoverinfo = "skip")
  }
  objetivo <- which(is.finite(requerido))
  if (length(objetivo)) {
    p <- plotly::add_markers(p, x = requerido[objetivo], y = etiqueta[objetivo],
                             name = etiqueta_meta, marker = list(symbol = "line-ns-open", size = 16, color = "#A27015"),
                             hoverinfo = "skip")
  }
  ancla <- ifelse(is.finite(actual), actual, requerido)
  p <- plotly::add_markers(p, x = ancla, y = etiqueta, marker = list(color = "rgba(0,0,0,0)"),
                           showlegend = FALSE, hovertext = detalle, hovertemplate = "%{hovertext}<extra></extra>")
  .presupuesto_plot(p, list(barmode = "overlay", hovermode = "y unified", legend = list(orientation = "h", y = -0.2),
    yaxis = list(title = "", automargin = TRUE, categoryorder = "array", categoryarray = rev(etiqueta)),
    xaxis = c(list(title = switch(medida, cop = "$COP/mes", margen = "US¢/lb", "Sacos/mes")),
              .presupuesto_marcas_eje(c(actual, requerido, 1.25 * referencia), medida == "cop"))))
}
