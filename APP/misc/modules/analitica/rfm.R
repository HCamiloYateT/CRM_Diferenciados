# Segmentación RFM ----

# Segmentos que asigna .comercial_rfm(), del más valioso al menos activo, y la acción sugerida.
.rfm_segmentos <- c("Leales de alto margen", "Leales de menor margen", "En desarrollo", "Compra única observada",
                    "Alto margen en riesgo", "Leales en riesgo", "Inactivos relativos")
.rfm_acciones <- c("Retener con prioridad", "Mejorar el margen", "Aumentar la frecuencia",
                   "Buscar la segunda compra", "Contactar cuanto antes", "Reactivar", "Recuperar o descartar")
.rfm_sin_compras <- "Sin compras aún"
# Nombres cortos para los ejes del mapa de cambios.
.rfm_cortos <- c("Leales alto margen", "Leales menor margen", "Desarrollo", "Compra única", "Alto margen en riesgo",
                 "Leales en riesgo", "Inactivos", "Sin compras")
.rfm_cajas <- c(`Clientes con compras` = "users", `Leales de alto margen` = "medal",
                `Alto margen en riesgo` = "triangle-exclamation", `Compra única` = "1",
                `Cambiaron de segmento` = "right-left")
.rfm_metodologia <- list(
  .concepto("Recencia (R)", "Fecha de corte − última compra, en días."),
  .concepto("Frecuencia (F)", "Número de días con compra."),
  .concepto("Margen (M)", "Suma del MNFCC de toda la historia. Favorece a los clientes antiguos y de mayor volumen."),
  .concepto("Puntaje", "De 1 a 5, según la posición entre todos los clientes: 5 es el mejor quinto. Es relativo, así",
            "que puede cambiar por lo que compren los demás."),
  .concepto("Segmento anterior", "El mismo cálculo con las compras conocidas a esa fecha."),
  .concepto("Filtros del panel derecho", "Limitan los clientes que se muestran, sin cambiar sus puntajes."))
.rfm_glosario <- list(
  .concepto("Compra", "Día con sacos cerrados mayores que cero en el PyG, hasta la fecha de corte."),
  .concepto("Leales de alto margen", "R, F y M de 4 o 5."),
  .concepto("Leales de menor margen", "R y F de 4 o 5, con M de 1 a 3."),
  .concepto("En desarrollo", "Los que no entran en ningún otro segmento."),
  .concepto("Compra única observada", "Un solo día con compra."),
  .concepto("Alto margen en riesgo", "R de 1 o 2 y M de 4 o 5, con cualquier frecuencia."),
  .concepto("Leales en riesgo", "R de 1 o 2 y F de 4 o 5, con M de 1 a 3."),
  .concepto("Inactivos relativos", "Los demás con R de 1 o 2."),
  .concepto("Etapas de Prospección", "No equivalen a estos segmentos: usan los pedidos y el ciclo de cada cliente."))

# Segmento actual y anterior de cada cliente, con su margen y sus sacos de los últimos 12 meses.
.rfm_base <- function(margenes, corte, meses) {
  d <- .comercial_rfm(margenes, corte)
  previo <- .comercial_rfm(margenes, lubridate::add_with_rollback(corte, lubridate::period(-meses, units = "month")))
  d$Anterior <- previo$SegmentoRFM[match(d$PerCod, previo$PerCod)]
  d$Anterior[is.na(d$Anterior)] <- .rfm_sin_compras
  d$Margen <- d$MargenPorCompra * d$Compras
  anio <- margenes[which(margenes$fecha > corte - 365 & margenes$fecha <= corte), , drop = FALSE]
  d$MargenAnio <- .dp_agregar(anio$PerCod, anio$MNFCC, d$PerCod)
  d$SacosAnio <- .dp_agregar(anio$PerCod, anio$sacos_cierre_70, d$PerCod)
  # Sin operaciones en el año el valor es cero; con operaciones sin cierre sigue sin dato.
  inactivos <- !d$PerCod %in% anio$PerCod
  d$MargenAnio[inactivos] <- 0
  d$SacosAnio[inactivos] <- 0
  as.data.frame(d)
}

# Tamaño, valor y comportamiento típico de cada segmento.
.rfm_resumen <- function(d) {
  filas <- lapply(seq_along(.rfm_segmentos), function(i) {
    x <- d[d$SegmentoRFM == .rfm_segmentos[i], , drop = FALSE]
    margen <- sum(x$MargenAnio, na.rm = TRUE)
    data.frame(Segmento = .rfm_segmentos[i], Clientes = nrow(x), Parte = .presupuesto_razon(nrow(x), nrow(d)),
               MargenAnio = margen, ParteMargen = .presupuesto_razon(margen, sum(d$MargenAnio, na.rm = TRUE)),
               SacosAnio = sum(x$SacosAnio, na.rm = TRUE), Recencia = stats::median(x$RecenciaDias),
               Compras = stats::median(x$Compras), Accion = .rfm_acciones[i])
  })
  do.call(rbind, filas)
}

.rfm_indicadores <- function(d, sin_compras) {
  n <- function(x) .presupuesto_formato(x, "entero")
  en <- function(segmento) d$SegmentoRFM %in% segmento
  parte <- function(filas, valor) {
    .presupuesto_formato(.presupuesto_razon(sum(valor[filas], na.rm = TRUE), sum(valor, na.rm = TRUE)), "percent")
  }
  cambio <- d$Anterior != .rfm_sin_compras & d$Anterior != d$SegmentoRFM
  alejados <- cambio & en(c("Alto margen en riesgo", "Leales en riesgo", "Inactivos relativos"))
  list(c(n(nrow(d)), n(sum(en("Leales de alto margen"))), n(sum(en("Alto margen en riesgo"))),
         n(sum(en("Compra única observada"))), n(sum(cambio))),
       c(paste("Clientes sin compras en el PyG:", n(sin_compras)),
         paste(parte(en("Leales de alto margen"), d$MargenAnio), "del margen de 12 meses"),
         paste(parte(en("Alto margen en riesgo"), d$Margen), "del margen histórico"),
         paste(parte(en("Compra única observada"), rep(1, nrow(d))), "de los clientes"),
         paste("Pasaron a riesgo o inactivos:", n(sum(alejados)))))
}

# Mapa de calor con el valor escrito en cada celda; las filas se leen de arriba hacia abajo.
.rfm_mapa <- function(matriz, titulos, formato, medida, alto = 320) {
  textos <- matrix(vapply(matriz, .presupuesto_formato, character(1), formato), nrow(matriz))
  textos[is.na(matriz) | matriz == 0] <- ""
  columnas <- colnames(matriz)
  p <- plotly::plot_ly(x = columnas, y = rownames(matriz), z = unname(matriz), type = "heatmap", height = alto,
    text = textos, texttemplate = "%{text}", showscale = FALSE, xgap = 2, ygap = 2, zmin = 0,
    zmax = max(1, matriz, na.rm = TRUE), colorscale = list(list(0, "#F4F6F8"), list(1, "#5B9BD5")),
    textfont = list(color = "#212529"),
    hovertemplate = .plotly_hover_crm(paste0(titulos[["y"]], ": %{y}<br>", titulos[["x"]], ": %{x}"), medida,
                                      "%{text}"))
  eje <- function(titulo, valores, separacion = 12) {
    list(title = list(text = titulo, standoff = separacion), type = "category", categoryorder = "array",
         categoryarray = valores, automargin = TRUE, tickangle = 0, tickfont = list(size = 11))
  }
  # Los estilos pasan las etiquetas a mayúsculas y plotly mide el texto original: se reserva más espacio.
  margen <- list(l = 45 + 7.5 * max(nchar(rownames(matriz))), b = 50)
  .presupuesto_plot(p, list(hovermode = "closest", margin = margen,
                            xaxis = eje(titulos[["x"]], columnas),
                            yaxis = eje(titulos[["y"]], rev(rownames(matriz)), 35)))
}

# Interfaz: indicadores, segmentos, mapas y detalle por cliente.
RfmUI <- function(id) {
  ns <- NS(id)
  mapa <- function(salida) div(class = "crm-plot-frame-compact",
                               plotly::plotlyOutput(ns(salida), width = "100%", height = "320px"))
  tabla <- function(salida, ...) {
    racafeModulos::TablaVancouverUI(ns(salida), descargable = requireNamespace("writexl", quietly = TRUE), ...)
  }
  div(class = "crm-vista", h1(.vistas[[id]]$titulo), uiOutput(ns("estado")),
      conditionalPanel("output.hay_datos", ns = ns,
        fluidRow(column(3, .prosp_selector(ns, "meses", "Comparar con el segmento de hace",
                                           c("3 meses" = "3", "6 meses" = "6", "12 meses" = "12"), selected = "6",
                                           empty = FALSE)),
                 column(3, .prosp_selector(ns, "medida", "Medida del mapa",
                                           c("Clientes" = "clientes", "Margen, 12 meses (COP millones)" = "margen"),
                                           empty = FALSE))),
        .titulo_seccion("Indicadores", metodologia = .rfm_metodologia, glosario = .rfm_glosario), uiOutput(ns("kpis")),
        .titulo_seccion("Segmentos", descripcion = "Haga clic en un segmento para ver sus clientes en el detalle."),
        tabla("segmentos", searchable = FALSE),
        fluidRow(
          column(5, .titulo_seccion("Recencia y frecuencia",
                                    descripcion = "Puntajes de 1 a 5. Arriba a la derecha están los mejores."),
                 mapa("puntajes")),
          column(7, .titulo_seccion("Cambios de segmento", descripcion = "Clientes por segmento anterior y actual."),
                 mapa("cambios"))),
        .titulo_seccion("Detalle", descripcion = "Haga clic en el código para abrir la consulta del cliente."),
        fluidRow(column(6, .prosp_selector(ns, "segmento", "Segmento", .rfm_segmentos, multiple = TRUE,
                                           empty_label = "Todos")),
                 column(3, racafeForms::racafeInputSwitch(ns("cambiaron"), "Solo quienes cambiaron", value = FALSE))),
        tabla("detalle")))
}

# Servidor: puntúa a todos los clientes y muestra los que dejan los filtros globales.
Rfm <- function(id, publicaciones, operativo, consultar) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    corte <- reactive(.presupuesto_corte(publicaciones()))
    base <- reactive({
      margenes <- .tabla_fuente(publicaciones(), "margenes")
      if (!all(c("PerCod", "fecha", "sacos_cierre_70", "MNFCC") %in% names(margenes))) return(NULL)
      .rfm_base(margenes, corte(), as.integer(input$meses %||% 6L))
    })
    datos <- reactive({
      d <- base()
      clientes <- operativo()$clientes
      if (is.null(d) || is.null(clientes)) return(NULL)
      d <- d[d$PerCod %in% clientes$PerCod, , drop = FALSE]
      d$Cliente <- clientes$PerRazSoc[match(d$PerCod, clientes$PerCod)]
      d$Puntaje <- paste(d$R, d$F, d$M, sep = "-")
      d[order(match(d$SegmentoRFM, .rfm_segmentos), -d$MargenAnio), , drop = FALSE]
    })
    output$hay_datos <- reactive(isTRUE(nrow(datos()) > 0L))
    outputOptions(output, "hay_datos", suspendWhenHidden = FALSE)
    output$estado <- renderUI({
      if (is.null(datos())) return(.nota("Pendiente de compras y margen conciliados en el PyG.", "muted"))
      if (!nrow(datos())) return(.nota("Sin compras en el PyG para los filtros activos.", "empty"))
      tags$small(class = "text-muted", paste("Compras del PyG hasta el corte del", .formato_fecha_crm(corte())))
    })
    # Indicadores ----
    indicadores <- reactive(.rfm_indicadores(datos(), sum(!operativo()$clientes$PerCod %in% datos()$PerCod)))
    output$kpis <- renderUI({
      req(nrow(datos()) > 0L)
      d <- indicadores()
      div(class = "crm-pedido-kpis mb-2", lapply(seq_along(.rfm_cajas), function(i) {
        .traza_caja(paste0("caja_", i), ns, names(.rfm_cajas)[i], .rfm_cajas[[i]], d[[1L]][i], d[[2L]][i])
      }))
    })
    for (i in seq_along(.rfm_cajas)) local({
      posicion <- i
      racafeModulos::cajaValor_server(paste0("caja_", posicion), reactive({
        req(nrow(datos()) > 0L)
        indicadores()[[1L]][posicion]
      }), formato = NULL, formatear = function(valor) tags$span(valor))
    })
    # Segmentos y mapas ----
    formato <- function(tipo) list(cell = function(valor) .presupuesto_formato(valor, tipo))
    segmentos <- racafeModulos::TablaVancouverServer("segmentos", reactive({
      req(nrow(datos()) > 0L)
      .rfm_resumen(datos())
    }), id_col = "Segmento", modo_seleccion = "fila", searchable = FALSE,
      descargable = requireNamespace("writexl", quietly = TRUE), nombre_archivo = "rfm_segmentos",
      col_labels = c(Parte = "% clientes", MargenAnio = "Margen, 12 meses", ParteMargen = "% margen",
                     SacosAnio = "Sacos, 12 meses", Recencia = "Días sin compra", Compras = "Días con compra",
                     Accion = "Acción sugerida"),
      col_specs = list(Clientes = formato("entero"), Parte = formato("percent"), MargenAnio = formato("moneda_entera"),
                       ParteMargen = formato("percent"), SacosAnio = formato("entero"),
                       Recencia = formato("entero"), Compras = formato("entero")))
    observeEvent(segmentos$seleccion(), {
      racafeForms::racafeUpdateSelect(session, "segmento", selected = segmentos$seleccion()$fila$Segmento)
      segmentos$limpiar()
    })
    output$puntajes <- plotly::renderPlotly({
      d <- datos()
      req(nrow(d) > 0L, input$medida)
      margen <- input$medida == "margen"
      valor <- if (margen) d$MargenAnio else rep(1, nrow(d))
      celdas <- tapply(valor, list(factor(d$F, 5:1), factor(d$R, 1:5)), sum, na.rm = TRUE)
      celdas[is.na(celdas)] <- 0
      # En millones para que la cifra quepa en la celda.
      if (margen) celdas <- celdas / 1e6
      .rfm_mapa(celdas, c(x = "Recencia", y = "Frecuencia"), "entero",
                if (margen) "Margen, 12 meses (COP millones):" else "Clientes:")
    })
    output$cambios <- plotly::renderPlotly({
      d <- datos()
      req(nrow(d) > 0L)
      celdas <- unclass(table(factor(d$Anterior, c(.rfm_segmentos, .rfm_sin_compras)),
                              factor(d$SegmentoRFM, .rfm_segmentos)))
      dimnames(celdas) <- list(.rfm_cortos, gsub(" (?!riesgo)", "<br>", .rfm_cortos[seq_along(.rfm_segmentos)],
                                                 perl = TRUE))
      .rfm_mapa(celdas, c(x = "Actual", y = "Anterior"), "entero", "Clientes:")
    })
    # Detalle ----
    detalle <- reactive({
      d <- datos()
      req(nrow(d) > 0L)
      if (length(input$segmento)) d <- d[d$SegmentoRFM %in% input$segmento, , drop = FALSE]
      if (isTRUE(input$cambiaron)) {
        d <- d[d$Anterior != .rfm_sin_compras & d$Anterior != d$SegmentoRFM, , drop = FALSE]
      }
      d
    })
    tabla <- .tabla_completa("detalle", detalle, id_col = "PerCod", modo_seleccion = "fila",
      nombre_archivo = "rfm_clientes",
      columnas = c("PerCod", "Cliente", "SegmentoRFM", "Anterior", "Puntaje", "RecenciaDias", "SacosAnio", "MargenAnio",
                   "Margen"),
      col_labels = c(PerCod = "Código", SegmentoRFM = "Segmento", Anterior = "Segmento anterior",
                     Puntaje = "R-F-M", RecenciaDias = "Días sin compra",
                     SacosAnio = "Sacos, 12 meses", MargenAnio = "Margen, 12 meses", Margen = "Margen histórico"),
      col_specs = list(RecenciaDias = formato("entero"), SacosAnio = formato("entero"),
                       MargenAnio = formato("moneda_entera"), Margen = formato("moneda_entera")))
    observeEvent(tabla$seleccion(), {
      cliente <- tabla$seleccion()$fila$PerCod
      tabla$limpiar()
      consultar(cliente)
    })
  })
}
