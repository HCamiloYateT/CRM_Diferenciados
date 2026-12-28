# Segmentación de cuentas y valor futuro del margen ----

.comercial_potencial <- "Potencial comercial en construcción con datos de SICEX"

# Calcula recencia, frecuencia y margen por cliente al corte, y su segmento RFM.
.comercial_rfm <- function(margenes, corte) {
  d <- margenes[which(margenes$fecha <= corte & !is.na(margenes$PerCod)), , drop = FALSE]
  dias <- dplyr::summarise(dplyr::group_by(d, PerCod, fecha),
                           sacos = .dp_suma(sacos_cierre_70), margen = .dp_suma(MNFCC), .groups = "drop")
  compras <- dias[which(dias$sacos > 0), , drop = FALSE]
  rfm <- dplyr::summarise(dplyr::group_by(compras, PerCod),
                          Primera = min(fecha), Ultima = max(fecha), Compras = dplyr::n(), .groups = "drop")
  margen <- .dp_agregar(dias$PerCod, dias$margen, rfm$PerCod)
  puntaje <- function(x) ceiling(rank(x, na.last = "keep", ties.method = "average") / max(1L, sum(is.finite(x))) * 5)
  rfm$RecenciaDias <- as.integer(corte - rfm$Ultima)
  rfm$Frecuencia <- rfm$Compras - 1L
  rfm$tx <- as.numeric(rfm$Ultima - rfm$Primera) / 7
  rfm$T <- as.numeric(corte - rfm$Primera) / 7
  rfm$MargenPorCompra <- margen / rfm$Compras
  rfm$R <- puntaje(-rfm$RecenciaDias)
  rfm$F <- puntaje(rfm$Compras)
  rfm$M <- puntaje(margen)
  rfm$SegmentoRFM <- dplyr::case_when(
    rfm$R >= 4 & rfm$F >= 4 ~ "Leales recientes",
    rfm$R <= 2 & rfm$F >= 4 ~ "Leales en riesgo",
    rfm$Compras == 1 ~ "Compra única observada", rfm$R <= 2 ~ "Inactivos relativos", TRUE ~ "En desarrollo")
  rfm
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
  rfm <- .comercial_rfm(margenes, corte)
  i <- match(d$PerCod, rfm$PerCod)
  d$RFM <- rfm$SegmentoRFM[i]
  d$`Días desde última compra` <- rfm$RecenciaDias[i]
  d$`Días con compras` <- rfm$Compras[i]
  estado <- "CLV estimado a 12 meses, con descuento anual del 12 % y margen por día de compra del PyG."
  if (!.disponible_api("racafeForecast", "AjustarBGNBD") || !.disponible_api("racafeForecast", "PredecirBGNBD")) {
    return(list(tabla = d, estado = "CLV pendiente del modelo BG/NBD de Racafé."))
  }
  pred <- tryCatch({
    ajuste <- racafeForecast::AjustarBGNBD(rfm)
    limites <- lubridate::add_with_rollback(corte, lubridate::period(seq_len(12L), units = "month"))
    anterior <- clv <- rep(0, nrow(rfm))
    for (j in seq_along(limites)) {
      compra <- racafeForecast::PredecirBGNBD(rfm, ajuste, as.numeric(limites[j] - corte) / 7)
      clv <- clv + (compra$ComprasEsperadas - anterior) * rfm$MargenPorCompra / 1.12^(j / 12)
      anterior <- compra$ComprasEsperadas
    }
    clv
  }, error = identity)
  if (inherits(pred, "error")) {
    return(list(tabla = d, estado = paste("CLV no disponible.", conditionMessage(pred))))
  }
  d$`CLV de margen ($COP)` <- pred[i]
  list(tabla = d, estado = estado)
}

.SegmentacionComercialUI <- function(id) {
  ns <- NS(id)
  div(class = "crm-vista", h1("Segmentación de clientes"), uiOutput(ns("estado")),
      uiOutput(ns("clasificaciones")), .tabla_ui(ns("tabla")),
      .panel_vista("Potencial comercial", .nota(.comercial_potencial)))
}

# Servidor de la segmentación de clientes con filtro por cohorte.
.SegmentacionComercialServer <- function(id, operativo, segmentos) {
  moduleServer(id, function(input, output, session) {
    datos <- reactive({
      d <- segmentos()$tabla
      clientes <- operativo()$clientes
      d <- d[d$PerCod %in% clientes$PerCod, , drop = FALSE]
      d$Cliente <- .cliente_etiqueta(d$PerCod, clientes$PerRazSoc[match(d$PerCod, clientes$PerCod)])
      d[c("Cliente", setdiff(names(d), "Cliente"))]
    })
    clasificaciones <- c("Cohorte", "Segmento", "Tier", "RFM")
    output$clasificaciones <- renderUI({
      d <- datos()
      disponibles <- intersect(clasificaciones, names(d))
      campos <- lapply(disponibles, function(campo) {
        valores <- sort(unique(stats::na.omit(d[[campo]])))
        valores <- valores[nzchar(valores)]
        if (length(valores)) {
          racafeForms::racafeInputSelect(campo, campo, valores, selected = isolate(input[[campo]]) %||% "",
                                         empty_label = "Todos", uppercase = FALSE, ns = session$ns)
        }
      })
      do.call(racafeForms::racafeFormRow, c(Filter(Negate(is.null), campos), columns = 4))
    })
    output$estado <- renderUI(.nota(segmentos()$estado))
    .tabla_server("tabla", reactive({
      base <- d <- datos()
      for (campo in intersect(clasificaciones, names(d))) {
        valor <- input[[campo]] %||% ""
        if (nzchar(valor) && valor %in% base[[campo]]) d <- d[which(d[[campo]] == valor), , drop = FALSE]
      }
      d
    }), output)
  })
}
