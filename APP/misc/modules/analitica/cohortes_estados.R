# Cohortes: clientes activos e inactivos ----
# Aquí un inactivo es quien está por recuperar o descartado; por eso siempre usa la regla de la ventana de compra.

.est_colores <- c(Activos = "#48515A", Nuevos = "#D8A145", `Por recuperar` = "#DA291C", Descartados = "#C3C9CF")
.est_porcentajes <- c("Clientes" = "clientes", "% fila (inicio)" = "fila", "% columna (final)" = "columna",
                      "% del total" = "total")
.est_cajas <- list(
  tasas = c(`Retención de activos` = "user-check", `Pérdida de activos` = "user-minus",
            `Reactivación de inactivos` = "rotate-left"),
  volumen = c(`Cambio neto de activos` = "arrow-trend-up", Estabilidad = "scale-balanced"),
  duracion = c(`Vida media activo` = "hourglass-half", `Tiempo de reactivación` = "stopwatch",
               `Balance neto de base` = "right-left"),
  futuro = c(`Activos en largo plazo` = "users", `Inactivos en largo plazo` = "user-clock",
             `Sacos en riesgo` = "weight-hanging", `Margen en riesgo` = "coins"))
.est_metodologia <- list(
  .concepto("Retención de activos", "Activos al inicio que siguen activos al final ÷ activos al inicio."),
  .concepto("Pérdida de activos", "1 − retención."),
  .concepto("Reactivación de inactivos", "Inactivos al inicio que están activos al final ÷ inactivos al inicio."),
  .concepto("Cambio neto", "Activos al final − activos al inicio. Incluye a los clientes nuevos."),
  .concepto("Estabilidad", "Clientes con el mismo estado al inicio y al final ÷ clientes que ya existían al inicio."),
  .concepto("Tasas mensuales", "Se comparan los cierres de cada par de meses seguidos del período y se suman todos los",
            "cambios. Un mes incompleto cuenta por la parte que ha transcurrido."),
  .concepto("Vida media activo", "1 ÷ pérdida mensual."),
  .concepto("Tiempo de reactivación", "1 ÷ reactivación mensual."),
  .concepto("Balance neto de base", "Reactivación mensual × inactivos − pérdida mensual × activos."),
  .concepto("Largo plazo", "Reactivación ÷ (reactivación + pérdida): el nivel al que llegaría la base actual si las",
            "tasas mensuales no cambiaran. No incluye clientes nuevos."),
  .concepto("En riesgo", "Activos al final × pérdida mensual × promedio mensual de sacos, o de margen, por cliente",
            "activo del período."))
.est_glosario <- list(
  .concepto("Activo", "Compró dentro de su ventana de compra y no está descartado."),
  .concepto("Inactivo", "Por recuperar o descartado."),
  .concepto("Por recuperar", "Superó su ventana de compra sin un pedido nuevo."),
  .concepto("Nuevo", "Activo que hizo su primer pedido en ese mes."),
  .concepto("Inicio", "Día anterior al período de observación."))

# Cálculo ----

# Estado de cada cliente al cierre de cada mes; la primera columna es el día anterior al período.
.est_panel <- function(historia, inicio, fin) {
  meses <- seq(as.Date(format(inicio, "%Y-%m-01")), fin, by = "month")
  cierres <- unique(c(inicio - 1, meses[-1L] - 1, fin))
  codigos <- unique(historia$PerCod)
  estados <- vapply(as.list(cierres), function(fecha) .coh_estado(historia, codigos, fecha), character(length(codigos)))
  estados <- matrix(estados, nrow = length(codigos), dimnames = list(codigos, as.character(cierres)))
  alta <- historia$fecha[historia$tipo == "Alta"][match(codigos, historia$PerCod[historia$tipo == "Alta"])]
  list(estados = estados, cierres = cierres, alta = format(alta, "%Y-%m"))
}

# Cambios entre activo e inactivo de quienes ya eran clientes en la primera de dos fechas.
.est_cambios <- function(antes, despues) {
  x <- !is.na(antes)
  a <- antes[x] == "Activo"
  b <- despues[x] == "Activo"
  c(aa = sum(a & b), ai = sum(a & !b), ia = sum(!a & b), ii = sum(!a & !b))
}

# Tasas del período y mensuales, con los indicadores que salen de ellas.
.est_indicadores <- function(panel, sacos, margen) {
  e <- panel$estados
  n <- ncol(e)
  k <- .est_cambios(e[, 1L], e[, n])
  razon <- .presupuesto_razon
  pares <- vapply(seq_len(n - 1L), function(i) .est_cambios(e[, i], e[, i + 1L]), numeric(4))
  # Meses transcurridos entre cierres: un mes en curso expone a los clientes solo por esos días.
  meses <- pmin(1, as.numeric(diff(panel$cierres)) / 28)
  expuestos <- function(filas) sum(colSums(pares[filas, , drop = FALSE]) * meses)
  perdida <- min(1, razon(sum(pares["ai", ]), expuestos(c("aa", "ai"))))
  reactivacion <- min(1, razon(sum(pares["ia", ]), expuestos(c("ia", "ii"))))
  activos <- sum(e[, n] %in% "Activo")
  inactivos <- sum(!is.na(e[, n])) - activos
  # Exposición de todos los activos, con los nuevos, para el promedio de compra.
  meses_activos <- sum(colSums(e[, -1L, drop = FALSE] == "Activo", na.rm = TRUE) * meses)
  cero <- function(x) if (is.finite(x)) x else 0
  list(cambios = k, inicio = sum(e[, 1L] %in% "Activo"), activos = activos, inactivos = inactivos,
       retencion = razon(k[["aa"]], k[["aa"]] + k[["ai"]]), reactivacion = razon(k[["ia"]], k[["ia"]] + k[["ii"]]),
       estabilidad = razon(k[["aa"]] + k[["ii"]], sum(k)), perdida_mes = perdida, reactivacion_mes = reactivacion,
       vida = razon(1, perdida), regreso = razon(1, reactivacion),
       balance = if (activos + inactivos) cero(reactivacion) * inactivos - cero(perdida) * activos else NA_real_,
       largo = razon(cero(reactivacion), cero(reactivacion) + cero(perdida)),
       hoy = razon(activos, activos + inactivos),
       sacos = activos * perdida * razon(sacos, meses_activos),
       margen = activos * perdida * razon(margen, meses_activos))
}

# Valor y nota de cada caja, por grupo.
.est_textos <- function(x) {
  n <- function(v) .presupuesto_formato(v, "entero")
  p <- function(v) .presupuesto_formato(v, "percent")
  k <- x$cambios
  meses <- function(v) if (is.finite(v)) paste(.prosp_decimal(v), "meses") else "—"
  signo <- function(v, texto) paste0(if (isTRUE(v > 0)) "+", texto)
  distancia <- 100 * abs(x$hoy - x$largo)
  lejos <- if (is.finite(distancia)) paste(.prosp_decimal(distancia), "puntos frente a hoy") else "Sin cambios"
  list(
    tasas = list(c(p(x$retencion), p(1 - x$retencion), p(x$reactivacion)),
                 c(paste(n(k[["aa"]]), "de", n(k[["aa"]] + k[["ai"]]), "activos al inicio"),
                   paste(n(k[["ai"]]), "pasaron a inactivos"),
                   paste(n(k[["ia"]]), "de", n(k[["ia"]] + k[["ii"]]), "inactivos al inicio"))),
    volumen = list(c(signo(x$activos - x$inicio, n(x$activos - x$inicio)), p(x$estabilidad)),
                   c(paste("De", n(x$inicio), "a", n(x$activos), "activos"),
                     paste(n(k[["aa"]] + k[["ii"]]), "clientes no cambiaron de estado"))),
    duracion = list(c(meses(x$vida), meses(x$regreso), signo(round(x$balance, 1), .prosp_decimal(x$balance))),
                    c(paste("Pérdida mensual:", p(x$perdida_mes)),
                      paste("Reactivación mensual:", p(x$reactivacion_mes)),
                      "Activos que se ganan o se pierden por mes, sin nuevos")),
    futuro = list(c(p(x$largo), p(1 - x$largo), n(x$sacos), .presupuesto_formato(x$margen, "moneda_entera")),
                  c(lejos, paste("Hoy:", p(1 - x$hoy)), "Por mes, al ritmo actual de pérdida",
                    if (is.finite(x$margen)) "COP por mes, al ritmo actual de pérdida" else
                      "Solo con datos reales y margen cerrado")))
}

# Matriz de estado inicial y final, en clientes o en porcentaje. Las filas y columnas de total cierran cada lado.
.est_matriz <- function(k, tipo) {
  m <- rbind(Activo = k[c("aa", "ai")], Inactivo = k[c("ia", "ii")])
  m <- rbind(m, Total = colSums(m))
  m <- cbind(m, rowSums(m))
  base <- switch(tipo, fila = m[, 3L], columna = rep(m[3L, ], each = 3L), total = m[3L, 3L])
  texto <- if (tipo == "clientes") vapply(m, .presupuesto_formato, character(1), "entero") else
    vapply(.presupuesto_razon(m, base), .presupuesto_formato, character(1), "percent")
  data.frame(`Estado inicial` = rownames(m), matrix(texto, 3L, dimnames = list(NULL, c("Activo", "Inactivo", "Total"))),
             check.names = FALSE)
}

# Clientes por estado al cierre de cada mes; «Nuevos» son los activos con su primer pedido en ese mes.
.est_meses <- function(panel) {
  e <- panel$estados[, -1L, drop = FALSE]
  meses <- substr(colnames(e), 1L, 7L)
  nuevos <- outer(panel$alta, meses, "==") & e %in% "Activo"
  data.frame(Mes = meses, Activos = colSums(e == "Activo", na.rm = TRUE) - colSums(nuevos, na.rm = TRUE),
             Nuevos = colSums(nuevos, na.rm = TRUE), `Por recuperar` = colSums(e == "Por recuperar", na.rm = TRUE),
             Descartados = colSums(e == "Descartado", na.rm = TRUE), check.names = FALSE, row.names = NULL)
}

# Clientes de una celda de la tabla mensual.
.est_celda <- function(panel, mes, columna) {
  i <- which(substr(colnames(panel$estados), 1L, 7L) == mes)
  e <- panel$estados[, i[length(i)]]
  nuevo <- panel$alta == mes & e %in% "Activo"
  names(e)[which(switch(columna, Activos = e == "Activo" & !nuevo, Nuevos = nuevo, `Total activos` = e == "Activo",
                        `Por recuperar` = e == "Por recuperar", Descartados = e == "Descartado",
                        `Total inactivos` = e != "Activo", !is.na(e)))]
}

# Vista ----

.CohortesEstadosUI <- function(id) {
  ns <- NS(id)
  grupo <- function(titulo, clave, ...) tagList(.titulo_seccion(titulo, ...), uiOutput(ns(clave)))
  tagList(
    fluidRow(
      .ana_mitad(.titulo_seccion("Transiciones", .ana_control(ns, "valores", NULL, .est_porcentajes, empty = FALSE),
                                 metodologia = .est_metodologia, glosario = .est_glosario),
                 uiOutput(ns("fechas")),
                 racafeModulos::TablaVancouverUI(ns("matriz"), searchable = FALSE, descargable = FALSE),
                 uiOutput(ns("lectura"))),
      .ana_mitad(grupo("Tasas de transición", "tasas"), grupo("Volumen y movimiento", "volumen"))),
    fluidRow(.ana_mitad(grupo("Duración y dinámica", "duracion")),
             .ana_mitad(grupo("Largo plazo y valor en riesgo", "futuro"))),
    .titulo_seccion("Clientes por estado y mes", .interruptor_titulo(ns("parte"), "Ver al 100%", FALSE),
                    "Al cierre de cada mes. Haga clic en una barra para ver los clientes del mes, o en una celda."),
    .prosp_grafica_ui(ns("grafica"), 320),
    div(style = "max-height:440px;overflow:auto;",
        racafeModulos::TablaVancouverUI(ns("meses"), searchable = FALSE, descargable = FALSE)))
}

# `historia` usa la regla de la ventana; `medidas` trae sacos y margen por cliente y fecha; `ficha`, sus datos.
.CohortesEstados <- function(id, historia, fechas, medidas, ficha, abrir) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    panel <- reactive({
      validate(need(nrow(historia()) > 0L, "Sin clientes con pedidos para los filtros activos."))
      .est_panel(historia(), fechas()[1L], fechas()[2L])
    })
    valores <- reactive({
      m <- medidas()
      dentro <- m$PerCod %in% rownames(panel()$estados) & m$fecha >= fechas()[1L] & m$fecha <= fechas()[2L]
      .est_indicadores(panel(), .presupuesto_suma(m$sacos[dentro]), .presupuesto_suma(m$margen[dentro]))
    })
    textos <- reactive(.est_textos(valores()))
    for (nombre in names(.est_cajas)) local({
      grupo <- nombre
      .ana_cajas(output, ns, grupo, .est_cajas[[grupo]], reactive(textos()[[grupo]]),
                 ancho = if (length(.est_cajas[[grupo]]) == 3L) 170L else 240L)
    })
    output$fechas <- renderUI({
      tags$small(class = "text-muted", paste("Del", .formato_fecha_crm(fechas()[1L] - 1), "al",
                                             .formato_fecha_crm(fechas()[2L]), "· quienes ya eran clientes al inicio"))
    })
    output$lectura <- renderUI({
      k <- valores()$cambios
      de_cada <- function(parte, todo) .presupuesto_formato(100 * .presupuesto_razon(parte, todo), "entero")
      .nota_pie_crm(list(
        paste0("Retuvieron: ", k[["aa"]], " · se perdieron: ", k[["ai"]], " · se recuperaron: ", k[["ia"]],
               " · siguen inactivos: ", k[["ii"]], "."),
        paste("De cada 100 activos al inicio,", de_cada(k[["aa"]], k[["aa"]] + k[["ai"]]), "siguen activos. De cada",
              "100 inactivos,", de_cada(k[["ia"]], k[["ia"]] + k[["ii"]]), "volvieron.")))
    })
    # Detalle de una celda ----
    elegidos <- reactiveVal(character())
    contenido <- function(sel) .prosp_tabla_ui(ns("detalle"), texto = "Haga clic en el cliente para abrir su ficha.")
    racafeModulos::TablaVancouverCeldas("matriz", reactive(.est_matriz(valores()$cambios, req(input$valores))),
      id_col = "Estado inicial", modal_size = "subventana1", modal_contenido_fn = contenido,
      modal_titulo_fn = function(sel) paste("Inicial:", sel$id, "· final:", sel$col),
      modal_pre_fn = function(sel) {
        e <- panel()$estados
        e <- e[!is.na(e[, 1L]), , drop = FALSE]
        es <- function(x, estado) {
          if (estado == "Total") rep(TRUE, length(x)) else (x == "Activo") == (estado == "Activo")
        }
        elegidos(rownames(e)[es(e[, 1L], sel$id) & es(e[, ncol(e)], sel$col)])
      })
    por_mes <- reactive(.est_meses(panel()))
    racafeModulos::TablaVancouverCeldas("meses", reactive({
      x <- por_mes()
      x$`Total activos` <- x$Activos + x$Nuevos
      x$`Total inactivos` <- x$`Por recuperar` + x$Descartados
      x$Total <- x$`Total activos` + x$`Total inactivos`
      x[rev(seq_len(nrow(x))), c("Mes", "Activos", "Nuevos", "Total activos", "Por recuperar", "Descartados",
                                 "Total inactivos", "Total")]
    }), id_col = "Mes", modal_size = "subventana1", modal_contenido_fn = contenido,
      modal_titulo_fn = function(sel) paste(sel$col, "·", .etiquetas_mes_crm(sel$id)),
      modal_pre_fn = function(sel) elegidos(.est_celda(panel(), sel$id, sel$col)))
    output$grafica <- plotly::renderPlotly({
      x <- por_mes()
      m <- as.matrix(x[names(.est_colores)])
      rownames(m) <- .etiquetas_mes_crm(x$Mes)
      .ana_clicable(.ana_apiladas(m, .est_colores, "entero", isTRUE(input$parte), 320, unificado = TRUE), ns("grafica"))
    })
    .ana_clic(session, "grafica", function(punto) {
      mes <- por_mes()$Mes[match(punto$x[1L], .mes_completo_crm(.etiquetas_mes_crm(por_mes()$Mes)))]
      # Con el hover unificado el clic trae todas las series: abre el mes completo.
      elegidos(.est_celda(panel(), mes, "Total"))
      showModal(racafeForms::racafeModalDetail(title = paste("Clientes ·", punto$x[1L]), contenido(),
                                               size = "subventana1", easy_close = TRUE))
    })
    tabla <- .tabla_completa("detalle", reactive({
      d <- ficha()[ficha()$PerCod %in% elegidos(), , drop = FALSE]
      d$Estado <- .coh_estado(historia(), d$PerCod, fechas()[2L])
      d
    }), id_col = "empresa_id", modo_seleccion = "fila", nombre_archivo = "clientes_por_estado",
      columnas = c("empresa", "PerCod", "Responsable", "region", "comprador", "foco", "ultimo", "Estado"),
      col_labels = c(empresa = "Cliente", PerCod = "Código", Responsable = "Asesor", region = "Región",
                     comprador = "Tipo de comprador", foco = "Foco", ultimo = "Último pedido",
                     Estado = "Estado al final"),
      col_specs = list(ultimo = list(cell = function(valor) .ana_texto(valor, "fecha"))))
    observeEvent(tabla$seleccion(), {
      codigo <- tabla$seleccion()$fila$empresa_id
      tabla$limpiar()
      abrir(codigo)
    })
  })
}
