# Canasta de productos: vista ----

.can_medidas_producto <- c("Clientes" = "Clientes", "% de clientes" = "Parte", "Canastas" = "Canastas",
                           "Sacos" = "Sacos", "Margen (COP)" = "Margen", "Margen (US¢/lb)" = "MargenLibra")
.can_matrices <- c("Elevación" = "Lift", "Confianza (fila → columna)" = "Confianza", "Canastas conjuntas" = "Canastas",
                   "Clientes conjuntos" = "Clientes", "Soporte" = "Soporte", "Sacos conjuntos" = "Sacos",
                   "Margen conjunto (COP millones)" = "Margen")
.can_formatos <- c(Clientes = "entero", Canastas = "entero", Soporte = "percent", Confianza = "percent",
                   Lift = "unit", LiftMinimo = "unit", LiftPrevio = "unit", Leverage = "percent", ValorQ = "unit",
                   Sacos = "entero", SacosA = "entero", SacosB = "entero", Margen = "moneda_entera",
                   MargenA = "moneda_entera", MargenB = "moneda_entera", MargenLibra = "unit",
                   SacosLibra = "entero", Tasa = "moneda_unitaria",
                   Relacion = "unit", Potenciales = "entero", Parte = "percent", Productos = "entero",
                   Nunca = "entero", SacosOrigen = "entero", MargenOrigen = "moneda_entera", SacosRef = "entero",
                   MargenRef = "moneda_entera", Ultima = "fecha")
.can_cajas <- c(`Clientes analizados` = "users", `Canastas analizadas` = "basket-shopping",
                `Productos comercializados` = "mug-hot", `Productos por canasta` = "layer-group",
                `Clientes multiproducto` = "boxes-stacked", Sacos = "weight-hanging", `Margen acumulado` = "coins",
                `Asociaciones relevantes` = "link", `Oportunidades de venta` = "bullseye")
.can_acciones <- c(Estratégicos = "Ampliar el portafolio", `Rentables con potencial` = "Sumar un complemento",
  `Intensivos en volumen` = "Ofrecer productos de mayor margen",
  `Leales de valor intermedio` = "Ampliar el portafolio", `En desarrollo` = "Aumentar diversificación y frecuencia",
  `Compra única reciente` = "Favorecer la segunda compra", `Destructores de valor` = "Mejorar la rentabilidad")

# Valores iniciales de los parámetros de las reglas.
.can_parametros <- c(soporte = 1, confianza = 20, lift = 1, canastas = 10, clientes = 5, adopcion = 25)

.can_introduccion <- list(
  .concepto("De qué se trata", "Busca qué productos suelen comprar juntos los clientes, para saber qué ofrecerle a",
            "quien ya compra uno y todavía no el otro."),
  .concepto("Cómo se hace", "Las compras de cada cliente se reúnen en canastas, por ejemplo las de un mes. Luego se",
            "cuenta en cuántas canastas aparece cada producto y en cuántas coinciden dos o más."),
  .concepto("Qué entrega", "Reglas del tipo «si compra A, también compra B», con su soporte (qué tan común es), su",
            "confianza (qué tan seguido se cumple) y su elevación (cuánto más de lo que se esperaría por casualidad)."),
  .concepto("Cómo usarlo", "En Portafolio, vea qué compran y qué tan diversificados están. En Asociaciones, qué se",
            "compra junto. En Evolución, si la relación se mantiene. En Oportunidades, a qué clientes ofrecerles qué."),
  .concepto("Qué no dice", "No prueba que un producto cause la compra del otro ni asegura la venta. Con pocas canastas",
            "la relación puede ser casualidad: para eso están los mínimos de los parámetros."))
.can_metodologia <- list(
  .concepto("Canasta", "Productos con sacos netos positivos en la unidad elegida. Por factura se usan los cierres del",
            "PyG y su fecha; en las demás, los pedidos vigentes y su fecha de creación."),
  .concepto("Soporte", "Canastas con A y B ÷ canastas analizadas."),
  .concepto("Confianza", "Canastas con A y B ÷ canastas con A."),
  .concepto("Elevación", "Confianza ÷ proporción de canastas con B. En inglés se conoce como lift."),
  .concepto("Exceso sobre lo esperado", "Soporte − (proporción con A × proporción con B)."),
  .concepto("Valor q", "Prueba exacta de Fisher con ajuste por comparaciones múltiples. Supone canastas",
            "independientes."),
  .concepto("Elevación mínima", "Se vuelven a sortear los clientes 300 veces y se toma el valor que se supera en el",
            "95 %. Tiene en cuenta que un cliente aporta varias canastas."),
  .concepto("Elevación anterior", "El mismo cálculo en el período anterior de igual duración."),
  .concepto("Relación de volumen", "Sacos de B ÷ sacos de A, solo en las canastas que tienen los dos."),
  .concepto("Sacos de referencia", "Sacos de A del cliente × relación de volumen × factor de adopción."),
  .concepto("Margen de referencia", "Sacos de referencia × lo que dejó en promedio cada saco cerrado de B, en COP."),
  .concepto("Margen", "Suma del MNFCC de los cierres del PyG."),
  .concepto("Margen US¢/lb", "MNFCC ÷ (sacos × tasa de la factura × 1,54322), en centavos de dólar por libra, como en",
            "Presupuesto. Solo usa cierres con peso y tasa: sus sacos están en «Sacos con cierre». La tasa promedio",
            "pondera por sacos la tasa de cada factura."),
  .concepto("Filtros", "Cambian la población: con una región o un segmento elegidos, las reglas salen solo de ellos."))
.can_glosario <- list(
  .concepto("Producto", "La marca o el nombre comercial de la línea, según el nivel elegido, sin homologar."),
  .concepto("Regla A → B", "Quien compra A también suele comprar B. No indica causa ni orden de compra."),
  .concepto("Asociación relevante", "Cumple todos los mínimos y su elevación mínima es mayor que 1."),
  .concepto("Estado de la regla", "Consolidada: también tenía una elevación mayor que 1 en el período anterior.",
            "Emergente: no la tenía. Nueva: antes no había canastas con los dos productos para compararla. Por",
            "confirmar: su elevación mínima no pasa de 1."),
  .concepto("No concluyente", "Combinación con menos canastas conjuntas que el mínimo."),
  .concepto("Oportunidad", "Cliente que compra A, no compró B en el período, está activo y no está descartado. Se",
            "cuenta una vez por producto, con la regla de más confianza."),
  .concepto("Factor de adopción", "Supuesto comercial. Las referencias son un escenario, no un pronóstico de ventas."))

# Gráficas ----

# Red de las reglas de dos productos: el nodo crece con la medida y la flecha se engrosa con el soporte.
.can_red <- function(reglas, productos, medida) {
  r <- utils::head(reglas[lengths(reglas$Productos) == 1L, , drop = FALSE], 25L)
  validate(need(nrow(r) > 0L, "Sin reglas de dos productos para dibujar."))
  nodos <- sort(unique(c(r$Antecedente, r$Consecuente)))
  angulo <- 2 * pi * (seq_along(nodos) - 1) / length(nodos)
  x <- stats::setNames(cos(angulo), nodos)
  y <- stats::setNames(sin(angulo), nodos)
  valor <- abs(productos[[medida]][match(nodos, productos$Producto)])
  flechas <- lapply(seq_len(nrow(r)), function(i) {
    list(x = x[[r$Consecuente[i]]], y = y[[r$Consecuente[i]]], ax = x[[r$Antecedente[i]]], ay = y[[r$Antecedente[i]]],
         xref = "x", yref = "y", axref = "x", ayref = "y", text = "", showarrow = TRUE, arrowhead = 2, arrowsize = 0.8,
         standoff = 14, startstandoff = 10, arrowwidth = 1 + 4 * r$Soporte[i] / max(r$Soporte), opacity = 0.7,
         arrowcolor = if (r$LiftMinimo[i] > 1) .ana_colores[["rojo"]] else .ana_colores[["claro"]])
  })
  texto <- vapply(nodos, function(n) {
    salen <- r$Consecuente[r$Antecedente == n]
    paste0("<b>", htmltools::htmlEscape(n), "</b><br>", names(.can_medidas_producto)[.can_medidas_producto == medida],
           ": ", .ana_texto(productos[[medida]][match(n, productos$Producto)], .can_formatos[[medida]]),
           if (length(salen)) paste0("<br>Lleva a: ", htmltools::htmlEscape(paste(salen, collapse = ", "))))
  }, character(1))
  p <- plotly::plot_ly(x = unname(x), y = unname(y), type = "scatter", mode = "markers+text", height = 420,
    text = htmltools::htmlEscape(nodos), textposition = ifelse(unname(y) >= 0, "top center", "bottom center"),
    hovertext = unname(texto), hovertemplate = "%{hovertext}<extra></extra>", cliponaxis = FALSE,
    marker = list(size = 14 + 26 * sqrt(valor / max(valor, 1e-9, na.rm = TRUE)), color = .ana_colores[["grafito"]],
                  line = list(color = "#FFFFFF", width = 2)))
  eje <- list(visible = FALSE, range = c(-1.45, 1.45))
  .presupuesto_plot(p, list(hovermode = "closest", annotations = flechas, xaxis = eje, yaxis = eje, showlegend = FALSE,
                            margin = list(l = 10, r = 10, t = 10, b = 10)))
}

# Interfaz ----

CanastaUI <- function(id) {
  ns <- NS(id)
  hoy <- .HoyProductos()
  numero <- function(campo, etiqueta, ...) {
    .ana_columna(racafeForms::racafeInputNumeric(campo, etiqueta, value = .can_parametros[[campo]], min = 0, ns = ns,
                                                 ...))
  }
  portafolio <- tagList(
    fluidRow(
      .ana_mitad(.titulo_seccion("Penetración de productos",
                                 .ana_control(ns, "medida", NULL, .can_medidas_producto, empty = FALSE),
                                 "Los 20 primeros. Haga clic en una barra para ver sus clientes."),
                 .prosp_grafica_ui(ns("productos"), 440)),
      .ana_mitad(.titulo_seccion("Diversificación de clientes",
                                 descripcion = "Clientes según cuántos productos distintos compraron en el período."),
                 .prosp_grafica_ui(ns("diversidad"), 200), .prosp_tabla_ui(ns("grupos"), searchable = FALSE))))
  asociaciones <- tagList(
    .titulo_seccion("Reglas de asociación", descripcion = paste("Haga clic en una regla para ver los clientes que",
      "compran esos productos juntos y su evolución.")),
    .prosp_tabla_ui(ns("reglas")),
    .titulo_seccion("Matriz de productos", .ana_control(ns, "matriz", NULL, .can_matrices, empty = FALSE),
      "Los 12 productos con más clientes. Haga clic en una celda para ver quién compra los dos.", lectura = list(
        .concepto("Elevación", "Rojo: se compran juntos más de lo esperado. Gris oscuro: menos de lo esperado, sin que",
                  "eso signifique que uno reemplaza al otro."),
        .concepto("Confianza", "Lea por filas: de quienes compran el producto de la fila, qué parte compra el de la",
                  "columna. No es igual en las dos direcciones."),
        .concepto("Diagonal", "En canastas, clientes, soporte, sacos y margen muestra el producto solo."),
        .concepto("n. c.", "No concluyente: muy pocas canastas conjuntas."),
        .concepto("Al pasar el cursor", "Los dos productos y la medida elegida."))),
    .prosp_grafica_ui(ns("mapa"), 440),
    fluidRow(
      .ana_mitad(.titulo_seccion("Comparación de reglas",
        .ana_control(ns, "burbuja", NULL, c("Tamaño: sacos" = "Sacos", "Tamaño: clientes" = "Clientes",
                                              "Tamaño: margen" = "Margen"), empty = FALSE),
        lectura = list(
          .concepto("Derecha", "La combinación aparece en más canastas."),
          .concepto("Arriba", "Quien compra el primero compra más veces el segundo."),
          .concepto("Cuadrantes", "Los separan el soporte y la confianza promedio de las reglas."),
          .concepto("Color", "Entre más rojo, mayor elevación."),
          .concepto("Al pasar el cursor", "La regla, su soporte, confianza y elevación, y los sacos y el margen de",
                    "las canastas que la cumplen."))),
        .prosp_grafica_ui(ns("dispersion"), 420)),
      .ana_mitad(.titulo_seccion("Red de productos",
        .ana_control(ns, "nodo", NULL, c("Tamaño: clientes" = "Clientes", "Tamaño: sacos" = "Sacos",
                                           "Tamaño: margen" = "Margen"), empty = FALSE),
        lectura = list(
          .concepto("Flechas", "Van del producto que se compra al que suele acompañarlo; más gruesas si la combinación",
                    "aparece más. En gris, las que están por confirmar."),
          .concepto("Alcance", "Las 25 reglas de dos productos con mayor elevación."),
          .concepto("Al pasar el cursor", "El producto, la medida que define su tamaño y los productos a los que",
                    "lleva."))),
        .prosp_grafica_ui(ns("red"), 420))))
  evolucion <- tagList(
    fluidRow(column(12, class = "col-lg-6", .prosp_selector(ns, "regla", "Regla", NULL, empty = FALSE)),
             .ana_elegir(ns, "grano", "Ver por", c("Trimestre" = "trimestre", "Mes" = "mes"), empty = FALSE)),
    fluidRow(.ana_mitad(.titulo_seccion("Soporte y confianza"), .prosp_grafica_ui(ns("evolucion"), 300)),
             .ana_mitad(.titulo_seccion("Elevación",
                                                 descripcion = "Mayor que 1: se compran juntos más de lo esperado."),
                        .prosp_grafica_ui(ns("evolucion_lift"), 300))),
    .prosp_tabla_ui(ns("evolucion_tabla"), searchable = FALSE),
    .nota_pie_crm(paste("Últimos 8 períodos; el último puede estar incompleto. Con pocas canastas las medidas cambian",
                        "mucho de un período a otro.")))
  oportunidades <- tagList(
    .titulo_seccion("Oportunidades por producto", descripcion = "Haga clic en una fila para ver los clientes."),
    .prosp_tabla_ui(ns("por_producto")),
    .titulo_seccion("Oportunidades por segmento RFMV"), .prosp_tabla_ui(ns("por_segmento"), searchable = FALSE),
    .nota_pie_crm(paste("Los sacos y el margen de referencia son un escenario con el factor de adopción elegido. No",
                        "son una venta esperada, y la confianza de una regla no es la probabilidad de vender.")))
  div(class = "crm-vista", .ana_encabezado(ns, .vistas[[id]]$titulo, metodologia = .can_introduccion),
      fluidRow(.ana_columna(racafeForms::racafeInputDateRange("periodo", "Período de observación",
                 start = .ana_ventana(12L)(hoy) + 1, end = hoy, max = hoy, ns = ns)),
               .ana_elegir(ns, "unidad", "Unidad de análisis", .can_unidades, empty = FALSE),
               .ana_elegir(ns, "nivel", "Producto", c("Nombre comercial", "Marca"), empty = FALSE),
               .ana_filtro_ui(ns, "Segmento", "Segmento RFMV")),
      .plegable_crm(ns("parametros"), "Parámetros de las reglas", fluidRow(
        numero("soporte", "Soporte mínimo", suffix = "%", max = 100),
        numero("confianza", "Confianza mínima", suffix = "%", max = 100), numero("lift", "Elevación mayor que"),
        numero("canastas", "Canastas conjuntas, mínimo"), numero("clientes", "Clientes conjuntos, mínimo"),
        numero("adopcion", "Factor de adopción", suffix = "%", max = 100),
        .ana_elegir(ns, "antecedente", "Producto de origen", NULL, multiple = TRUE, empty_label = "Todos"),
        .ana_elegir(ns, "consecuente", "Producto asociado", NULL, multiple = TRUE, empty_label = "Todos"))),
      uiOutput(ns("estado")),
      .titulo_seccion("Indicadores", .boton(ns("ver_todos"), "Ver clientes", "table-list"),
                      metodologia = .can_metodologia, glosario = .can_glosario), uiOutput(ns("kpis")),
      racafeForms::racafeTabs(id = ns("seccion"), engine = "bs4dash", tabPanel("Portafolio", portafolio),
                              tabPanel("Asociaciones", asociaciones), tabPanel("Evolución", evolucion),
                              tabPanel("Oportunidades", oportunidades)))
}

# Servidor ----

Canasta <- function(id, datos, consultar) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    elegido <- .ana_modal(session)
    base <- reactive({
      d <- datos$clientes()
      d$Segmento <- datos$segmento(d$PerCod)
      # Solo se le ofrece a quien sigue comprando.
      d$gestionable <- d$Estado %in% .etapas_crm[c("CLIENTE_NUEVO", "CLIENTE_ACTIVO")]
      d
    })
    clientes <- .ana_filtro(input, session, base, "Segmento")
    observeEvent(input$restablecer, {
      hoy <- .HoyProductos()
      racafeForms::racafeUpdateDateRange(session, "periodo", start = .ana_ventana(12L)(hoy) + 1, end = hoy)
      iniciales <- list(unidad = "mes", nivel = "Nombre comercial", antecedente = character(),
                        consecuente = character())
      for (campo in names(iniciales)) racafeForms::racafeUpdateSelect(session, campo, selected = iniciales[[campo]])
      for (campo in names(.can_parametros)) {
        racafeForms::racafeUpdateNumeric(session, campo, value = .can_parametros[[campo]])
      }
    })
    # Parámetros ----
    fechas <- reactive({
      rango <- input$periodo
      validate(need(length(rango) == 2L && !anyNA(rango) && rango[1L] < rango[2L], "Elija la fecha inicial y la final"))
      c(rango[1L], min(rango[2L], datos$corte()))
    })
    limites <- reactive({
      x <- lapply(stats::setNames(nm = c("soporte", "confianza", "lift", "canastas", "clientes")), function(campo) {
        valor <- suppressWarnings(as.numeric(input[[campo]]))
        validate(need(length(valor) == 1L && is.finite(valor) && valor >= 0, "Revise los parámetros de las reglas."))
        valor
      })
      validate(need(x$canastas >= 1 && x$soporte <= 100 && x$confianza <= 100, "Revise los parámetros de las reglas."))
      utils::modifyList(x, list(soporte = x$soporte / 100, confianza = x$confianza / 100))
    })
    # Canastas ----
    movimientos <- reactive({
      x <- .can_movimientos(datos$base_canastas(), req(input$unidad), req(input$nivel))
      validate(need(!is.null(x), "Pendiente de pedidos o de cierres del PyG."))
      x[x$PerCod %in% clientes()$PerCod, , drop = FALSE]
    })
    canastas <- reactive({
      d <- .can_canastas(movimientos(), input$unidad, fechas()[1L], fechas()[2L])
      validate(need(nrow(d) > 0L, "Sin compras con ese producto en el período y los filtros activos."))
      d
    })
    previas <- reactive({
      dias <- as.numeric(diff(fechas())) + 1
      .can_canastas(movimientos(), input$unidad, fechas()[1L] - dias, fechas()[1L] - 1)
    })
    todas <- reactive({
      tryCatch(.can_reglas(canastas(), limites(), previas()), error = function(e) {
        if (inherits(e, "shiny.silent.error")) stop(e)
        validate(need(FALSE, conditionMessage(e)))
      })
    })
    observe({
      req(.visible_crm("kpis"))
      productos <- sort(unique(canastas()$producto))
      for (campo in c("antecedente", "consecuente")) {
        racafeForms::racafeUpdateSelect(session, campo, choices = productos,
                                        selected = intersect(isolate(input[[campo]]), productos))
      }
    })
    reglas <- reactive({
      r <- todas()
      if (is.null(r)) return(NULL)
      if (length(input$antecedente)) {
        r <- r[vapply(r$Productos, function(x) any(x %in% input$antecedente), logical(1)), , drop = FALSE]
      }
      if (length(input$consecuente)) r <- r[r$Consecuente %in% input$consecuente, , drop = FALSE]
      if (nrow(r)) r
    })
    con_reglas <- reactive({
      validate(need(!is.null(reglas()), paste("Ninguna combinación cumple los mínimos. Amplíe el período o reduzca los",
                                              "parámetros de las reglas.")))
      reglas()
    })
    relevantes <- reactive(if (!is.null(reglas())) reglas()[reglas()$LiftMinimo > 1, , drop = FALSE])
    adopcion <- reactive({
      x <- suppressWarnings(as.numeric(input$adopcion))
      validate(need(length(x) == 1L && is.finite(x) && x >= 0 && x <= 100, "El factor de adopción va de 0 a 100."))
      x / 100
    })
    oportunidades <- reactive({
      r <- relevantes()
      if (!is.null(r) && !nrow(r)) r <- NULL
      x <- .can_oportunidades(canastas(), r, movimientos()[movimientos()$fecha < fechas()[1L], , drop = FALSE],
                              clientes(), adopcion())
      if (!is.null(x)) x$Segmento <- clientes()$Segmento[match(x$PerCod, clientes()$PerCod)]
      x
    })
    productos <- reactive(.can_productos(canastas()))
    por_cliente <- reactive(.can_clientes(canastas()))
    juntos <- function(...) unique(canastas()$PerCod[canastas()$canasta %in% .can_con(canastas(), c(...))])
    output$estado <- renderUI({
      x <- movimientos()
      x <- x[which(x$fecha >= fechas()[1L] & x$fecha <= fechas()[2L]), , drop = FALSE]
      sin <- .presupuesto_razon(sum(x$sacos[is.na(x$producto)], na.rm = TRUE), sum(x$sacos, na.rm = TRUE))
      tags$small(class = "text-muted", paste0("Del ", .formato_fecha_crm(fechas()[1L]), " al ",
        .formato_fecha_crm(fechas()[2L]), if (isTRUE(sin > 0)) paste0(" · ", .presupuesto_formato(sin, "percent"),
          " de los sacos no tiene ", tolower(input$nivel), " y no entra en las canastas")))
    })
    # Indicadores ----
    .ana_cajas(output, ns, "kpis", .can_cajas, reactive({
      d <- canastas()
      x <- por_cliente()
      n <- function(v) .presupuesto_formato(v, "entero")
      p <- function(a, b) .presupuesto_formato(.presupuesto_razon(a, b), "percent")
      o <- oportunidades()
      cestas <- length(unique(d$canasta))
      varios <- sum(x$Productos > 1L)
      list(c(n(nrow(x)), n(cestas), n(nrow(productos())), .prosp_decimal(nrow(d) / cestas), n(varios), n(sum(d$sacos)),
             .ana_millones(sum(d$margen)), n(NROW(relevantes())), n(NROW(o))),
           c("Con compras en el período", names(.can_unidades)[.can_unidades == input$unidad],
             paste("Nivel:", input$nivel), paste(p(sum(table(d$canasta) > 1L), cestas), "tienen más de uno"),
             paste(p(varios, nrow(x)), "de los clientes"), "Sacos de 70 kg",
             paste("Cierres de", p(sum(d$cerrados), sum(d$sacos)), "de los sacos"),
             paste("De", n(NROW(reglas())), "reglas que cumplen los mínimos"),
             paste(n(length(unique(o$PerCod))), "clientes")))
    }), c("Clientes multiproducto", "Oportunidades de venta"), function(caja) {
      elegido$fijar(caja, if (caja == "Clientes multiproducto") por_cliente()$PerCod[por_cliente()$Productos > 1L] else
        unique(oportunidades()$PerCod))
    })
    observeEvent(input$ver_todos, elegido$fijar("Clientes", por_cliente()$PerCod))
    # Portafolio ----
    output$productos <- plotly::renderPlotly({
      medida <- req(input$medida)
      x <- productos()[order(-productos()[[medida]]), , drop = FALSE]
      x <- utils::head(x, 20L)
      .ana_clicable(.ana_barras(stats::setNames(x[[medida]], x$Producto),
                                names(.can_medidas_producto)[.can_medidas_producto == medida], .can_formatos[[medida]],
                                440, if (medida == "MargenLibra") .ana_calculo(x)), ns("productos"))
    })
    .ana_clic(session, "productos", function(punto) {
      nombre <- productos()$Producto[match(punto$y, htmltools::htmlEscape(productos()$Producto))]
      elegido$fijar(paste("Compran", nombre), juntos(nombre))
    })
    grupos <- reactive(.can_diversificacion(por_cliente()))
    output$diversidad <- plotly::renderPlotly({
      x <- grupos()[grupos()$Grupo != "TOTAL", , drop = FALSE]
      .ana_clicable(.ana_barras(stats::setNames(x$Clientes, x$Grupo), "Clientes", alto = 200), ns("diversidad"))
    })
    .ana_clic(session, "diversidad", function(punto) {
      elegido$fijar(paste("Diversificación:", punto$y), por_cliente()$PerCod[por_cliente()$Diversidad == punto$y])
    })
    .ana_tabla("grupos", grupos, c(Grupo = "Diversificación", Clientes = "Clientes", Parte = "% clientes",
      Sacos = "Sacos", Margen = "MNFCC", SacosLibra = "Sacos con cierre", Tasa = "Tasa promedio",
      MargenLibra = "Margen US¢/lb", Canastas = "Canastas por cliente"),
      c(.can_formatos[c("Clientes", "Parte", "Sacos", "Margen", "SacosLibra", "Tasa", "MargenLibra")],
        Canastas = "decimal"),
      searchable = FALSE, nombre_archivo = "canasta_diversificacion")
    # Asociaciones ----
    tabla <- .ana_tabla("reglas", con_reglas, c(Antecedente = "Si compra", Consecuente = "También compra",
      Estado = "Estado", Canastas = "Canastas", Clientes = "Clientes", Soporte = "Soporte", Confianza = "Confianza",
      Lift = "Elevación", LiftMinimo = "Elevación mínima", LiftPrevio = "Elevación anterior",
      Leverage = "Exceso sobre lo esperado",
      ValorQ = "Valor q", SacosA = "Sacos A", SacosB = "Sacos B", Sacos = "Sacos conjuntos",
      Relacion = "Relación B/A", MargenA = "MNFCC A", MargenB = "MNFCC B", Margen = "MNFCC conjunto",
      SacosLibra = "Sacos con cierre", Tasa = "Tasa promedio", MargenLibra = "Margen US¢/lb",
      Potenciales = "Clientes potenciales"), .can_formatos, id_col = "Regla",
      modo_seleccion = "fila", nombre_archivo = "canasta_reglas")
    ver_regla <- function(regla) {
      r <- con_reglas()[con_reglas()$Regla == regla, , drop = FALSE]
      if (!nrow(r)) return(invisible(NULL))
      racafeForms::racafeUpdateSelect(session, "regla", selected = r$Nombre)
      elegido$fijar(r$Nombre, juntos(r$Productos[[1L]], r$Consecuente))
    }
    observeEvent(tabla$seleccion(), {
      regla <- tabla$seleccion()$fila$Regla
      tabla$limpiar()
      ver_regla(regla)
    })
    matriz <- reactive({
      principales <- utils::head(productos()[order(-productos()$Clientes, -productos()$Sacos), "Producto"], 12L)
      .can_matriz(canastas(), req(input$matriz), principales, limites()$canastas)
    })
    output$mapa <- plotly::renderPlotly({
      m <- matriz()
      medida <- input$matriz
      validate(need(nrow(m) > 1L, "Se necesitan dos productos o más."))
      pocas <- is.infinite(m)
      m[pocas] <- NA
      textos <- matrix(vapply(m, .ana_texto, character(1), if (medida == "Margen") "entero" else
        .can_formatos[[medida]]), nrow(m))
      textos[is.na(m)] <- ""
      textos[pocas] <- "n. c."
      # La celda no concluyente se dibuja en gris para que su texto se vea.
      centro <- if (medida == "Lift") 1
      m[pocas] <- if (is.null(centro)) 0 else centro
      dimnames(m) <- lapply(dimnames(m), function(x) htmltools::htmlEscape(strtrim(x, 22L)))
      colnames(m) <- vapply(strwrap(colnames(m), 11L, simplify = FALSE), paste, character(1), collapse = "<br>")
      titulos <- if (medida == "Confianza") c(x = "También compra", y = "Si compra") else
        c(x = "Producto", y = "Producto")
      .ana_clicable(.ana_mapa(m, titulos, "entero", paste0(names(.can_matrices)[.can_matrices == medida], ":"), 440,
                              centro = centro, textos = textos), ns("mapa"))
    })
    .ana_clic(session, "mapa", function(punto) {
      # El clic trae la posición: los nombres del eje están recortados.
      lugar <- unlist(punto$pointNumber)
      nombres <- rownames(matriz())
      a <- nombres[lugar[1L] + 1L]
      b <- nombres[lugar[2L] + 1L]
      elegido$fijar(if (a == b) paste("Compran", a) else paste(a, "y", b), juntos(a, b))
    })
    output$dispersion <- plotly::renderPlotly({
      r <- con_reglas()
      tamano <- abs(r[[req(input$burbuja)]])
      f <- function(campo) vapply(r[[campo]], .ana_texto, character(1), .can_formatos[[campo]])
      texto <- paste0("<b>", htmltools::htmlEscape(r$Nombre), "</b><br>Soporte: ", f("Soporte"), "<br>Confianza: ",
                      f("Confianza"), "<br>Elevación: ", f("Lift"), "<br>Sacos: ", f("Sacos"), "<br>Margen: ",
                      f("Margen"))
      p <- plotly::plot_ly(x = as.list(r$Soporte), y = as.list(r$Confianza), type = "scatter", mode = "markers",
        height = 420, customdata = as.list(r$Regla), hovertext = as.list(texto),
        hovertemplate = "%{hovertext}<extra></extra>",
        marker = list(size = as.list(9 + 25 * sqrt(tamano / max(tamano, 1e-9))), color = as.list(r$Lift),
                      colorscale = list(list(0, "#F0B9B3"), list(1, "#B3001B")), showscale = nrow(r) > 1L,
                      colorbar = list(title = "Elevación", thickness = 10, len = 0.6), opacity = 0.85,
                      line = list(color = "#FFFFFF", width = 1)))
      eje <- function(titulo) list(title = list(text = titulo, standoff = 12), tickformat = ".1%", automargin = TRUE)
      cuadrantes <- .ana_cuadrantes(r$Soporte, r$Confianza, c("Poco común, se cumple más", "Común, se cumple más",
        "Poco común, se cumple menos", "Común, se cumple menos"), c("percent", "percent"))
      .ana_clicable(.presupuesto_plot(p, list(hovermode = "closest", showlegend = FALSE,
                                              margin = list(l = 60, t = 30, b = 60), shapes = cuadrantes$shapes,
                                              annotations = cuadrantes$annotations,
                                              xaxis = eje("Soporte"),
                                              yaxis = c(eje("Confianza"), list(range = cuadrantes$rango)))),
                    ns("dispersion"))
    })
    .ana_clic(session, "dispersion", function(punto) ver_regla(unlist(punto$customdata)[1L]))
    output$red <- plotly::renderPlotly(.can_red(con_reglas(), productos(), req(input$nodo)))
    # Evolución ----
    observe({
      req(.visible_crm("kpis"))
      nombres <- if (is.null(reglas())) character() else reglas()$Nombre
      actual <- isolate(input$regla)
      racafeForms::racafeUpdateSelect(session, "regla", choices = nombres,
                                      selected = if (isTRUE(actual %in% nombres)) actual else utils::head(nombres, 1L))
    })
    evolucion <- reactive({
      r <- con_reglas()[con_reglas()$Nombre == req(input$regla), , drop = FALSE]
      req(nrow(r) == 1L)
      validate(need(input$unidad != "periodo", "Elija otra unidad de análisis: una canasta por período no evoluciona."))
      .can_evolucion(movimientos(), input$unidad, req(input$grano), fechas()[2L], r$Productos[[1L]], r$Consecuente)
    })
    serie <- function(campos, colores, formato, ...) {
      m <- as.matrix(evolucion()[campos])
      dimnames(m) <- list(evolucion()$Grupo, names(colores))
      .ana_lineas(m, colores, formato, ...)
    }
    output$evolucion <- plotly::renderPlotly({
      serie(c("Soporte", "Confianza"), c(Soporte = .ana_colores[["grafito"]], Confianza = .ana_colores[["rojo"]]),
            "percent")
    })
    output$evolucion_lift <- plotly::renderPlotly({
      p <- serie("Lift", c(`Elevación` = .ana_colores[["rojo"]]), "unit")
      plotly::layout(p, shapes = list(list(type = "line", x0 = 0, x1 = 1, xref = "paper", y0 = 1, y1 = 1,
                                           line = list(color = "#6B7280", dash = "dot"))))
    })
    .ana_tabla("evolucion_tabla", reactive(evolucion()[rev(seq_len(nrow(evolucion()))), , drop = FALSE]),
      c(Grupo = "Período", Canastas = "Canastas", Clientes = "Clientes", Soporte = "Soporte", Confianza = "Confianza",
        Lift = "Elevación", Sacos = "Sacos", Margen = "Margen"), .can_formatos, searchable = FALSE,
      nombre_archivo = "canasta_evolucion")
    # Oportunidades ----
    con_oportunidades <- reactive({
      validate(need(!is.null(oportunidades()), "Sin oportunidades con las reglas relevantes del período."))
      oportunidades()
    })
    etiquetas <- c(Clientes = "Clientes potenciales", Nunca = "Nunca lo compraron", Confianza = "Confianza",
                   Lift = "Elevación", SacosOrigen = "Sacos actuales", MargenOrigen = "Margen actual",
                   SacosRef = "Sacos de referencia", MargenRef = "Margen de referencia")
    por_producto <- reactive({
      x <- .can_resumen_oportunidades(con_oportunidades(), c("Origen", "Recomendado"))
      cbind(Fila = seq_len(nrow(x)), x)
    })
    lista <- .ana_tabla("por_producto", por_producto,
      c(Origen = "Compra hoy", Recomendado = "Producto recomendado", etiquetas), .can_formatos, id_col = "Fila",
      modo_seleccion = "fila", nombre_archivo = "canasta_oportunidades")
    observeEvent(lista$seleccion(), {
      x <- lista$seleccion()$fila
      lista$limpiar()
      o <- oportunidades()
      elegido$fijar(paste("Ofrecer", x$Recomendado), o$PerCod[o$Origen == x$Origen & o$Recomendado == x$Recomendado])
    })
    segmentos <- .ana_tabla("por_segmento", reactive({
      x <- .can_resumen_oportunidades(con_oportunidades(), "Segmento")
      x$Accion <- .can_accion(x$Segmento)
      x
    }), c(Segmento = "Segmento RFMV", etiquetas[c("Clientes", "Nunca")], etiquetas[c("SacosRef", "MargenRef")],
          Accion = "Estrategia"), .can_formatos, id_col = "Segmento", modo_seleccion = "fila", searchable = FALSE,
      nombre_archivo = "canasta_segmentos")
    observeEvent(segmentos$seleccion(), {
      segmento <- segmentos$seleccion()$fila$Segmento
      segmentos$limpiar()
      elegido$fijar(paste("Oportunidades:", segmento), oportunidades()$PerCod[oportunidades()$Segmento == segmento])
    })
    # Detalle ----
    detalle <- reactive({
      x <- elegido$aplicar(por_cliente())
      ficha <- clientes()[match(x$PerCod, clientes()$PerCod), , drop = FALSE]
      propios <- c("Cliente", "Responsable", "region", "comprador", "Segmento")
      x[propios] <- ficha[propios]
      o <- oportunidades()
      campos <- c("Recomendado", "Origen", "Historia", "MismaRegion", "Soporte", "Confianza", "Lift", "SacosRef",
                  "MargenRef")
      x[campos] <- if (is.null(o)) NA else o[match(x$PerCod, o$PerCod), campos]
      x$Accion <- ifelse(is.na(x$Recomendado), NA, .can_accion(x$Segmento))
      x[order(is.na(x$Recomendado), -x$Sacos), , drop = FALSE]
    })
    tabla_clientes <- .ana_tabla("detalle", detalle, c(PerCod = "Código", Cliente = "Cliente",
      Responsable = "Asesor", region = "Región", comprador = "Tipo de comprador", Segmento = "Segmento RFMV",
      Productos = "Productos", Portafolio = "Portafolio", Ultima = "Última compra", Canastas = "Canastas",
      Sacos = "Sacos", Margen = "MNFCC", SacosLibra = "Sacos con cierre", Tasa = "Tasa promedio",
      MargenLibra = "Margen US¢/lb", Recomendado = "Producto recomendado",
      Origen = "Porque compra", Historia = "Relación con el producto", MismaRegion = "Se vende en su región",
      Soporte = "Soporte", Confianza = "Confianza", Lift = "Elevación", SacosRef = "Sacos de referencia",
      MargenRef = "Margen de referencia", Accion = "Acción sugerida"), .can_formatos, id_col = "PerCod",
      modo_seleccion = "fila", nombre_archivo = "canasta_clientes")
    observeEvent(tabla_clientes$seleccion(), {
      codigo <- tabla_clientes$seleccion()$fila$PerCod
      tabla_clientes$limpiar()
      abierto(codigo)
      x <- por_cliente()[por_cliente()$PerCod == codigo, , drop = FALSE]
      ficha <- clientes()[clientes()$PerCod == codigo, , drop = FALSE]
      dato <- function(etiqueta, valor) racafeForms::racafeInfoItem(etiqueta, valor, empty = "Sin dato")
      showModal(racafeForms::racafeModalDetail(title = "Portafolio del cliente", size = "subventana1",
        easy_close = TRUE, .titulo_dato(.cliente_etiqueta(codigo, ficha$Cliente)),
        racafeForms::racafeInfoGrid(columns = 4, dato("Segmento RFMV", ficha$Segmento),
          dato("Productos distintos", x$Productos), dato("Última compra", .formato_fecha_crm(x$Ultima)),
          dato("Sacos", .ana_texto(x$Sacos, "entero"))),
        .titulo_seccion("Frente a clientes similares", descripcion = paste("Los demás clientes del segmento",
                                                                         ficha$Segmento, "que pasan los filtros.")),
        .prosp_tabla_ui(ns("ficha"), searchable = FALSE),
        .titulo_seccion("Productos recomendados"), .prosp_tabla_ui(ns("ficha_recomendados"), searchable = FALSE),
        div(class = "d-flex flex-wrap", style = "gap:8px;", elegido$boton(),
            .boton(ns("consultar"), "Consulta por cliente", "user"))))
    })
    abierto <- reactiveVal(NULL)
    .ana_tabla("ficha", reactive({
      codigo <- req(abierto())
      segmento <- clientes()$Segmento[clientes()$PerCod == codigo]
      similares <- setdiff(clientes()$PerCod[clientes()$Segmento == segmento], codigo)
      suyo <- canastas()[canastas()$PerCod == codigo, , drop = FALSE]
      otros <- canastas()[canastas()$PerCod %in% similares, , drop = FALSE]
      nombres <- unique(c(suyo$producto, otros$producto))
      clientes_similares <- length(unique(otros$PerCod))
      x <- data.frame(Producto = nombres, Sacos = .ana_sumar(suyo$producto, suyo$sacos, nombres),
        Similares = .presupuesto_razon(vapply(nombres, function(n) length(unique(otros$PerCod[otros$producto == n])),
                                              integer(1)), clientes_similares),
        ParteSimilares = .presupuesto_razon(.ana_sumar(otros$producto, otros$sacos, nombres), sum(otros$sacos)))
      x$Parte <- .presupuesto_razon(x$Sacos, sum(x$Sacos))
      x[order(-x$Sacos, -x$Similares), , drop = FALSE]
    }), c(Producto = "Producto", Sacos = "Sacos", Parte = "% de sus sacos", ParteSimilares = "% de sacos, similares",
          Similares = "Similares que lo compran"),
      c(Sacos = "entero", Parte = "percent", ParteSimilares = "percent", Similares = "percent"), id_col = "Producto",
      searchable = FALSE, nombre_archivo = "canasta_portafolio")
    .ana_tabla("ficha_recomendados", reactive({
      o <- oportunidades()
      o <- if (!is.null(o)) o[o$PerCod == req(abierto()), , drop = FALSE]
      validate(need(NROW(o) > 0L, "Sin productos para recomendar con las reglas del período."))
      o
    }), c(Recomendado = "Producto", Origen = "Porque compra", Historia = "Relación con el producto",
          Confianza = "Confianza", Lift = "Elevación", SacosRef = "Sacos de referencia",
          MargenRef = "Margen de referencia"),
      .can_formatos, id_col = "Recomendado", searchable = FALSE, nombre_archivo = "canasta_recomendados")
    observeEvent(input$consultar, {
      removeModal()
      consultar(abierto())
    })
  })
}

# Estrategia de canasta de cada segmento RFMV.
.can_accion <- function(segmento) {
  accion <- unname(.can_acciones[segmento])
  ifelse(is.na(accion), ifelse(grepl("riesgo", segmento), "Recuperar la relación comercial",
                               "Evaluar el potencial de recuperación"), accion)
}
