# Cohortes de clientes ----

# Cohorte de cada cliente en el período; «Reactivado» ya había sido cliente, pero estaba descartado al inicio.
.coh_colores <- c(Inicial = "#48515A", Nuevo = "#D8A145", Reactivado = "#97702E")
.coh_nombres <- c(Inicial = "Población inicial", Nuevo = "Clientes nuevos", Reactivado = "Reactivados")
.coh_dimensiones <- c("Responsable" = "Responsable", "Región" = "region", "Tipo de comprador" = "comprador",
                      "Foco" = "foco")
.coh_medidas <- c("Activos" = "activos", "Permanencia como cliente" = "permanencia", "Compra en el período" = "compra",
                  "Sacos" = "sacos", "Margen (COP millones)" = "margen",
                  "Pedidos por cliente con compra" = "frecuencia")
.coh_cajas <- c(`Población inicial` = "users", `Captación acumulada` = "user-plus", Reactivaciones = "rotate-left",
                `Descartes acumulados` = "user-minus", `Población final` = "people-group",
                `Crecimiento neto` = "arrow-trend-up", `Retención de población inicial` = "user-check",
                `Retención de clientes nuevos` = "user-clock", `Participación de clientes nuevos` = "chart-pie",
                `Descartes por mes` = "calendar-minus")

.coh_metodologia <- list(
  .concepto("Población", "Población anterior + altas + reactivaciones − descartes. Solo un descarte la reduce: quien",
            "deja de comprar pasa a «Por recuperar», pero sigue siendo cliente."),
  .concepto("Crecimiento neto", "Altas + reactivaciones − descartes. El relativo lo divide por la población inicial."),
  .concepto("Retención", "Clientes de la cohorte sin descartar ÷ población inicial o altas acumuladas, según el caso."),
  .concepto("Deserción", "1 − retención: los descartados al cierre."),
  .concepto("Descartes por mes", "Descartes del período ÷ suma de los clientes al empezar cada mes."),
  .concepto("Permanencia estimada", "1 ÷ descartes por mes. Supone que ese ritmo no cambia."),
  .concepto("Meses incompletos", "El primero y el último solo cuentan los días dentro del período elegido."),
  .concepto("Filtros", "Limitan los clientes con sus datos de hoy; todas las cifras usan los mismos clientes."))
.coh_glosario <- list(
  .concepto("Población inicial", "Clientes del día anterior a la fecha inicial, activos o por recuperar. No incluye a",
            "los descartados."),
  .concepto("Cliente nuevo", "Hizo su primer pedido vigente dentro del período. Sigue siendo nuevo hasta la fecha",
            "final."),
  .concepto("Reactivado", "Había sido cliente, estaba descartado al inicio y volvió durante el período. No es un",
            "cliente nuevo."),
  .concepto("Reactivación", "Movimiento de un cliente que vuelve después de un descarte, sea cual sea su cohorte."),
  .concepto("Descarte", "Se cerró a mano en Prospección. Solo existen desde que se registran allí."),
  .concepto("Por recuperar", "Cliente inactivo: pasó su ventana de compra sin un pedido nuevo. No sale de la",
            "población; su evolución está en Activos e inactivos."))

# Historia de estados ----

# Un renglón por cambio de estado de cada cliente, con su movimiento: alta, baja o reactivación. `descartes` trae los
# cambios de etapa con su cliente; con `ventana`, también es baja superar la ventana de compra.
.coh_historia <- function(pedidos, descartes, corte, ventana = FALSE) {
  validos <- which(pedidos$estado_original == "A" & !is.na(pedidos$PerCod) & pedidos$fecha_creacion <= corte)
  compras <- split(pedidos$fecha_creacion[validos], pedidos$PerCod[validos])
  descartes <- descartes[order(descartes$fecha), , drop = FALSE]
  descartes$dia <- .prosp_dia(descartes$fecha)
  descartes <- split(descartes[descartes$dia <= corte, , drop = FALSE], descartes$PerCod[descartes$dia <= corte])
  filas <- lapply(names(compras), function(cliente) {
    fechas <- sort(unique(compras[[cliente]]))
    ciclos <- vapply(seq_along(fechas), function(k) {
      if (k > 2L) stats::median(as.numeric(diff(fechas[seq_len(k)]))) else NA_real_
    }, numeric(1))
    vence <- fechas + .prosp_ventana_dias(ciclos)
    x <- descartes[[cliente]]
    dias <- sort(unique(c(fechas, if (ventana) vence + 1, x$dia)))
    dias <- dias[dias >= fechas[1L] & dias <= corte]
    ultima <- findInterval(dias, fechas)
    cambio <- findInterval(dias, x$dia)
    descartado <- rep(FALSE, length(dias))
    con_cambio <- cambio > 0L
    # Un pedido posterior al descarte lo devuelve a cliente.
    descartado[con_cambio] <- x$hacia[cambio[con_cambio]] %in% "DESCARTADO" &
      fechas[ultima[con_cambio]] <= x$dia[cambio[con_cambio]]
    vencido <- ventana & dias > vence[ultima]
    estado <- ifelse(descartado, "Descartado", ifelse(vencido, "Por recuperar", "Activo"))
    # Quien compra y se descarta el mismo día cuenta en las altas y en las bajas.
    if (estado[1L] != "Activo") {
      dias <- c(dias[1L], dias)
      estado <- c("Activo", estado)
    }
    previo <- c("", utils::head(estado, -1L))
    tipo <- ifelse(previo == "", "Alta", ifelse(estado == "Activo", "Reactivación",
                                                ifelse(previo == "Activo", "Baja", "")))
    data.frame(PerCod = cliente, fecha = dias, estado = estado, tipo = tipo)[estado != previo, , drop = FALSE]
  })
  vacia <- data.frame(PerCod = character(), fecha = as.Date(character()), estado = character(), tipo = character())
  do.call(rbind, c(list(vacia), filas))
}

# Último estado de cada cliente en una fecha; sin valor si todavía no había comprado.
.coh_estado <- function(historia, clientes, fecha) {
  h <- historia[historia$fecha <= fecha, , drop = FALSE]
  h <- h[!duplicated(h$PerCod, fromLast = TRUE), , drop = FALSE]
  h$estado[match(clientes, h$PerCod)]
}

# Período de observación ----

# Clientes que estuvieron activos en algún momento del período, con su cohorte y sus movimientos.
.coh_clientes <- function(historia, inicio, fin) {
  codigos <- unique(historia$PerCod)
  alta <- historia[historia$tipo == "Alta", , drop = FALSE]
  d <- data.frame(PerCod = codigos, Incorporacion = alta$fecha[match(codigos, alta$PerCod)],
                  EstadoInicial = .coh_estado(historia, codigos, inicio - 1),
                  Estado = .coh_estado(historia, codigos, fin))
  h <- historia[historia$fecha >= inicio & historia$fecha <= fin & nzchar(historia$tipo), , drop = FALSE]
  d$Cohorte <- ifelse(d$EstadoInicial %in% "Activo", "Inicial",
                      ifelse(d$PerCod %in% h$PerCod[h$tipo == "Alta"], "Nuevo",
                             ifelse(d$PerCod %in% h$PerCod[h$tipo == "Reactivación"], "Reactivado", NA)))
  # La baja que se muestra es la última del período; la reactivación, también.
  ultima <- function(tipo) {
    x <- h[h$tipo == tipo, , drop = FALSE]
    x <- x[!duplicated(x$PerCod, fromLast = TRUE), , drop = FALSE]
    x$fecha[match(d$PerCod, x$PerCod)]
  }
  d$Baja <- ultima("Baja")
  d$Reactivacion <- ultima("Reactivación")
  d <- d[!is.na(d$Cohorte), , drop = FALSE]
  rownames(d) <- NULL
  h$Cohorte <- d$Cohorte[match(h$PerCod, d$PerCod)]
  list(clientes = d, movimientos = h)
}

# Movimientos y población activa de cada mes; la primera fila es la población al inicio.
.coh_evolucion <- function(periodo, inicio, fin) {
  h <- periodo$movimientos
  d <- periodo$clientes
  meses <- format(seq(as.Date(format(inicio, "%Y-%m-01")), fin, by = "month"), "%Y-%m")
  mes <- factor(format(h$fecha, "%Y-%m"), meses)
  contar <- function(tipo, cohorte = names(.coh_colores)) {
    as.integer(table(mes[h$tipo == tipo & h$Cohorte %in% cohorte]))
  }
  x <- data.frame(Mes = c("Inicio", meses), Altas = c(0L, contar("Alta")),
                  Reactivaciones = c(0L, contar("Reactivación")), Bajas = c(0L, contar("Baja")))
  for (cohorte in names(.coh_colores)) {
    x[[paste0("Bajas", cohorte)]] <- c(0L, contar("Baja", cohorte))
    entradas <- contar("Alta", cohorte) + contar("Reactivación", cohorte)
    x[[cohorte]] <- cumsum(c(if (cohorte == "Inicial") sum(d$Cohorte == "Inicial") else 0L,
                             entradas - contar("Baja", cohorte)))
  }
  x$Poblacion <- x$Inicial + x$Nuevo + x$Reactivado
  x
}

# Totales del período a partir de su evolución.
.coh_totales <- function(x) {
  ultimo <- x[nrow(x), , drop = FALSE]
  inicial <- x$Poblacion[1L]
  altas <- sum(x$Altas)
  bajas <- sum(x$Bajas)
  neto <- altas + sum(x$Reactivaciones) - bajas
  list(inicial = inicial, altas = altas, reactivaciones = sum(x$Reactivaciones), bajas = bajas,
       final = ultimo$Poblacion, neto = neto, relativo = .presupuesto_razon(neto, inicial),
       retencion_inicial = .presupuesto_razon(ultimo$Inicial, inicial),
       retencion_nuevos = .presupuesto_razon(ultimo$Nuevo, altas),
       participacion = .presupuesto_razon(ultimo$Nuevo, ultimo$Poblacion),
       bajas_mes = .presupuesto_razon(bajas, sum(utils::head(x$Poblacion, -1L))))
}

# Valor y nota de cada caja, en el orden de .coh_cajas.
.coh_indicadores <- function(x) {
  t <- .coh_totales(x)
  n <- function(v) .presupuesto_formato(v, "entero")
  p <- function(v) .presupuesto_formato(v, "percent")
  ultimo <- x[nrow(x), , drop = FALSE]
  desercion <- function(retencion, bajas) paste0("Deserción: ", p(1 - retencion), " (", n(bajas), ")")
  list(c(n(t$inicial), n(t$altas), n(t$reactivaciones), n(t$bajas), n(t$final), n(t$neto), p(t$retencion_inicial),
         p(t$retencion_nuevos), p(t$participacion), p(t$bajas_mes)),
       c("Clientes el día anterior al período", "Clientes con su primer pedido", "Volvieron después de un descarte",
         paste("De la población inicial:", n(sum(x$BajasInicial))),
         paste("Reactivados:", n(ultimo$Reactivado)),
         paste("Crecimiento relativo:", p(t$relativo)), desercion(t$retencion_inicial, t$inicial - ultimo$Inicial),
         desercion(t$retencion_nuevos, t$altas - ultimo$Nuevo),
         paste("Nuevos al cierre:", n(ultimo$Nuevo)),
         paste("Permanencia estimada:", if (isTRUE(t$bajas_mes > 0)) paste(.prosp_decimal(1 / t$bajas_mes), "meses")
               else "sin descartes para medirla")))
}

# Tabla de conciliación: un indicador por fila y un mes por columna.
.coh_conciliacion <- function(x) {
  hay <- sum(x$Reactivaciones) > 0
  filas <- c("Población inicial" = "Inicial", "Altas del mes" = "Altas",
             if (hay) c("Reactivaciones del mes" = "Reactivaciones"),
             "Descartes de población inicial" = "BajasInicial", "Descartes de clientes nuevos" = "BajasNuevo",
             if (hay) c("Descartes de reactivados" = "BajasReactivado"), "Nuevos acumulados" = "Nuevo",
             if (hay) c("Reactivados" = "Reactivado"), "Población total" = "Poblacion")
  valores <- t(as.matrix(x[unname(filas)]))
  colnames(valores) <- c("Inicio", .etiquetas_mes_crm(x$Mes[-1L]))
  cbind(data.frame(Grupo = names(filas)), as.data.frame(valores, check.names = FALSE), row.names = NULL)
}

# Estado al inicio frente al estado al cierre, en número de clientes.
.coh_cambios <- function(clientes) {
  inicio <- ifelse(is.na(clientes$EstadoInicial), "Aún no era cliente", clientes$EstadoInicial)
  filas <- intersect(c("Activo", "Descartado", "Por recuperar", "Aún no era cliente"), inicio)
  columnas <- intersect(c("Activo", "Descartado", "Por recuperar"), clientes$Estado)
  x <- unclass(table(factor(inicio, filas), factor(clientes$Estado, columnas)))
  x <- rbind(x, TOTAL = colSums(x))
  data.frame(Grupo = rownames(x), as.data.frame(unclass(x)), Total = rowSums(x), check.names = FALSE, row.names = NULL)
}

# Antigüedad ----

# Tamaño de los grupos por fecha de primer pedido, en meses, para que quepan en el mapa.
.coh_grano <- function(inicio, fin) {
  meses <- .coh_indice(fin) - .coh_indice(inicio) + 1L
  if (meses <= 18L) 1L else if (meses <= 60L) 3L else 12L
}
.coh_indice <- function(fecha, grano = 1L) {
  (as.integer(format(fecha, "%Y")) * 12L + as.integer(format(fecha, "%m")) - 1L) %/% grano
}
.coh_etiqueta <- function(indice, grano) {
  anio <- (indice * grano) %/% 12L
  mes <- (indice * grano) %% 12L + 1L
  if (grano == 12L) as.character(anio) else if (grano == 3L) paste0("T", (mes + 2L) %/% 3L, " ", anio) else
    .etiquetas_mes_crm(sprintf("%d-%02d", anio, mes))
}

# Matriz de cohortes por fecha de primer pedido y tiempo transcurrido. Compara clientes con la misma antigüedad y deja
# vacío lo que aún no ha pasado. «Permanencia» y «Activos» leen el estado de `historia`. El margen
# sale de las operaciones del PyG y las demás medidas, de los pedidos.
.coh_antiguedad <- function(historia, pedidos, margenes, inicio, fin, medida) {
  alta <- historia[historia$tipo == "Alta" & historia$fecha >= inicio & historia$fecha <= fin, , drop = FALSE]
  if (!nrow(alta)) return(NULL)
  grano <- .coh_grano(inicio, fin)
  cohorte <- .coh_indice(alta$fecha, grano)
  indices <- sort(unique(cohorte))
  ultimo <- .coh_indice(fin, grano)
  edades <- 0:(ultimo - indices[1L])
  p <- if (medida == "margen") data.frame(PerCod = margenes$PerCod, fecha = margenes$fecha, valor = margenes$MNFCC) else
    with(pedidos[which(pedidos$estado_original == "A"), , drop = FALSE],
         data.frame(PerCod = PerCod, fecha = fecha_creacion, valor = sacos))
  p <- p[which(p$PerCod %in% alta$PerCod & p$fecha <= fin), , drop = FALSE]
  p$periodo <- .coh_indice(p$fecha, grano)
  # Cierre de cada período: el día anterior al siguiente, sin pasar de la fecha final.
  cierre <- function(indice) {
    siguiente <- (indice + 1L) * grano
    min(as.Date(sprintf("%d-%02d-01", siguiente %/% 12L, siguiente %% 12L + 1L)) - 1, fin)
  }
  estados <- lapply(stats::setNames(nm = indices[1L]:ultimo), function(i) {
    if (medida %in% c("permanencia", "activos")) .coh_estado(historia, alta$PerCod, cierre(i)) %in% "Activo"
  })
  medir <- function(grupos, edad) {
    grupos <- grupos[grupos + edad <= ultimo]
    if (!length(grupos)) return(NA_real_)
    base <- cohorte %in% grupos
    if (medida %in% c("permanencia", "activos")) {
      return(sum(vapply(grupos, function(g) sum(estados[[as.character(g + edad)]][cohorte == g]), 1)) / sum(base))
    }
    x <- p[p$periodo == cohorte[match(p$PerCod, alta$PerCod)] + edad & p$PerCod %in% alta$PerCod[base], , drop = FALSE]
    compran <- length(unique(x$PerCod))
    switch(medida, compra = compran / sum(base), sacos = sum(x$valor, na.rm = TRUE),
           margen = sum(x$valor, na.rm = TRUE) / 1e6,
           frecuencia = if (compran) nrow(x) / compran else 0)
  }
  matriz <- vapply(edades, function(edad) c(vapply(indices, medir, 1, edad), medir(indices, edad)),
                   numeric(length(indices) + 1L))
  matriz <- matrix(matriz, ncol = length(edades))
  tamano <- as.integer(table(factor(cohorte, indices)))
  dimnames(matriz) <- list(c(paste0(.coh_etiqueta(indices, grano), " (", tamano, ")"),
                             paste0("Todas (", nrow(alta), ")")), edades)
  attr(matriz, "unidad") <- c(`1` = "Meses", `3` = "Trimestres", `12` = "Años")[[as.character(grano)]]
  matriz
}

# Gráficas ----

.coh_ejes <- function(meses, ...) {
  utils::modifyList(list(margin = list(l = 50, r = 20, t = 10, b = 70), showlegend = TRUE,
    legend = list(orientation = "h", y = -0.2, traceorder = "normal"),
    xaxis = list(title = "", categoryorder = "array", categoryarray = meses),
    yaxis = list(title = "", rangemode = "tozero")), list(...))
}

# Cohortes que tuvieron clientes en el período.
.coh_presentes <- function(x) names(.coh_colores)[vapply(names(.coh_colores), function(k) any(x[[k]] > 0), logical(1))]

.coh_grafica_areas <- function(x) {
  meses <- c("Inicio", .etiquetas_mes_crm(x$Mes[-1L]))
  p <- plotly::plot_ly(x = I(meses), height = 320)
  for (cohorte in .coh_presentes(x)) {
    p <- plotly::add_trace(p, y = x[[cohorte]], name = .coh_nombres[[cohorte]], type = "scatter", mode = "lines",
      stackgroup = "poblacion", line = list(color = .coh_colores[[cohorte]], width = 2),
      fillcolor = grDevices::adjustcolor(.coh_colores[[cohorte]], 0.55),
      hovertemplate = paste0("<b>", .coh_nombres[[cohorte]], "</b> %{y}<extra></extra>"))
  }
  .presupuesto_plot(p, .coh_ejes(meses))
}

# Cascada de la población inicial a la final. La última barra es la suma de los pasos, no un valor aparte.
.coh_grafica_cascada <- function(x) {
  bajas <- colSums(x[paste0("Bajas", names(.coh_colores))])
  pasos <- c(Altas = sum(x$Altas), Reactivaciones = sum(x$Reactivaciones), "Descartes de iniciales" = -bajas[[1L]],
             "Descartes de nuevos" = -bajas[[2L]], "Descartes de reactivados" = -bajas[[3L]])
  # Sin reactivaciones, sus dos pasos sobran.
  if (!pasos[["Reactivaciones"]]) pasos <- pasos[!grepl("eactiva", names(pasos))]
  nombres <- c("Inicial", names(pasos), "Final")
  valores <- c(x$Poblacion[1L], pasos, x$Poblacion[nrow(x)])
  etiquetas <- gsub(" de ", " de<br>", nombres)
  textos <- paste0(ifelse(seq_along(valores) %in% c(1L, length(valores)) | valores <= 0, "", "+"), valores)
  p <- plotly::plot_ly(type = "waterfall", x = I(etiquetas), y = unname(valores), height = 320,
    measure = c("absolute", rep("relative", length(pasos)), "total"), text = textos, textposition = "outside",
    cliponaxis = FALSE, connector = list(line = list(color = "#CBD2D9", width = 1)),
    increasing = list(marker = list(color = "#D8A145")), decreasing = list(marker = list(color = "#DA291C")),
    totals = list(marker = list(color = "#48515A")),
    hovertemplate = "<b>Clientes</b> %{text}<extra></extra>")
  .presupuesto_plot(p, list(showlegend = FALSE, margin = list(l = 20, r = 20, t = 24, b = 70),
    xaxis = list(title = "", categoryorder = "array", categoryarray = etiquetas, tickangle = 0),
    yaxis = list(title = "", showticklabels = FALSE, rangemode = "tozero")))
}

.coh_grafica_retencion <- function(x) {
  meses <- c("Inicio", .etiquetas_mes_crm(x$Mes[-1L]))
  series <- list(Inicial = .presupuesto_razon(x$Inicial, x$Inicial[1L]),
                 Nuevo = .presupuesto_razon(x$Nuevo, cumsum(x$Altas)))
  p <- plotly::plot_ly(x = I(meses), height = 320)
  for (cohorte in names(series)) {
    valores <- series[[cohorte]]
    if (!any(is.finite(valores))) next
    p <- plotly::add_trace(p, y = valores, name = .coh_nombres[[cohorte]], type = "scatter", mode = "lines+markers",
      line = list(color = .coh_colores[[cohorte]], width = 2), marker = list(color = .coh_colores[[cohorte]], size = 7),
      text = vapply(valores, .presupuesto_formato, character(1), "percent"),
      hovertemplate = paste0("<b>", .coh_nombres[[cohorte]], "</b> %{text}<extra></extra>"))
  }
  .presupuesto_plot(p, .coh_ejes(meses, yaxis = list(title = "", range = c(0, 1.05), tickformat = ".0%",
                                                     tickvals = seq(0, 1, 0.25))))
}

# Vista ----

CohortesUI <- function(id) {
  ns <- NS(id)
  hoy <- .HoyProductos()
  inicio <- seq(as.Date(format(hoy, "%Y-%m-01")), by = "-11 months", length.out = 2L)[2L]
  elegir <- function(...) column(12, class = "col-md-3", .prosp_selector(ns, ...))
  mitad <- function(...) column(12, class = "col-lg-6", ...)
  movimiento <- tagList(
    .titulo_seccion("Indicadores", metodologia = .coh_metodologia, glosario = .coh_glosario),
    uiOutput(ns("kpis")),
    fluidRow(
      mitad(.titulo_seccion("Evolución de la población", descripcion = "Clientes sin descartar al cierre de cada mes.",
        lectura = list(
          .concepto("Altura total", "Clientes en ese mes, compren o no."),
          .concepto("Franjas", "Qué parte viene de la población inicial y cuál se incorporó después."),
          .concepto("Señal de alerta", "Si la franja inicial se adelgaza y la total no baja, el crecimiento depende de",
                    "reemplazar clientes."))), .prosp_grafica_ui(ns("areas"), 320)),
      mitad(.titulo_seccion("Conciliación de la población", descripcion = "Cómo se pasa del inicio al cierre.",
        lectura = list(
          .concepto("Barras grises", "Población al inicio y al cierre."),
          .concepto("Dorado y rojo", "Lo que suma y lo que resta clientes. Los pasos llevan de una barra gris a",
                    "la otra."))), .prosp_grafica_ui(ns("cascada"), 320))),
    fluidRow(
      mitad(.titulo_seccion("Retención por cohorte", descripcion = "Clientes de cada cohorte que no se han descartado.",
        lectura = list(
          .concepto("Población inicial", "Empieza en 100%: es el mismo grupo durante todo el período."),
          .concepto("Clientes nuevos", "Su base crece cada mes. Los recién llegados llevan poco tiempo,",
                    "así que esta línea no se compara de igual a igual con la otra."),
          .concepto("Para comparar", "Use la pestaña Retención por antigüedad."))),
            .prosp_grafica_ui(ns("retencion"), 320)),
      mitad(.titulo_seccion("Cambio de estado", descripcion = "Filas: estado al inicio. Columnas: estado al cierre."),
            .prosp_tabla_ui(ns("cambios"), searchable = FALSE))),
    .titulo_seccion("Movimiento por mes"), .prosp_tabla_ui(ns("conciliacion"), searchable = FALSE),
    .titulo_seccion("Detalle de clientes"),
    fluidRow(elegir("cohorte", "Cohorte", stats::setNames(names(.coh_nombres), .coh_nombres), empty_label = "Todas"),
             elegir("estado", "Estado al cierre", c("Activo", "Descartado", "Por recuperar"), empty_label = "Todos")),
    .prosp_tabla_ui(ns("detalle"), texto = "Haga clic en el cliente para abrir su ficha."))
  antiguedad <- tagList(
    .titulo_seccion("Retención por antigüedad", descripcion = paste("Clientes que hicieron su primer pedido dentro del",
      "período, agrupados por esa fecha."), metodologia = list(
        .concepto("Activos", "Dentro de su ventana de compra al cerrar cada período ÷ clientes de la cohorte."),
        .concepto("Permanencia como cliente", "Sin descartar al cerrar cada período ÷ clientes de la cohorte."),
        .concepto("Compra en el período", "Clientes con al menos un pedido vigente ÷ clientes de la cohorte."),
        .concepto("Sacos", "Suma de sacos de los pedidos vigentes de la cohorte."),
        .concepto("Margen", "Suma del MNFCC de las operaciones del PyG de la cohorte. Las que no han cerrado no",
                  "suman."),
        .concepto("Pedidos por cliente con compra", "Pedidos vigentes ÷ clientes que compraron en ese período."),
        .concepto("Todas", "Solo reúne las cohortes que ya cumplieron esa antigüedad."),
        .concepto("Grupos", "Por mes hasta 18 meses, por trimestre hasta 5 años y por año en períodos más largos.")),
      lectura = list(
        .concepto("Filas", "Cada una es un grupo de clientes que empezó en la misma fecha; entre paréntesis, cuántos."),
        .concepto("Columnas", "Tiempo desde el primer pedido. La columna 0 es el período en que compraron por primera",
                  "vez."),
        .concepto("Cómo comparar", "Lea una columna de arriba hacia abajo: compara grupos con la misma antigüedad."),
        .concepto("Celdas sin número", "Gris: el valor es cero. Blanco: ese tiempo aún no pasa."))),
    fluidRow(elegir("medida", "Medida", .coh_medidas, empty = FALSE)), uiOutput(ns("mapa_marco")))
  div(class = "crm-vista", .prosp_encabezado(ns, .vistas[[id]]$titulo),
      fluidRow(column(12, class = "col-md-6", racafeForms::racafeInputDateRange("periodo", "Período de observación",
                 start = inicio, end = hoy, max = hoy, ns = ns))),
      fluidRow(lapply(names(.coh_dimensiones), function(nombre) {
        elegir(paste0("filtro_", .coh_dimensiones[[nombre]]), nombre, NULL, multiple = TRUE, empty_label = "Todos")
      })),
      uiOutput(ns("estado_datos")),
      racafeForms::racafeTabs(id = ns("seccion"), engine = "bs4dash",
                              tabPanel("Activos e inactivos", .CohortesEstadosUI(ns("estados"))),
                              tabPanel("Movimiento del período", movimiento),
                              tabPanel("Retención por antigüedad", antiguedad)))
}

# Servidor: clasifica de nuevo a los clientes cada vez que cambian el período o los filtros.
Cohortes <- function(id, prosp, acciones, publicaciones) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    .prosp_fuente_server(input, output, session, prosp)
    base <- reactive(prosp$base()[!is.na(prosp$base()$primer), , drop = FALSE])
    # Las opciones de cada filtro salen de los clientes; lo elegido se conserva si sigue existiendo.
    observe({
      for (campo in .coh_dimensiones) {
        opciones <- sort(unique(stats::na.omit(base()[[campo]])))
        entrada <- paste0("filtro_", campo)
        racafeForms::racafeUpdateSelect(session, entrada, choices = opciones,
                                        selected = intersect(isolate(input[[entrada]]), opciones))
      }
    })
    elegidos <- reactive({
      d <- base()
      for (campo in .coh_dimensiones) {
        valores <- input[[paste0("filtro_", campo)]]
        if (length(valores)) d <- d[d[[campo]] %in% valores, , drop = FALSE]
      }
      d
    })
    # La historia depende de los datos; los filtros y las fechas solo la recortan.
    cambios_etapa <- reactive({
      fuente <- prosp$fuente()
      eventos <- prosp$eventos()
      eventos <- eventos[eventos$tipo != "GESTION", , drop = FALSE]
      empresas <- .gestion_filas(fuente$tablas, "empresas")
      eventos$PerCod <- empresas$PerCod[match(eventos$empresa_id, empresas$empresa_id)]
      eventos[!is.na(eventos$PerCod), , drop = FALSE]
    })
    historiar <- function(ventana) {
      .coh_historia(prosp$fuente()$operacional$pedidos, cambios_etapa(), prosp$fuente()$corte, ventana)
    }
    # Solo un descarte saca a un cliente de la población; la ventana de compra distingue activos de por recuperar.
    completa <- reactive(historiar(FALSE))
    historia <- reactive(completa()[completa()$PerCod %in% elegidos()$PerCod, , drop = FALSE])
    con_ventana <- reactive(historiar(TRUE))
    actividad <- reactive(con_ventana()[con_ventana()$PerCod %in% elegidos()$PerCod, , drop = FALSE])
    fechas <- reactive({
      rango <- input$periodo
      validate(need(length(rango) == 2L && !anyNA(rango), "Elija la fecha inicial y la final."))
      fin <- min(rango[2L], prosp$fuente()$corte)
      validate(need(rango[1L] <= fin, "La fecha inicial debe ser anterior a la final y al corte de los pedidos."))
      c(rango[1L], fin)
    })
    periodo <- reactive({
      validate(need(nrow(historia()) > 0L, "Sin clientes con pedidos para los filtros activos."))
      x <- .coh_clientes(historia(), fechas()[1L], fechas()[2L])
      x$clientes$EstadoInicial <- .coh_estado(actividad(), x$clientes$PerCod, fechas()[1L] - 1)
      x$clientes$Estado <- .coh_estado(actividad(), x$clientes$PerCod, fechas()[2L])
      x
    })
    evolucion <- reactive({
      validate(need(nrow(periodo()$clientes) > 0L, "Sin clientes en el período."))
      .coh_evolucion(periodo(), fechas()[1L], fechas()[2L])
    })
    output$estado_datos <- renderUI({
      tagList(if (fechas()[2L] < input$periodo[2L]) {
                .nota(paste("Se calcula hasta el", .formato_fecha_crm(fechas()[2L]), "por el corte de los pedidos."))
              },
              if (!any(completa()$estado == "Descartado")) {
                .nota(paste("No hay clientes descartados en el registro, por lo que la retención es del 100%. Quienes",
                            "dejaron de comprar están en Activos e inactivos."), "warning")
              })
    })
    # Activos e inactivos ----
    .CohortesEstados("estados", actividad,
      fechas, reactive({
        p <- prosp$fuente()$operacional$pedidos
        p <- p[which(p$estado_original == "A"), , drop = FALSE]
        m <- if (!prosp$simulado()) .tabla_fuente(publicaciones(), "margenes")
        rbind(data.frame(PerCod = p$PerCod, fecha = p$fecha_creacion, sacos = p$sacos, margen = NA_real_),
              if (!is.null(m)) data.frame(PerCod = m$PerCod, fecha = m$fecha, sacos = NA_real_, margen = m$MNFCC))
      }), elegidos, function(codigo) acciones$abrir("ver", codigo))
    # Indicadores ----
    indicadores <- reactive(.coh_indicadores(evolucion()))
    output$kpis <- renderUI({
      d <- indicadores()
      div(class = "crm-pedido-kpis mb-2", lapply(seq_along(.coh_cajas), function(i) {
        .traza_caja(paste0("caja_", i), ns, names(.coh_cajas)[i], .coh_cajas[[i]], d[[1L]][i], d[[2L]][i])
      }))
    })
    for (i in seq_along(.coh_cajas)) local({
      posicion <- i
      racafeModulos::cajaValor_server(paste0("caja_", posicion), reactive(indicadores()[[1L]][posicion]),
                                      formato = NULL, formatear = function(valor) tags$span(valor))
    })
    # Gráficas y tablas ----
    output$areas <- plotly::renderPlotly(.coh_grafica_areas(evolucion()))
    output$cascada <- plotly::renderPlotly(.coh_grafica_cascada(evolucion()))
    output$retencion <- plotly::renderPlotly(.coh_grafica_retencion(evolucion()))
    cambios <- reactive(.coh_cambios(periodo()$clientes))
    .prosp_tabla("cambios", cambios, reactive(stats::setNames(c("Estado al inicio", names(cambios())[-1L]),
                                                              names(cambios()))), searchable = FALSE)
    movimiento <- reactive(.coh_conciliacion(evolucion()))
    ultima <- function(d, columna) function(valor, fila) if (fila == nrow(d)) list(fontWeight = "bold")
    .prosp_tabla("conciliacion", movimiento, reactive(stats::setNames(c("Indicador", names(movimiento())[-1L]),
                                                                      names(movimiento()))),
                 searchable = FALSE, estilo = ultima)
    detalle <- reactive({
      d <- periodo()$clientes
      if (nzchar(input$cohorte %||% "")) d <- d[d$Cohorte == input$cohorte, , drop = FALSE]
      if (nzchar(input$estado %||% "")) d <- d[d$Estado == input$estado, , drop = FALSE]
      ficha <- elegidos()[match(d$PerCod, elegidos()$PerCod), , drop = FALSE]
      d$Cohorte <- unname(.coh_nombres[d$Cohorte])
      cbind(ficha[c("empresa_id", "empresa", "Responsable", "comprador", "foco")], d)
    })
    fecha <- list(cell = function(valor) if (is.na(valor)) "—" else .formato_fecha_crm(valor))
    tabla <- .tabla_completa("detalle", detalle, id_col = "empresa_id", modo_seleccion = "fila", searchable = TRUE,
      nombre_archivo = "cohortes_clientes",
      columnas = c("empresa", "PerCod", "Responsable", "comprador", "foco", "Cohorte", "Incorporacion", "Baja",
                   "Reactivacion", "Estado"),
      col_labels = c(empresa = "Cliente", PerCod = "Código", comprador = "Tipo de comprador", foco = "Foco",
                     Incorporacion = "Incorporación", Baja = "Descarte", Reactivacion = "Reactivación",
                     Estado = "Estado al cierre"),
      col_specs = list(Incorporacion = fecha, Baja = fecha, Reactivacion = fecha))
    observeEvent(tabla$seleccion(), {
      codigo <- tabla$seleccion()$fila$empresa_id
      tabla$limpiar()
      acciones$abrir("ver", codigo)
    })
    # Antigüedad ----
    matriz <- reactive({
      margenes <- if (!prosp$simulado()) .tabla_fuente(publicaciones(), "margenes")
      validate(need(req(input$medida) != "margen" || !is.null(margenes), "El margen solo está en los datos reales."))
      base <- if (input$medida == "activos") actividad() else historia()
      x <- .coh_antiguedad(base, prosp$fuente()$operacional$pedidos, margenes, fechas()[1L], fechas()[2L],
                           input$medida)
      validate(need(!is.null(x), "Ningún cliente hizo su primer pedido en el período."))
      x
    })
    output$mapa_marco <- renderUI(.prosp_grafica_ui(ns("mapa"), 110 + 26 * nrow(matriz())))
    output$mapa <- plotly::renderPlotly({
      x <- matriz()
      medida <- names(.coh_medidas)[.coh_medidas == input$medida]
      formato <- c(activos = "percent", permanencia = "percent", compra = "percent", sacos = "entero",
                   margen = "entero", frecuencia = "unit")[[input$medida]]
      p <- .ana_mapa(x, c(x = paste(attr(x, "unidad"), "desde el primer pedido"), y = "Primer pedido"), formato,
                     paste0(medida, ":"), alto = 110 + 26 * nrow(x))
      plotly::layout(p, hovermode = "x unified")
    })
  })
}
