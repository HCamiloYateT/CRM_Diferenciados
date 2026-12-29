# Segmentación RFMV ----

# Segmentos del más valioso al menos activo, su nombre corto para los ejes, su familia y la acción sugerida.
.rfmv_segmentos <- data.frame(
  Segmento = c("Estratégicos", "Rentables con potencial", "Intensivos en volumen", "Leales de valor intermedio",
               "En desarrollo", "Compra única reciente", "Estratégicos en riesgo", "Rentables en riesgo",
               "Volumen en riesgo", "Leales en riesgo", "Destructores de valor", "Compra única antigua", "Inactivos"),
  Corto = c("Estratégicos", "Rentables", "Volumen", "Leales", "Desarrollo", "Única reciente", "Estratég. riesgo",
            "Rentab. riesgo", "Volumen riesgo", "Leales riesgo", "Destructores", "Única antigua", "Inactivos"),
  Familia = rep(c("Alto valor", "Por desarrollar", "En riesgo", "Bajo valor o inactivos"), c(3L, 3L, 4L, 3L)),
  Accion = c("Retener y fidelizar", "Incrementar el volumen", "Mejorar la rentabilidad",
             "Fortalecer la relación comercial", "Incrementar la frecuencia y el volumen", "Buscar la segunda compra",
             "Contactar con prioridad", "Recuperar la rentabilidad", "Recuperar el volumen",
             "Reactivar la relación comercial", "Revisar las condiciones comerciales",
             "Evaluar el potencial de recuperación", "Recuperar o descartar"),
  Definicion = c(
    paste("Sostienen el negocio: compran mucho, dejan buen margen y lo hacen con regularidad. Perder uno se nota en el",
          "resultado del año."),
    paste("Dejan buen margen con pocos sacos. Ya aceptan el precio; falta que nos compren una parte mayor de su café."),
    paste("Mueven muchos sacos, pero dejan menos margen que los demás. Ocupan operación y capital sin aportar en la",
          "misma medida."),
    paste("Compran seguido, con volumen y margen medios o bajos. Son estables y es más fácil crecer con ellos que",
          "conseguir a uno nuevo."),
    paste("Compran de vez en cuando y todavía no se destacan en frecuencia, margen ni volumen. También están aquí los",
          "de compras grandes, pero muy espaciadas."),
    paste("Han comprado un solo día y fue hace poco. La segunda compra define si se quedan."),
    paste("Fueron de los más valiosos, en margen y en volumen, y ya pasó la fecha en la que solían volver. Son la",
          "recuperación más urgente."),
    paste("Dejaban buen margen, sin gran volumen, y se están alejando: llevan más tiempo sin comprar del habitual."),
    paste("Movían muchos sacos con margen medio o bajo y se están alejando. Antes de recuperarlos conviene revisar si",
          "el precio era rentable."),
    paste("Compraban seguido, sin destacarse en margen ni volumen, y dejaron de hacerlo a su ritmo."),
    paste("Han dejado pérdida: su margen acumulado es negativo. Cada saco adicional en las mismas condiciones la",
          "aumenta."),
    paste("Compraron un solo día, hace tiempo, y no volvieron. No alcanzaron a tener una relación con la empresa."),
    paste("Dejaron de comprar hace más de un año, o se alejaron sin haber tenido margen, volumen ni frecuencia",
          "altos.")),
  Regla = c(
    "M y V de 4 o 5, con F de 3 o más.", "M de 4 o 5, con V de 1 a 3.", "V de 4 o 5, con M de 1 a 3.",
    "F de 3 o más, con M y V de 1 a 3.", "Los demás con compras recientes o dentro de su ciclo.",
    "Un solo día con compra y R de 3 o más.",
    "R de 1 o 2, ya pasó su ciclo de compra y en su referencia histórica tenía M y V de 4 o 5.",
    "R de 1 o 2, ya pasó su ciclo y solo tenía alto el M.", "R de 1 o 2, ya pasó su ciclo y solo tenía alto el V.",
    "R de 1 o 2, ya pasó su ciclo y solo tenía alta la F.",
    "Margen negativo en su referencia histórica, sin importar los demás puntajes.",
    "Un solo día con compra y R de 1 o 2.",
    paste("Más tiempo sin comprar que la ventana y nunca menos de 12 meses, o R de 1 o 2 sin haber tenido M, V ni F",
          "altos.")))
.rfmv_sin_compras <- "Sin compras"
.rfmv_familias <- c(`Alto valor` = "#DA291C", `Por desarrollar` = "#D8A145", `En riesgo` = "#48515A",
                    `Bajo valor o inactivos` = "#C3C9CF")
.rfmv_puntajes <- c(R = "Recencia", F = "Frecuencia", M = "Margen", V = "Volumen")
.rfmv_matrices <- c("Recencia × frecuencia" = "RF", "Volumen × margen" = "VM", "Recencia × margen" = "RM",
                    "Recencia × volumen" = "RV", "Margen × frecuencia" = "MF", "Volumen × frecuencia" = "VF")
.rfmv_ventanas <- c("3 meses" = "3", "6 meses" = "6", "12 meses" = "12", "24 meses" = "24", "36 meses" = "36",
                    "Personalizada" = "otra")
.rfmv_poblaciones <- c("Todos" = "todos", "Sin inactivos" = "sin_inactivos", "Sin descartados" = "activos",
                       "Sin inactivos ni descartados" = "vigentes", "Solo descartados" = "descartados")
.rfmv_medidas <- c("Clientes" = "Clientes", "% de clientes" = "ParteClientes", "Sacos" = "Sacos",
                   "% de sacos" = "ParteSacos", "Margen (COP)" = "Margen", "% del margen" = "ParteMargen",
                   "Margen (US¢/lb)" = "MargenLibra")
.rfmv_formatos <- c(Clientes = "entero", ParteClientes = "percent", Sacos = "entero", ParteSacos = "percent",
                    Margen = "moneda_entera", ParteMargen = "percent", MargenLibra = "unit", Tasa = "moneda_unitaria",
                    Recencia = "entero", Frecuencia = "decimal", R = "decimal", F = "decimal", M = "decimal",
                    V = "decimal")
.rfmv_celdas <- c("Clientes" = "clientes", "Sacos" = "sacos", "Margen (COP millones)" = "margen")
# En las matrices el margen es el de la celda en US¢/lb; en la migración y la evolución, la suma de sus clientes.
.rfmv_celdas_matriz <- c(.rfmv_celdas[1:2], "Margen (US¢/lb)" = "centavos")
.rfmv_cajas <- c(`Clientes analizados` = "users", Sacos = "weight-hanging", `Margen acumulado` = "coins",
                 `Margen US¢/lb` = "scale-balanced", `Clientes estratégicos` = "medal",
                 `Clientes en riesgo` = "triangle-exclamation", `Compra única` = "1",
                 `Cambiaron de segmento` = "right-left")

.rfmv_metodologia <- list(
  .concepto("Recencia (R)", "Fecha de corte − última compra, en días, con toda la historia."),
  .concepto("Frecuencia (F)", "Días distintos con compra dentro de la ventana."),
  .concepto("Margen (M)", "Suma del MNFCC de la ventana. Si es negativo, el puntaje es 1."),
  .concepto("Volumen (V)", "Suma de sacos de 70 kg de la ventana."),
  .concepto("Puntaje", "De 1 a 5 en cada dimensión. Los límites son los quintiles de quienes compraron en la ventana",
            "actual; valores iguales reciben el mismo puntaje."),
  .concepto("Fechas anteriores", "Se calculan solo con las compras conocidas a esa fecha y con los límites actuales,",
            "para que un cambio de segmento no se deba a que se movieron los límites."),
  .concepto("Margen US¢/lb", "MNFCC ÷ (sacos × tasa de la factura × 1,54322), en centavos de dólar por libra y sumando",
            "antes de dividir, como en Presupuesto. Solo usa cierres con peso y tasa. No es una quinta dimensión."),
  .concepto("Tasa promedio", "Σ(sacos × tasa de la factura) ÷ Σ(sacos), en COP por dólar. Los cierres con más sacos",
            "pesan más."),
  .concepto("Referencia histórica", "Los mismos valores en una ventana igual que termina en la última compra del",
            "cliente. Dice cuánto valía antes de alejarse."),
  .concepto("Población y filtros", "Limitan los clientes que se muestran, sin cambiar sus puntajes."))
.rfmv_glosario <- list(
  .concepto("Compra", "Día con sacos cerrados mayores que cero en el PyG, hasta la fecha de corte. Varias facturas del",
            "mismo día cuentan como una sola compra."),
  .concepto("Alto", "Puntaje de 4 o 5."),
  .concepto("En riesgo", "Reúne los cuatro segmentos de clientes que se están alejando."),
  .concepto("Segmentos", "Su definición y su regla están junto al título de la tabla de segmentos."),
  .concepto("Descartado", "Es un dato aparte del segmento: viene de Prospección."),
  .concepto("Umbrales", "Son la propuesta inicial; falta validarlos con el área comercial."))

# Cálculo ----

# Las cuatro dimensiones de cada cliente a una fecha: en la ventana, en la anterior y en su referencia histórica.
.rfmv_medir <- function(ventas, corte, restar) {
  v <- ventas[which(ventas$fecha <= corte), , drop = FALSE]
  compras <- v[which(v$sacos > 0), , drop = FALSE]
  fechas <- split(compras$fecha, compras$PerCod)
  codigos <- names(fechas) %||% character()
  dia <- function(f) as.Date(vapply(fechas, function(x) as.numeric(f(x)), numeric(1), USE.NAMES = FALSE),
                             origin = "1970-01-01")
  d <- data.frame(PerCod = codigos, Primera = dia(min), Ultima = dia(max),
                  ComprasTotal = unname(lengths(fechas)),
                  Ciclo = vapply(fechas, function(x) {
                    if (length(x) > 2L) stats::median(as.numeric(diff(sort(x)))) else NA_real_
                  }, numeric(1), USE.NAMES = FALSE))
  d$Dias <- as.integer(corte - d$Ultima)
  sumar <- function(filtro, x) .ana_sumar(x$PerCod[filtro(x)], x$sacos[filtro(x)], codigos)
  medir <- function(desde, hasta) {
    dentro <- function(x) {
      i <- match(x$PerCod, codigos)
      which(x$fecha > rep_len(desde, length(codigos))[i] & x$fecha <= rep_len(hasta, length(codigos))[i])
    }
    a <- dentro(compras)
    b <- dentro(v)
    sumar <- function(campo) .ana_sumar(v$PerCod[b], v[[campo]][b], codigos)
    data.frame(F = .ana_sumar(compras$PerCod[a], rep(1, length(a)), codigos), M = sumar("margen"), V = sumar("sacos"),
               lapply(stats::setNames(nm = .ana_partes), sumar))
  }
  actual <- medir(restar(corte), corte)
  previa <- medir(restar(restar(corte)), restar(corte))
  referencia <- if (length(codigos)) medir(restar(d$Ultima), d$Ultima) else actual
  d[c("Frecuencia", "Margen", "Sacos", .ana_partes)] <- actual
  d[c("FrecuenciaPrevia", "MargenPrevio", "SacosPrevios")] <- previa[1:3]
  d[c("FrecuenciaRef", "MargenRef", "SacosRef")] <- referencia[1:3]
  d
}

# Límites de los puntajes: los quintiles de quienes compraron en la ventana.
.rfmv_limites <- function(d) {
  d <- d[d$Frecuencia > 0, , drop = FALSE]
  cortes <- function(x) if (length(x)) unname(stats::quantile(x, c(0.2, 0.4, 0.6, 0.8))) else rep(0, 4L)
  list(R = cortes(d$Dias), F = cortes(d$Frecuencia), M = cortes(d$Margen[d$Margen > 0]), V = cortes(d$Sacos))
}

# Puntaje de 1 a 5. Sin variabilidad en la población, quien está en el valor común recibe 3.
.rfmv_puntuar <- function(x, limites, menor_es_mejor = FALSE) {
  puntaje <- if (limites[1L] == limites[4L]) 3 + 2 * sign(x - limites[1L]) else
    1 + findInterval(x, limites, left.open = TRUE)
  if (menor_es_mejor) 6 - puntaje else puntaje
}

# Asigna los puntajes y un solo segmento a cada cliente con compras.
.rfmv_segmentar <- function(d, limites, dias_ventana) {
  d$R <- .rfmv_puntuar(d$Dias, limites$R, TRUE)
  d$F <- .rfmv_puntuar(d$Frecuencia, limites$F)
  d$M <- ifelse(d$Margen <= 0, 1, .rfmv_puntuar(d$Margen, limites$M))
  d$V <- .rfmv_puntuar(d$Sacos, limites$V)
  antes_f <- .rfmv_puntuar(d$FrecuenciaRef, limites$F) >= 4
  antes_m <- d$MargenRef > 0 & .rfmv_puntuar(d$MargenRef, limites$M) >= 4
  antes_v <- .rfmv_puntuar(d$SacosRef, limites$V) >= 4
  # Quien compra cada seis meses no está en riesgo por llevar cinco sin comprar.
  riesgo <- d$R <= 2 & !(is.finite(d$Ciclo) & d$Dias <= d$Ciclo)
  d$Segmento <- dplyr::case_when(
    d$ComprasTotal == 1L & d$R >= 3 ~ "Compra única reciente",
    d$ComprasTotal == 1L ~ "Compra única antigua",
    d$Dias > max(365, dias_ventana) ~ "Inactivos",
    d$MargenRef < 0 ~ "Destructores de valor",
    riesgo & antes_m & antes_v ~ "Estratégicos en riesgo",
    riesgo & antes_m ~ "Rentables en riesgo",
    riesgo & antes_v ~ "Volumen en riesgo",
    riesgo & antes_f ~ "Leales en riesgo",
    riesgo ~ "Inactivos",
    d$M >= 4 & d$V >= 4 & d$F >= 3 ~ "Estratégicos",
    d$M >= 4 & d$V <= 3 ~ "Rentables con potencial",
    d$V >= 4 & d$M <= 3 ~ "Intensivos en volumen",
    d$F >= 3 & d$M <= 3 ~ "Leales de valor intermedio",
    TRUE ~ "En desarrollo")
  d
}

# Segmento actual y anterior de cada cliente, con límites comunes para las dos fechas.
.rfmv_base <- function(ventas, corte, restar, comparar) {
  d <- .rfmv_medir(ventas, corte, restar)
  limites <- .rfmv_limites(d)
  dias <- as.numeric(corte - restar(corte))
  d <- .rfmv_segmentar(d, limites, dias)
  previo <- .rfmv_segmentar(.rfmv_medir(ventas, comparar(corte), restar), limites, dias)
  d$Anterior <- previo$Segmento[match(d$PerCod, previo$PerCod)]
  d$Anterior[is.na(d$Anterior)] <- .rfmv_sin_compras
  orden <- match(d$Anterior, .rfmv_segmentos$Segmento) - match(d$Segmento, .rfmv_segmentos$Segmento)
  d$Cambio <- ifelse(is.na(orden), "Nuevo", ifelse(orden == 0, "Permanece",
                                                   ifelse(orden > 0, "Favorable", "Desfavorable")))
  i <- match(d$Segmento, .rfmv_segmentos$Segmento)
  d$Familia <- .rfmv_segmentos$Familia[i]
  d$Accion <- .rfmv_segmentos$Accion[i]
  d$Codigo <- paste(d$R, d$F, d$M, d$V, sep = "-")
  d <- cbind(d, .ana_libra(d$cop, d$base, d$usados))
  attr(d, "limites") <- limites
  attr(d, "dias") <- dias
  d
}

# Segmento, puntajes y medidas en varias fechas, con los límites de la base.
.rfmv_historia <- function(ventas, fechas, restar, base) {
  filas <- lapply(fechas, function(fecha) {
    d <- .rfmv_segmentar(.rfmv_medir(ventas, fecha, restar), attr(base, "limites"), attr(base, "dias"))
    if (nrow(d)) cbind(corte = fecha, d[c("PerCod", "Segmento", "R", "F", "M", "V", "Sacos", "Margen")])
  })
  do.call(rbind, filas)
}

# Tamaño, valor y comportamiento de cada segmento, con el total de la población.
.rfmv_resumen <- function(d) {
  medir <- function(x) {
    data.frame(Clientes = nrow(x), ParteClientes = .presupuesto_razon(nrow(x), nrow(d)), Sacos = sum(x$Sacos),
               ParteSacos = .presupuesto_razon(sum(x$Sacos), sum(d$Sacos)), Margen = sum(x$Margen),
               ParteMargen = .presupuesto_razon(sum(x$Margen), sum(d$Margen)),
               .ana_total_libra(x), Recencia = stats::median(x$Dias),
               Frecuencia = stats::median(x$Frecuencia), R = mean(x$R), F = mean(x$F), M = mean(x$M), V = mean(x$V))
  }
  presentes <- .rfmv_segmentos$Segmento[.rfmv_segmentos$Segmento %in% d$Segmento]
  filas <- lapply(presentes, function(segmento) medir(d[d$Segmento == segmento, , drop = FALSE]))
  data.frame(Grupo = c(presentes, "TOTAL"), do.call(rbind, c(filas, list(medir(d)))),
             Accion = .rfmv_segmentos$Accion[match(c(presentes, NA), .rfmv_segmentos$Segmento)], row.names = NULL)
}

# Lo que valían y lo que valen hoy los segmentos en riesgo.
.rfmv_exposicion <- function(d) {
  d <- d[d$Familia == "En riesgo", , drop = FALSE]
  medir <- function(x) {
    data.frame(Clientes = nrow(x), MargenRef = sum(x$MargenRef), SacosRef = sum(x$SacosRef), Margen = sum(x$Margen),
               Sacos = sum(x$Sacos), CambioMargen = sum(x$Margen - x$MargenPrevio),
               CambioSacos = sum(x$Sacos - x$SacosPrevios))
  }
  .prosp_agrupar(d, d$Segmento, medir)
}

# Valor y nota de cada caja, en el orden de .rfmv_cajas.
.rfmv_indicadores <- function(d, sin_compras) {
  n <- function(x) .presupuesto_formato(x, "entero")
  p <- function(x, y) .presupuesto_formato(.presupuesto_razon(x, y), "percent")
  variacion <- function(actual, previo) {
    paste("Frente a la ventana anterior:", .historico_variacion(.presupuesto_razon(actual, previo) - 1))
  }
  estrategicos <- d[d$Segmento == "Estratégicos", , drop = FALSE]
  riesgo <- d[d$Familia == "En riesgo", , drop = FALSE]
  unicas <- sum(d$ComprasTotal == 1L)
  libra <- .ana_total_libra(d)
  list(c(n(nrow(d)), n(sum(d$Sacos)), .ana_millones(sum(d$Margen)),
         .presupuesto_formato(libra$MargenLibra, "unit"),
         n(nrow(estrategicos)), n(nrow(riesgo)), n(unicas), n(sum(d$Cambio %in% c("Favorable", "Desfavorable")))),
       c(paste0(p(nrow(d), nrow(d) + sin_compras), " de la población. Sin compras: ", n(sin_compras)),
         variacion(sum(d$Sacos), sum(d$SacosPrevios)), variacion(sum(d$Margen), sum(d$MargenPrevio)),
         .ana_calculo(libra),
         paste(p(sum(estrategicos$Margen), sum(d$Margen)), "del margen y",
               p(sum(estrategicos$Sacos), sum(d$Sacos)), "de los sacos"),
         paste("Valían", .ana_millones(sum(riesgo$MargenRef)), "y", n(sum(riesgo$SacosRef)), "sacos"),
         paste(p(unicas, nrow(d)), "de los clientes"),
         paste("Favorables:", n(sum(d$Cambio == "Favorable")), "· desfavorables:",
               n(sum(d$Cambio == "Desfavorable")))))
}

# Vista ----

# Interfaz: filtros, indicadores, tres pestañas de análisis y el detalle en un modal con lo que se elija.
RfmvUI <- function(id) {
  ns <- NS(id)
  matriz <- function(n, inicial) {
    .ana_mitad(.titulo_seccion(paste("Matriz", n), .ana_control(ns, paste0("matriz_", n), NULL, .rfmv_matrices,
                                                                   selected = inicial, empty = FALSE)),
               .prosp_grafica_ui(ns(paste0("mapa_", n)), 320))
  }
  segmentos <- tagList(
    .titulo_seccion("Tabla de segmentos", descripcion = "Haga clic en un segmento para ver sus clientes.",
                    glosario = lapply(seq_len(nrow(.rfmv_segmentos)), function(i) {
                      .concepto(.rfmv_segmentos$Segmento[i], .rfmv_segmentos$Definicion[i], tags$em("Regla:"),
                                .rfmv_segmentos$Regla[i])
                    })),
    .prosp_tabla_ui(ns("segmentos"), searchable = FALSE),
    .titulo_seccion("Comparación de segmentos",
                    .ana_control(ns, "medida", NULL, .rfmv_medidas, empty = FALSE)),
    .prosp_grafica_ui(ns("barras"), 398))
  dimensiones <- tagList(
    fluidRow(.ana_elegir(ns, "celda", "Medida de las matrices", .rfmv_celdas_matriz, empty = FALSE)),
    fluidRow(matriz(1L, "RF"), matriz(2L, "VM")),
    .nota_pie_crm(list("Haga clic en una celda para ver sus clientes.",
                       paste("En volumen × margen: arriba a la derecha, estratégicos; arriba a la izquierda, rentables",
                             "con potencial; abajo a la derecha, intensivos en volumen."))),
    .titulo_seccion("Volumen y margen por libra", lectura = list(
      .concepto("Cada punto", "Un cliente con sacos en la ventana. A la derecha, más volumen; arriba, más centavos de",
                "dólar por libra."),
      .concepto("Cuadrantes", "Los separan el promedio de sacos y el promedio de margen de los clientes graficados."),
      .concepto("Tamaño", "Valor absoluto del margen acumulado."),
      .concepto("Línea en cero", "Los clientes por debajo dejan pérdida en cada libra."),
      .concepto("Al pasar el cursor", "El margen en US¢/lb con los sacos, el MNFCC y la tasa promedio que lo",
                "producen; cuándo fue su última compra y cuántos días distintos compró dentro de la ventana."))),
    .prosp_grafica_ui(ns("dispersion"), 780))
  dinamica <- tagList(
    .titulo_seccion("Migración de segmentos",
                    .ana_control(ns, "migracion", NULL, .rfmv_celdas, empty = FALSE),
                    "Filas: segmento anterior. Columnas: segmento actual. En la diagonal están los que permanecen."),
    .prosp_grafica_ui(ns("cambios"), 470), uiOutput(ns("nota_cambios")),
    .titulo_seccion("Evolución de los segmentos",
                    div(class = "d-flex align-items-center", style = "gap:12px;",
                        .ana_control(ns, "evolucion_medida", NULL, .rfmv_celdas, empty = FALSE),
                        .interruptor_titulo(ns("evolucion_parte"), "Ver al 100%", FALSE)),
                    "Últimos 12 cierres de mes. Cada uno usa solo las compras conocidas a esa fecha."),
    .prosp_grafica_ui(ns("evolucion"), 320), .prosp_grafica_ui(ns("evolucion_mapa"), 440),
    .titulo_seccion("Exposición comercial en riesgo", descripcion = paste("Lo que compraban los clientes que se están",
      "alejando. Es una referencia del pasado, no una pérdida esperada.")),
    .prosp_tabla_ui(ns("exposicion"), searchable = FALSE))
  div(class = "crm-vista", .ana_encabezado(ns, .vistas[[id]]$titulo),
      fluidRow(column(12, class = "col-sm-6 col-lg-3",
                      racafeForms::racafeInputDate("corte", "Fecha de corte", value = .HoyProductos(),
                                                   max = .HoyProductos(), ns = ns)),
               .ana_elegir(ns, "ventana", "Ventana de observación", .rfmv_ventanas, selected = "12", empty = FALSE),
               conditionalPanel("input.ventana == 'otra'", ns = ns, class = "col-12 col-sm-6 col-lg-3",
                                racafeForms::racafeInputDate("desde", "Inicio de la ventana",
                                                             value = .HoyProductos() - 365, max = .HoyProductos(),
                                                             ns = ns)),
               .ana_elegir(ns, "meses", "Comparar con hace", c("3 meses" = "3", "6 meses" = "6", "12 meses" = "12",
                                                               "24 meses" = "24"), selected = "6", empty = FALSE),
               .ana_elegir(ns, "poblacion", "Población", .rfmv_poblaciones, empty = FALSE)),
      uiOutput(ns("estado")),
      .titulo_seccion("Indicadores", .boton(ns("ver_todos"), "Ver clientes", "table-list"),
                      metodologia = .rfmv_metodologia, glosario = .rfmv_glosario),
      uiOutput(ns("kpis")),
      racafeForms::racafeTabs(id = ns("seccion"), engine = "bs4dash", tabPanel("Segmentos", segmentos),
                              tabPanel("Dimensiones", dimensiones), tabPanel("Dinámica", dinamica)))
}

# Servidor: puntúa a todos los clientes y muestra los que dejan los filtros.
Rfmv <- function(id, datos, consultar) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    elegido <- .ana_modal(session)
    clientes <- reactive({
      d <- datos$clientes()
      switch(req(input$poblacion), activos = , vigentes = d[!d$descartado, , drop = FALSE],
             descartados = d[d$descartado, , drop = FALSE], d)
    })
    # Parámetros ----
    corte <- reactive({
      fecha <- .dp_fecha(as.character(input$corte))
      validate(need(length(fecha) == 1L && !is.na(fecha), "Elija la fecha de corte."))
      min(fecha, datos$corte())
    })
    restar <- reactive({
      if (req(input$ventana) != "otra") return(.ana_ventana(as.integer(input$ventana)))
      desde <- .dp_fecha(as.character(input$desde))
      validate(need(length(desde) == 1L && !is.na(desde) && desde < corte(),
                    "El inicio de la ventana debe ser anterior a la fecha de corte."))
      .ana_ventana(dias = as.integer(corte() - desde) + 1L)
    })
    base <- reactive(.rfmv_base(datos$ventas(), corte(), restar(), .ana_ventana(as.integer(req(input$meses)))))
    d <- reactive({
      x <- base()[base()$PerCod %in% clientes()$PerCod, , drop = FALSE]
      if (input$poblacion %in% c("sin_inactivos", "vigentes")) x <- x[x$Segmento != "Inactivos", , drop = FALSE]
      validate(need(nrow(x) > 0L, "Sin compras en el PyG para los filtros activos."))
      x <- cbind(x, clientes()[match(x$PerCod, clientes()$PerCod), setdiff(names(clientes()), "PerCod")])
      x[order(match(x$Segmento, .rfmv_segmentos$Segmento), -x$Margen), , drop = FALSE]
    })
    output$estado <- renderUI({
      tags$small(class = "text-muted", paste("Compras del PyG hasta el", .formato_fecha_crm(corte()),
                                             "· ventana desde el", .formato_fecha_crm(restar()(corte()) + 1)))
    })
    observeEvent(input$restablecer, {
      racafeForms::racafeUpdateDate(session, "corte", value = .HoyProductos())
      for (campo in c("ventana", "meses", "poblacion")) {
        racafeForms::racafeUpdateSelect(session, campo,
                                        selected = c(ventana = "12", meses = "6", poblacion = "todos")[[campo]])
      }
    })
    ver_segmentos <- function(segmentos, texto) {
      elegido$fijar(texto, d()$PerCod[d()$Segmento %in% segmentos])
    }
    observeEvent(input$ver_todos, elegido$fijar("Clientes", d()$PerCod))
    # Indicadores ----
    .ana_cajas(output, ns, "kpis", .rfmv_cajas,
               reactive(.rfmv_indicadores(d(), sum(!clientes()$PerCod %in% base()$PerCod))),
               c("Clientes estratégicos", "Clientes en riesgo", "Compra única", "Cambiaron de segmento"),
               function(caja) {
                 x <- d()
                 filas <- switch(caja, `Clientes estratégicos` = x$Segmento == "Estratégicos",
                                 `Clientes en riesgo` = x$Familia == "En riesgo", `Compra única` = x$ComprasTotal == 1L,
                                 x$Cambio %in% c("Favorable", "Desfavorable"))
                 elegido$fijar(caja, x$PerCod[filas])
               })
    # Segmentos ----
    resumen <- reactive(.rfmv_resumen(d()))
    tabla <- .ana_tabla("segmentos", resumen, c(Grupo = "Segmento",
      Clientes = "Clientes", ParteClientes = "% clientes", Sacos = "Sacos", ParteSacos = "% sacos", Margen = "MNFCC",
      ParteMargen = "% margen", Tasa = "Tasa promedio", MargenLibra = "Margen US¢/lb",
      Recencia = "Última compra (días)", Frecuencia = "Compras", R = "R", F = "F", M = "M",
      V = "V", Accion = "Acción sugerida"),
      .rfmv_formatos, modo_seleccion = "fila", searchable = FALSE, nombre_archivo = "rfmv_segmentos")
    observeEvent(tabla$seleccion(), {
      segmento <- tabla$seleccion()$fila$Grupo
      tabla$limpiar()
      if (segmento != "TOTAL") ver_segmentos(segmento, segmento)
    })
    output$barras <- plotly::renderPlotly({
      x <- resumen()[resumen()$Grupo != "TOTAL", , drop = FALSE]
      medida <- req(input$medida)
      p <- .ana_barras(stats::setNames(x[[medida]], x$Grupo), names(.rfmv_medidas)[.rfmv_medidas == medida],
                       .rfmv_formatos[[medida]], 398, if (medida == "MargenLibra") .ana_calculo(x))
      .ana_clicable(p, ns("barras"))
    })
    .ana_clic(session, "barras", function(punto) ver_segmentos(punto$y, punto$y))
    # Matrices ----
    valor <- function(x, medida) {
      switch(medida, sacos = x$Sacos, margen = x$Margen / 1e6, rep(1, nrow(x)))
    }
    etiqueta <- function(medida, celdas = .rfmv_celdas) paste0(names(celdas)[celdas == medida], ":")
    for (n in 1:2) local({
      mapa <- paste0("mapa_", n)
      selector <- paste0("matriz_", n)
      ejes <- reactive(strsplit(req(input[[selector]]), "")[[1L]])
      output[[mapa]] <- plotly::renderPlotly({
        centavos <- req(input$celda) == "centavos"
        cruzar <- function(x) tapply(x, list(factor(d()[[ejes()[2L]]], 5:1), factor(d()[[ejes()[1L]]], 1:5)), sum)
        libra <- if (centavos) .ana_libra(c(cruzar(d()$cop)), c(cruzar(d()$base)), c(cruzar(d()$usados)))
        celdas <- cruzar(valor(d(), input$celda))
        if (centavos) celdas[] <- libra$MargenLibra
        if (!centavos) celdas[is.na(celdas)] <- 0
        titulos <- stats::setNames(.rfmv_puntajes[ejes()], c("x", "y"))
        .ana_clicable(.ana_mapa(celdas, titulos, if (centavos) "unit" else "entero",
                                etiqueta(input$celda, .rfmv_celdas_matriz),
                                notas = if (centavos) matrix(.ana_calculo(libra), nrow(celdas))), ns(mapa))
      })
      .ana_clic(session, mapa, function(punto) {
        filas <- d()[[ejes()[1L]]] == as.numeric(punto$x) & d()[[ejes()[2L]]] == as.numeric(punto$y)
        elegido$fijar(paste0(.rfmv_puntajes[[ejes()[1L]]], " ", punto$x, ", ",
                             tolower(.rfmv_puntajes[[ejes()[2L]]]), " ", punto$y), d()$PerCod[filas])
      })
    })
    output$dispersion <- plotly::renderPlotly({
      x <- d()[which(d()$Sacos > 0 & is.finite(d()$MargenLibra)), , drop = FALSE]
      f <- function(campo, tipo) vapply(x[[campo]], .ana_texto, character(1), tipo)
      texto <- paste0("<b>", htmltools::htmlEscape(x$Cliente), "</b><br>", htmltools::htmlEscape(x$region),
                      "<br><b>Margen US¢/lb</b> ", f("MargenLibra", "unit"), "<br>", .ana_calculo(x),
                      "<br><b>Última compra</b> ", .formato_fecha_crm(x$Ultima), " (hace ", x$Dias, " días)",
                      "<br><b>Compras en la ventana</b> ", x$Frecuencia, "<br><b>Segmento</b> ", x$Segmento)
      p <- .ana_dispersion(x, "Sacos", "MargenLibra", "Margen", "Familia", .rfmv_familias,
        c("Sacos de la ventana", "Margen (US¢/lb)"), texto, alto = 780,
        cuadrantes = .ana_cuadrantes(x$Sacos, x$MargenLibra, c("Poco volumen, buen margen", "Alto volumen, buen margen",
          "Poco volumen, bajo margen", "Alto volumen, bajo margen"), c("entero", "unit")),
        formas = list(list(type = "line", x0 = 0, x1 = 1, xref = "paper", y0 = 0, y1 = 0,
                           line = list(color = "#6B7280", dash = "dot"))))
      .ana_clicable(p, ns("dispersion"))
    })
    .ana_clic(session, "dispersion", function(punto) {
      elegido$limpiar()
      ficha(unlist(punto$customdata)[1L])
    })
    # Dinámica ----
    cortos <- function(x) ifelse(x == .rfmv_sin_compras, x, .rfmv_segmentos$Corto[match(x, .rfmv_segmentos$Segmento)])
    output$cambios <- plotly::renderPlotly({
      niveles <- c(.rfmv_segmentos$Segmento, .rfmv_sin_compras)
      celdas <- tapply(valor(d(), req(input$migracion)), list(factor(d()$Anterior, niveles),
                                                             factor(d()$Segmento, .rfmv_segmentos$Segmento)), sum)
      celdas[is.na(celdas)] <- 0
      dimnames(celdas) <- list(cortos(niveles), sub(" ", "<br>", .rfmv_segmentos$Corto))
      antes <- .ana_ventana(as.integer(input$meses))(corte())
      .ana_clicable(.ana_mapa(celdas, .ana_ejes_cambio(corte(), antes), "entero", etiqueta(input$migracion), 470),
                    ns("cambios"))
    })
    .ana_clic(session, "cambios", function(punto) {
      actual <- sub("<br>", " ", punto$x, fixed = TRUE)
      filas <- cortos(d()$Anterior) == punto$y & cortos(d()$Segmento) == actual
      elegido$fijar(paste(punto$y, "→", actual), d()$PerCod[filas])
    })
    output$nota_cambios <- renderUI({
      n <- table(factor(d()$Cambio, c("Permanece", "Favorable", "Desfavorable", "Nuevo")))
      .nota_pie_crm(paste0("Permanecen: ", n[[1L]], " · cambios favorables: ", n[[2L]], " · desfavorables: ", n[[3L]],
                           " · nuevas incorporaciones: ", n[[4L]], " · descartados en Prospección: ",
                           sum(d()$descartado), "."))
    })
    historia <- reactive({
      primero <- as.Date(format(corte(), "%Y-%m-01"))
      fechas <- c(rev(seq(primero, by = "-1 month", length.out = 11L)) - 1, corte())
      .rfmv_historia(datos$ventas(), as.list(fechas), restar(), base())
    })
    evolucion <- function(campo, niveles) {
      x <- historia()[historia()$PerCod %in% d()$PerCod, , drop = FALSE]
      grupo <- if (campo == "Familia") .rfmv_segmentos$Familia[match(x$Segmento, .rfmv_segmentos$Segmento)] else
        x$Segmento
      m <- tapply(valor(x, req(input$evolucion_medida)), list(as.character(x$corte), factor(grupo, niveles)), sum)
      m[is.na(m)] <- 0
      rownames(m) <- .etiquetas_mes_crm(substr(rownames(m), 1L, 7L))
      m
    }
    output$evolucion <- plotly::renderPlotly({
      .ana_apiladas(evolucion("Familia", names(.rfmv_familias)), .rfmv_familias, "entero",
                    isTRUE(input$evolucion_parte), 320)
    })
    output$evolucion_mapa <- plotly::renderPlotly({
      m <- t(evolucion("Segmento", .rfmv_segmentos$Segmento))
      .ana_mapa(m, c(x = "Cierre", y = "Segmento"), "entero", etiqueta(input$evolucion_medida), 440)
    })
    expuestos <- .ana_tabla("exposicion", reactive({
      validate(need(any(d()$Familia == "En riesgo"), "Ningún cliente está en riesgo."))
      .rfmv_exposicion(d())
    }), c(Grupo = "Segmento", Clientes = "Clientes", MargenRef = "Margen histórico", SacosRef = "Sacos históricos",
          Margen = "Margen actual", Sacos = "Sacos actuales", CambioMargen = "Cambio del margen",
          CambioSacos = "Cambio de sacos"),
      c(Clientes = "entero", MargenRef = "moneda_entera", SacosRef = "entero", Margen = "moneda_entera",
        Sacos = "entero", CambioMargen = "moneda_entera", CambioSacos = "entero"), modo_seleccion = "fila",
      searchable = FALSE, nombre_archivo = "rfmv_exposicion")
    observeEvent(expuestos$seleccion(), {
      segmento <- expuestos$seleccion()$fila$Grupo
      expuestos$limpiar()
      if (segmento == "TOTAL") {
        ver_segmentos(.rfmv_segmentos$Segmento[.rfmv_segmentos$Familia == "En riesgo"], "Clientes en riesgo")
      } else ver_segmentos(segmento, segmento)
    })
    # Detalle ----
    detalle <- reactive({
      x <- elegido$aplicar(d())
      x$Descartado <- ifelse(x$descartado, "Sí", "No")
      x
    })
    lista <- .ana_tabla("detalle", detalle, c(PerCod = "Código", Cliente = "Cliente", Responsable = "Asesor",
      region = "Región", comprador = "Tipo de comprador", Estado = "Estado", Descartado = "Descartado",
      Incorporacion = "Incorporación", Ultima = "Última compra", Dias = "Días desde la última compra", R = "R",
      Frecuencia = "Número de compras", Ciclo = "Ciclo (días)", F = "F", Margen = "MNFCC",
      MargenRef = "MNFCC histórico", M = "M", Sacos = "Sacos", SacosRef = "Sacos históricos", V = "V",
      Tasa = "Tasa promedio", MargenLibra = "Margen US¢/lb", Codigo = "R-F-M-V",
      Anterior = "Segmento anterior", Segmento = "Segmento", Cambio = "Cambio", Accion = "Acción sugerida"),
      c(Incorporacion = "fecha", Ultima = "fecha", Dias = "entero", R = "entero", F = "entero", M = "entero",
        V = "entero", Frecuencia = "entero", Ciclo = "entero", Margen = "moneda_entera", MargenRef = "moneda_entera",
        Sacos = "entero", SacosRef = "entero", Tasa = "moneda_unitaria", MargenLibra = "unit"),
      id_col = "PerCod", modo_seleccion = "fila", nombre_archivo = "rfmv_clientes")
    observeEvent(lista$seleccion(), {
      codigo <- lista$seleccion()$fila$PerCod
      lista$limpiar()
      ficha(codigo)
    })
    # Ficha: situación actual y evolución de los cuatro puntajes.
    abierto <- reactiveVal(NULL)
    ficha <- function(codigo) {
      x <- d()[d()$PerCod == codigo, , drop = FALSE]
      if (!nrow(x)) return(invisible(NULL))
      abierto(codigo)
      dato <- function(etiqueta, valor) racafeForms::racafeInfoItem(etiqueta, valor, empty = "Sin dato")
      showModal(racafeForms::racafeModalDetail(title = "Ficha RFMV", size = "subventana1", easy_close = TRUE,
        .titulo_dato(.cliente_etiqueta(x$PerCod, x$Cliente)),
        racafeForms::racafeInfoGrid(columns = 4,
          dato("Segmento", x$Segmento), dato("Segmento anterior", x$Anterior), dato("R-F-M-V", x$Codigo),
          dato("Acción sugerida", x$Accion),
          dato("Última compra", .formato_fecha_crm(x$Ultima)), dato("Días desde la última compra", x$Dias),
          dato("Ciclo habitual", if (is.na(x$Ciclo)) NA else paste(.ana_texto(x$Ciclo, "entero"), "días")),
          dato("Margen US¢/lb", .ana_texto(x$MargenLibra, "unit"))),
        .nota_pie_crm(paste("Margen US¢/lb calculado con", .ana_calculo(x))),
        .titulo_seccion("Evolución de los puntajes", descripcion = "Últimos 12 cierres de mes, de 1 a 5."),
        .prosp_grafica_ui(ns("ficha_puntajes"), 220),
        .titulo_seccion("Sacos y margen de cada ventana"), .prosp_tabla_ui(ns("ficha_tabla"), searchable = FALSE),
        div(class = "d-flex flex-wrap", style = "gap:8px;", elegido$boton(),
            .boton(ns("consultar"), "Consulta por cliente", "user"))))
    }
    propia <- reactive({
      x <- historia()[historia()$PerCod == req(abierto()), , drop = FALSE]
      x$Grupo <- .etiquetas_mes_crm(format(x$corte, "%Y-%m"))
      x
    })
    output$ficha_puntajes <- plotly::renderPlotly({
      m <- t(as.matrix(propia()[names(.rfmv_puntajes)]))
      dimnames(m) <- list(unname(.rfmv_puntajes), propia()$Grupo)
      .ana_mapa(m, c(x = "Cierre", y = ""), "entero", "Puntaje:", 220)
    })
    .ana_tabla("ficha_tabla", reactive(propia()[rev(seq_len(nrow(propia()))), , drop = FALSE]),
               c(Grupo = "Cierre", Segmento = "Segmento", Sacos = "Sacos", Margen = "Margen"),
               c(Sacos = "entero", Margen = "moneda_entera"), searchable = FALSE, nombre_archivo = "rfmv_evolucion")
    observeEvent(input$consultar, {
      removeModal()
      consultar(abierto())
    })
  })
}
