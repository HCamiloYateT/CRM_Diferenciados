# Conversión: embudo, tasas, velocidad, pérdida, actividad reciente y ubicación ----

# Registros mínimos para comparar la conversión de un origen con la de los demás.
.conversion_minimo <- 5L
# Rojo para el resultado, como lo real en Presupuesto; los otros dos tonos también salen de sus gráficas.
.conversion_colores <- c(Cliente = "#DA291C", `En proceso` = "#D8A145", Descartada = "#48515A")
.conversion_metodologia <- list(
  .concepto("Registros", "Entidades registradas en prospección, sin importar su etapa actual. No cuenta a los clientes",
            "que ya compraban antes de registrarse."),
  .concepto("Prospectos, leads y clientes", "Registros que llegaron a esa etapa o a una posterior, aunque después se",
            "descartaran."),
  .concepto("Contacto → lead", "Contactos que llegaron a lead o a cliente ÷ registros que pasaron por Contacto."),
  .concepto("Prospecto → lead", "Prospectos que llegaron a lead o a cliente ÷ registros que pasaron por Prospecto."),
  .concepto("Lead → cliente", "Leads con primer pedido ÷ registros que pasaron por Lead. Puede no coincidir con",
            "dividir las columnas, porque algunos llegan a cliente sin pasar por Lead."),
  .concepto("Mejor origen", paste("El de mayor contacto → cliente entre los que tienen", .conversion_minimo,
                                  "registros o más.")),
  .concepto("Descarte", "Descartados desde la etapa ÷ registros que pasaron por ella."))
# Código ISO de dos letras seguido del de tres, que es el que usa el mapa.
.conversion_iso <- strsplit(paste(
  "ADAND AEARE AFAFG AGATG AIAIA ALALB AMARM AOAGO AQATA ARARG ASASM ATAUT AUAUS AWABW AXALA AZAZE BABIH BBBRB",
  "BDBGD BEBEL BFBFA BGBGR BHBHR BIBDI BJBEN BLBLM BMBMU BNBRN BOBOL BQBES BRBRA BSBHS BTBTN BVBVT BWBWA BYBLR",
  "BZBLZ CACAN CCCCK CDCOD CFCAF CGCOG CHCHE CICIV CKCOK CLCHL CMCMR CNCHN COCOL CRCRI CUCUB CVCPV CWCUW CXCXR",
  "CYCYP CZCZE DEDEU DJDJI DKDNK DMDMA DODOM DZDZA ECECU EEEST EGEGY EHESH ERERI ESESP ETETH FIFIN FJFJI FKFLK",
  "FMFSM FOFRO FRFRA GAGAB GBGBR GDGRD GEGEO GFGUF GGGGY GHGHA GIGIB GLGRL GMGMB GNGIN GPGLP GQGNQ GRGRC GSSGS",
  "GTGTM GUGUM GWGNB GYGUY HKHKG HMHMD HNHND HRHRV HTHTI HUHUN IDIDN IEIRL ILISR IMIMN ININD IOIOT IQIRQ IRIRN",
  "ISISL ITITA JEJEY JMJAM JOJOR JPJPN KEKEN KGKGZ KHKHM KIKIR KMCOM KNKNA KPPRK KRKOR KWKWT KYCYM KZKAZ LALAO",
  "LBLBN LCLCA LILIE LKLKA LRLBR LSLSO LTLTU LULUX LVLVA LYLBY MAMAR MCMCO MDMDA MEMNE MFMAF MGMDG MHMHL MKMKD",
  "MLMLI MMMMR MNMNG MOMAC MPMNP MQMTQ MRMRT MSMSR MTMLT MUMUS MVMDV MWMWI MXMEX MYMYS MZMOZ NANAM NCNCL NENER",
  "NFNFK NGNGA NINIC NLNLD NONOR NPNPL NRNRU NUNIU NZNZL OMOMN PAPAN PEPER PFPYF PGPNG PHPHL PKPAK PLPOL PMSPM",
  "PNPCN PRPRI PSPSE PTPRT PWPLW PYPRY QAQAT REREU ROROU RSSRB RURUS RWRWA SASAU SBSLB SCSYC SDSDN SESWE SGSGP",
  "SHSHN SISVN SJSJM SKSVK SLSLE SMSMR SNSEN SOSOM SRSUR SSSSD STSTP SVSLV SXSXM SYSYR SZSWZ TCTCA TDTCD TFATF",
  "TGTGO THTHA TJTJK TKTKL TLTLS TMTKM TNTUN TOTON TRTUR TTTTO TVTUV TWTWN TZTZA UAUKR UGUGA UMUMI USUSA UYURY",
  "UZUZB VAVAT VCVCT VEVEN VGVGB VIVIR VNVNM VUVUT WFWLF WSWSM XKXKK YEYEM YTMYT ZAZAF ZMZMB ZWZWE"), " ")[[1L]]

# Cajas de cada sección: título, ícono y nota.
.conversion_cajas <- list(
  estado = list(
    contactos = c("Contactos", "address-book", "Etapa actual: Contacto."),
    prospectos = c("Prospectos", "handshake", "Etapa actual: Prospecto."),
    leads = c("Leads", "user-plus", "Etapa actual: Lead."),
    clientes = c("Clientes", "users", "Nuevos y activos; incluye la carga inicial."),
    clientes_recuperar = c("Por recuperar", "user-clock", "Clientes que superaron su ventana de compra."),
    descartados = c("Descartados", "ban", "Etapa actual: Descartado.")),
  tasas = list(
    tasa_contacto = c("Contacto → lead", "arrow-right", "Contactos que llegaron a lead o a cliente."),
    tasa_prospecto = c("Prospecto → lead", "arrow-right", "Prospectos que llegaron a lead o a cliente."),
    tasa_lead = c("Lead → cliente", "arrow-right", "Leads que hicieron su primer pedido."),
    mejor_origen = c("Mejor origen", "trophy", paste("Mayor conversión de contacto a cliente, con",
                                                     .conversion_minimo, "registros o más."))),
  velocidad = list(
    dias_lead = c("Días hasta lead", "hourglass-half", "Promedio desde el contacto."),
    dias_cliente = c("Días de lead a cliente", "hourglass-half", "Promedio desde lead hasta el primer pedido."),
    dias_ciclo = c("Días del ciclo completo", "stopwatch", "Promedio desde el contacto hasta el primer pedido.")),
  perdida = list(
    descarte_CONTACTO = c("Descarte en contacto", "circle-xmark", "Sobre todos los que pasaron por Contacto."),
    descarte_PROSPECTO = c("Descarte en prospecto", "circle-xmark", "Sobre todos los que pasaron por Prospecto."),
    descarte_LEAD = c("Descarte en lead", "circle-xmark", "Sobre todos los que pasaron por Lead."),
    motivo = c("Motivo principal", "list-check", "El más frecuente entre los descartados antes de comprar.")),
  recientes = list(
    recientes_contactos = c("Contactos nuevos", "calendar-plus", "Registrados en los últimos 30 días."),
    recientes_leads = c("Leads nuevos", "calendar-plus", "Pasaron a Lead en los últimos 30 días."),
    recientes_clientes = c("Clientes nuevos", "calendar-plus", "Primer pedido en los últimos 30 días.")))

# Datos ----

# Paso entre dos etapas con las reglas de las vistas por etapa; las gestiones no hacen falta aquí.
.conversion_paso <- function(d, desde, hacia) .prosp_paso(d, .gestion_filas(NULL, "empresa_eventos"), desde, hacia)

.conversion_tasa <- function(d, desde, hacia) {
  paso <- .conversion_paso(d, desde, hacia)
  .presupuesto_razon(sum(paso$convertido), nrow(paso))
}

# Registros que llegaron a cada etapa o a una posterior.
.conversion_alcance <- function(d) {
  etapas <- c(.prosp_previas, "CLIENTE")
  vapply(stats::setNames(seq_along(etapas), etapas), function(i) {
    if (i == 1L) nrow(d) else sum(rowSums(!is.na(d[etapas[i:length(etapas)]])) > 0)
  }, integer(1))
}

.conversion_medir <- function(d) {
  alcance <- .conversion_alcance(d)
  data.frame(Contactos = alcance[["CONTACTO"]], Prospectos = alcance[["PROSPECTO"]], Leads = alcance[["LEAD"]],
             Clientes = alcance[["CLIENTE"]], Descartados = sum(d$resultado == "Descartada"),
             Tasa = .conversion_tasa(d, "CONTACTO", "CLIENTE"), TasaContacto = .conversion_tasa(d, "CONTACTO", "LEAD"),
             TasaLead = .conversion_tasa(d, "LEAD", "CLIENTE"))
}

# Orígenes con registros suficientes, del de mayor conversión al de menor.
.conversion_origenes <- function(d) {
  x <- .prosp_agrupar(d, d$origen, .conversion_medir)
  x <- x[x$Grupo != "TOTAL" & x$Contactos >= .conversion_minimo, , drop = FALSE]
  x[order(-x$Tasa, -x$Clientes), , drop = FALSE]
}

# Jerarquía de descartes: etapa, origen y motivo, con el color de la etapa aclarado en cada nivel.
.conversion_descartes <- function(d) {
  d <- d[d$resultado == "Descartada", , drop = FALSE]
  niveles <- data.frame(etapa = d$previa, origen = d$origen, motivo = d$motivo)
  niveles[is.na(niveles)] <- "Sin registrar"
  do.call(rbind, lapply(seq_along(niveles), function(i) {
    clave <- do.call(paste, c(unname(niveles[seq_len(i)]), sep = "|"))
    primera <- !duplicated(clave)
    x <- niveles[primera, , drop = FALSE]
    base <- .colores_etapa_crm[x$etapa]
    base[is.na(base)] <- .colores_etapa_crm[["CONTACTO"]]
    claro <- c(0, 0.45, 0.72)[i]
    rgb <- grDevices::col2rgb(base)
    data.frame(id = clave[primera], etiqueta = if (i == 1L) .conversion_etapa(x$etapa) else x[[i]],
               padre = if (i == 1L) rep("", nrow(x)) else do.call(paste, c(unname(x[seq_len(i - 1L)]), sep = "|")),
               valor = as.integer(table(clave)[clave[primera]]),
               color = grDevices::rgb(t(rgb + (255 - rgb) * claro), maxColorValue = 255))
  }))
}

.conversion_etapa <- function(etapa) ifelse(etapa %in% names(.etapas_crm), .etapas_crm[etapa], etapa)

# Entidades de hoy por país: en prospección, clientes y descartadas.
.conversion_paises <- function(base) {
  x <- .prosp_agrupar(base, base$pais, function(d) {
    data.frame(Total = nrow(d), Prospeccion = sum(d$etapa %in% .prosp_previas),
               Clientes = sum(d$etapa %in% .prosp_clientes), Descartados = sum(d$etapa == "DESCARTADO"))
  })
  x[order(x$Grupo == "TOTAL", -x$Total, x$Grupo), , drop = FALSE]
}

.conversion_iso3 <- function(iso2) substr(.conversion_iso, 3L, 5L)[match(iso2, substr(.conversion_iso, 1L, 2L))]

# Gráficas ----

.conversion_embudo <- function(alcance) {
  etapas <- c("Contacto", "Prospecto", "Lead", "Cliente")
  colores <- unname(.colores_etapa_crm[c(.prosp_previas, "CLIENTE_ACTIVO")])
  # El porcentaje es sobre todos los registros; el blanco no contrasta con el tono de Prospecto.
  p <- plotly::plot_ly(type = "funnel", y = etapas, x = unname(alcance), height = 330, marker = list(color = colores),
    textinfo = "value+percent initial", textposition = "auto", connector = list(fillcolor = "#E9ECEF"),
    insidetextfont = list(color = c("#FFFFFF", "#212529", "#FFFFFF", "#FFFFFF")),
    hovertemplate = .plotly_hover_crm("%{y}", "Registros", "%{x}"))
  .presupuesto_plot(p, list(hovermode = "closest", showlegend = FALSE, margin = list(l = 80, r = 20, b = 10),
    xaxis = list(visible = FALSE), yaxis = list(title = "", categoryorder = "array", categoryarray = etapas)))
}

.conversion_treemap <- function(x) {
  # Compartido muestra las gráficas en mayúsculas: se escriben así para que plotly mida bien el espacio.
  etiquetas <- vapply(strwrap(toupper(x$etiqueta), 16L, simplify = FALSE), function(lineas) {
    paste(htmltools::htmlEscape(lineas), collapse = "<br>")
  }, character(1))
  p <- plotly::plot_ly(type = "treemap", ids = x$id, labels = etiquetas, parents = x$padre,
    values = x$valor, branchvalues = "total", textinfo = "label+value", marker = list(colors = x$color), height = 380,
    hovertemplate = .plotly_hover_crm("%{label}", "Descartados", "%{value}"))
  .presupuesto_plot(p, list(hovermode = "closest", margin = list(l = 0, r = 0, t = 0, b = 0),
                            uniformtext = list(minsize = 9, mode = "hide"),
                            xaxis = list(visible = FALSE), yaxis = list(visible = FALSE)))
}

# plotly no muestra imágenes en su recuadro: este lo reemplaza y pone la bandera arriba a la izquierda.
.conversion_recuadro <- "function(el) {
  let caja = el.querySelector('.crm-mapa-detalle');
  if (!caja) {
    caja = document.createElement('div');
    caja.className = 'crm-mapa-detalle';
    caja.style.cssText = 'position:absolute;z-index:5;display:none;pointer-events:none;background:#FFFFFF;' +
      'border:1px solid #CBD2D9;border-radius:4px;padding:8px 10px;color:#212529;font-size:12px;line-height:1.5;';
    el.style.position = 'relative';
    el.appendChild(caja);
  }
  el.on('plotly_hover', function(e) {
    caja.innerHTML = e.points[0].customdata;
    caja.style.display = 'block';
    const marco = el.getBoundingClientRect();
    const x = e.event.clientX - marco.left + 14;
    const y = e.event.clientY - marco.top + 14;
    caja.style.left = Math.max(0, Math.min(x, marco.width - caja.offsetWidth)) + 'px';
    caja.style.top = Math.max(0, Math.min(y, marco.height - caja.offsetHeight)) + 'px';
  });
  el.on('plotly_unhover', function() { caja.style.display = 'none'; });
}"

# `x` trae una fila por país con sus entidades y sus tasas de conversión.
.conversion_mapa <- function(x) {
  tasa <- function(valor) ifelse(is.finite(valor), vapply(valor, .presupuesto_formato, character(1), "percent"),
                                 "sin registros")
  banderas <- vapply(x$iso2, function(iso) as.character(.bandera_pais(iso) %||% ""), character(1))
  detalle <- paste0("<div style='display:flex;align-items:center;gap:8px;'>", banderas, "<strong>",
                    htmltools::htmlEscape(x$Grupo), "</strong></div><b>Entidades</b> ", x$Total,
                    "<br><b>Contacto → lead</b> ", tasa(x$TasaContacto), "<br><b>Lead → cliente</b> ",
                    tasa(x$TasaLead), "<br><b>Contacto → cliente</b> ", tasa(x$Tasa))
  p <- plotly::plot_ly(type = "choropleth", locations = as.list(x$iso3), z = as.list(x$Total),
    customdata = as.list(detalle), colorscale = list(c(0, "#F6C9C5"), c(1, "#DA291C")), zmin = 0,
    zmax = max(x$Total), showscale = FALSE, marker = list(line = list(color = "#FFFFFF", width = 0.5)), height = 380,
    hoverinfo = "none")
  p <- .presupuesto_plot(p, list(hovermode = "closest", margin = list(l = 0, r = 0, t = 0, b = 0),
    xaxis = list(visible = FALSE), yaxis = list(visible = FALSE),
    geo = list(projection = list(type = "natural earth"), showframe = FALSE, showcoastlines = FALSE, showland = TRUE,
               landcolor = "#E9ECEF", showcountries = TRUE, countrycolor = "#FFFFFF", bgcolor = "rgba(0,0,0,0)",
               lataxis = list(range = c(-56, 80)))))
  htmlwidgets::onRender(p, .conversion_recuadro)
}

# Registros de los últimos 12 meses según su resultado de hoy, en cantidad o como parte del mes.
.conversion_meses <- function(d, relativo = FALSE, hoy = .HoyProductos()) {
  meses <- rev(format(seq(as.Date(format(hoy, "%Y-%m-01")), by = "-1 month", length.out = 12L), "%Y-%m"))
  conteo <- unclass(table(factor(format(d$ingreso_registro, "%Y-%m"), meses),
                          factor(d$resultado, names(.conversion_colores))))
  rownames(conteo) <- .etiquetas_mes_crm(meses)
  .ana_apiladas(conteo, .conversion_colores, relativo = relativo)
}

# Vista ----

# Interfaz de conversión, con las secciones de CRM Nacional.
ConversionUI <- function(id) {
  ns <- NS(id)
  cajas <- function(seccion, ancho) {
    fluidRow(lapply(names(.conversion_cajas[[seccion]]), function(clave) {
      x <- .conversion_cajas[[seccion]][[clave]]
      div(class = ancho, .prosp_caja(ns, clave, x[1L], x[2L], x[3L],
                                     if (clave == "mejor_origen") "Comparar los orígenes"))
    }))
  }
  div(class = "crm-vista", .prosp_encabezado(ns, "Conversión"),
      fluidRow(
        column(7, .titulo_seccion("Embudo de conversión",
                                  descripcion = "Registros que llegaron a cada etapa o a una posterior."),
               .prosp_grafica_ui(ns("embudo"), 330)),
        column(5, .titulo_seccion("Estado actual", descripcion = "Todas las entidades, según su etapa de hoy."),
               cajas("estado", "col-6"))),
      .titulo_seccion("Conversión histórica", metodologia = .conversion_metodologia,
                      glosario = .prosp_glosario),
      cajas("tasas", "col-12 col-sm-6 col-lg-3"),
      do.call(racafeForms::racafeTabs, c(lapply(names(.prosp_dimensiones), function(nombre) {
        tabPanel(nombre, div(class = "pt-2", .prosp_tabla_ui(ns(paste0("tabla_", .prosp_dimensiones[[nombre]])))))
      }), list(id = ns("dimension"), engine = "bs4dash"))),
      .titulo_seccion("Velocidad del ciclo"), cajas("velocidad", "col-12 col-md-4"),
      .titulo_seccion("Pérdida y calidad", descripcion = "Descartados por etapa, origen y motivo.", lectura = list(
        .concepto("Qué muestra", "Dónde se pierden los registros y por qué. Cada recuadro reúne descartados."),
        .concepto("Tamaño", "Entre más grande el recuadro, más descartados tiene. El número es la cantidad."),
        .concepto("Niveles", "De afuera hacia adentro: etapa en la que estaban, origen del contacto y motivo."),
        .concepto("Color", "Un color por etapa; más claro en el origen y en el motivo."),
        .concepto("Cómo usarla", "Haga clic en un recuadro para ampliarlo y en el título superior para volver."),
        .concepto("Cuidado", "Son cantidades, no tasas: un origen con muchos contactos puede tener más descartados",
                  "sin ser peor. Compárelo con las tasas de arriba."),
        .concepto("Al pasar el cursor", "El recorrido del recuadro, sus descartados y qué parte son del nivel",
                  "anterior."))),
      cajas("perdida", "col-12 col-sm-6 col-lg-3"), .prosp_grafica_ui(ns("descartes"), 380),
      .titulo_seccion("Actividad reciente"), cajas("recientes", "col-12 col-md-4"),
      .titulo_seccion("Resultado por mes de registro", .interruptor_titulo(ns("meses_parte"), "Ver al 100%", FALSE),
                      descripcion = paste("Últimos 12 meses. Los más recientes han",
                                                                         "tenido menos tiempo para avanzar.")),
      .prosp_grafica_ui(ns("meses")),
      .titulo_seccion("Ubicación por país", descripcion = paste("Todas las entidades. En el mapa, un rojo más intenso",
                                                              "indica más entidades; pase el cursor para ver sus",
                                                              "tasas de conversión.")),
      uiOutput(ns("sin_iso")),
      fluidRow(column(12, class = "col-lg-6", .prosp_tabla_ui(ns("paises"))),
               column(12, class = "col-lg-6", .prosp_grafica_ui(ns("mapa"), 380), uiOutput(ns("nota_mapa")))))
}

# Servidor de conversión: las tasas usan los registros de prospección; el estado y los países, todas las entidades.
Conversion <- function(id, prosp, acciones) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    .prosp_fuente_server(input, output, session, prosp)
    recorrido <- reactive(.prosp_recorrido(prosp$base(), prosp$eventos()))
    origenes <- reactive(.conversion_origenes(recorrido()))
    # Indicadores ----
    valores <- reactive({
      d <- recorrido()
      n <- function(x) .presupuesto_formato(x, "entero")
      tasa <- function(...) .presupuesto_formato(.conversion_tasa(d, ...), "percent")
      dias <- function(...) .prosp_decimal(mean(.conversion_paso(d, ...)$dias, na.rm = TRUE))
      recientes <- function(fecha) n(sum(d[[fecha]] > .HoyProductos() - 30, na.rm = TRUE))
      perdidos <- d[d$resultado == "Descartada", , drop = FALSE]
      descarte <- vapply(.prosp_previas, function(etapa) {
        .presupuesto_formato(.presupuesto_razon(sum(perdidos$previa %in% etapa), sum(!is.na(d[[etapa]]))), "percent")
      }, character(1))
      motivos <- sort(table(perdidos$motivo), decreasing = TRUE)
      c(vapply(.prosp_vistas, function(etapas) n(sum(prosp$base()$etapa %in% etapas)), character(1)),
        tasa_contacto = tasa("CONTACTO", "LEAD"), tasa_prospecto = tasa("PROSPECTO", "LEAD"),
        tasa_lead = tasa("LEAD", "CLIENTE"), mejor_origen = c(origenes()$Grupo, "—")[1L],
        dias_lead = dias("CONTACTO", "LEAD"), dias_cliente = dias("LEAD", "CLIENTE"),
        dias_ciclo = dias("CONTACTO", "CLIENTE"), stats::setNames(descarte, paste0("descarte_", .prosp_previas)),
        motivo = c(names(motivos), "—")[1L], recientes_contactos = recientes("ingreso_registro"),
        recientes_leads = recientes("LEAD"), recientes_clientes = recientes("CLIENTE"))
    })
    for (nombre in unlist(lapply(unname(.conversion_cajas), names))) local({
      clave <- nombre
      tarjeta <- racafeModulos::cajaValor_server(clave, reactive(valores()[[clave]]), formato = NULL,
                                                 formatear = function(valor) tags$span(valor))
      if (clave != "mejor_origen") return(NULL)
      observeEvent(tarjeta$click_detalle(), {
        showModal(racafeForms::racafeModalDetail(title = "Conversión de contacto a cliente por origen",
                                                 size = "subventana1", easy_close = TRUE,
                                                 .prosp_grafica_ui(ns("origenes"))))
      }, ignoreInit = TRUE)
    })
    # Tablas ----
    for (nombre in names(.prosp_dimensiones)) local({
      etiqueta <- nombre
      dimension <- .prosp_dimensiones[[nombre]]
      .prosp_tabla(paste0("tabla_", dimension),
                   reactive(.prosp_agrupar(recorrido(), recorrido()[[dimension]], .conversion_medir)),
                   reactive(c(Grupo = etiqueta, Contactos = "Contactos", Prospectos = "Prospectos", Leads = "Leads",
                              Clientes = "Clientes", Descartados = "Descartados", Tasa = "Contacto → cliente",
                              TasaContacto = "Contacto → lead", TasaLead = "Lead → cliente")))
    })
    paises <- reactive(.conversion_paises(prosp$base()))
    .prosp_tabla("paises", paises, reactive(c(Grupo = "País", Total = "Total", Prospeccion = "En prospección",
                                              Clientes = "Clientes", Descartados = "Descartados")))
    # Gráficas ----
    con_registros <- reactive({
      validate(need(nrow(recorrido()) > 0, "Sin registros para graficar."))
      recorrido()
    })
    output$embudo <- plotly::renderPlotly(.conversion_embudo(.conversion_alcance(con_registros())))
    output$meses <- plotly::renderPlotly(.conversion_meses(con_registros(), isTRUE(input$meses_parte)))
    output$origenes <- plotly::renderPlotly({
      .prosp_barras(stats::setNames(origenes()$Tasa, origenes()$Grupo), "Conversión", "percent")
    })
    output$descartes <- plotly::renderPlotly({
      validate(need(any(recorrido()$resultado == "Descartada"), "Sin descartados para graficar."))
      .conversion_treemap(.conversion_descartes(recorrido()))
    })
    ubicados <- reactive({
      x <- paises()[paises()$Grupo != "TOTAL", , drop = FALSE]
      x$iso2 <- prosp$base()$iso2[match(x$Grupo, prosp$base()$pais)]
      x$iso3 <- .conversion_iso3(x$iso2)
      tasas <- c("TasaContacto", "TasaLead", "Tasa")
      medidas <- .prosp_agrupar(recorrido(), recorrido()$pais, .conversion_medir)
      x[tasas] <- medidas[match(x$Grupo, medidas$Grupo), tasas]
      x
    })
    # Registros sin código ISO: se corrigen desde aquí, porque sin él no tienen región ni salen en el mapa.
    sin_iso <- reactive(prosp$base()[is.na(prosp$base()$iso2), , drop = FALSE])
    output$sin_iso <- renderUI({
      n <- nrow(sin_iso())
      if (!n) return(NULL)
      tagList(.nota(paste(n, if (n == 1L) "entidad no tiene" else "entidades no tienen",
                          "un país con código ISO. Haga clic en cada una y elija su país en Segmentación."), "warning"),
              .plegable_crm(ns("lista_sin_iso"), "Entidades sin código ISO", .prosp_tabla_ui(ns("tabla_sin_iso"))))
    })
    tabla_sin_iso <- .tabla_completa("tabla_sin_iso", sin_iso, id_col = "empresa_id", modo_seleccion = "fila",
      nombre_archivo = "sin_iso", columnas = c("empresa", "PerCod", "pais", "Responsable"),
      col_labels = c(empresa = "Empresa", PerCod = "Código", pais = "País registrado", Responsable = "Responsable"))
    observeEvent(tabla_sin_iso$seleccion(), {
      codigo <- tabla_sin_iso$seleccion()$fila$empresa_id
      tabla_sin_iso$limpiar()
      acciones$abrir("editar", codigo)
    })
    output$mapa <- plotly::renderPlotly({
      x <- ubicados()
      x <- x[!is.na(x$iso3), , drop = FALSE]
      validate(need(nrow(x) > 0, "Ningún país está homologado para el mapa."))
      .conversion_mapa(x)
    })
    output$nota_mapa <- renderUI({
      x <- ubicados()
      tags$small(class = "text-muted", sum(x$Total[!is.na(x$iso3)]), "de", sum(x$Total),
                 "entidades aparecen en el mapa.")
    })
  })
}
