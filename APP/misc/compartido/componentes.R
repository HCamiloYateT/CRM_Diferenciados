# Componentes reutilizados en los módulos ----

.disponible_api <- function(paquete, funcion) {
  requireNamespace(paquete, quietly = TRUE) && funcion %in% getNamespaceExports(paquete)
}

.nota <- function(texto, tipo = "info") {
  if (.disponible_api("racafeForms", "racafeFormMessage")) {
    return(racafeForms::racafeFormMessage(texto, type = tipo))
  }
  clases <- c(info = "info", warning = "warning", error = "danger", empty = "secondary", muted = "secondary")
  div(class = paste("alert", paste0("alert-", clases[[tipo]])), role = "status", texto)
}

.nota_pie_crm <- function(items, ...) {
  racafeForms::racafeNoticeList(items, font_size = 11, text_color = "#495057", accent_color = "#DA291C", ...)
}

.plotly_hover_crm <- function(dimension, medida, valor) {
  paste0(dimension, "<br><b>", medida, "</b> ", valor, "<extra></extra>")
}

.etiquetas_crm_ui <- function(etiquetas) {
  etiquetas <- unique(trimws(as.character(etiquetas)))
  etiquetas <- etiquetas[!is.na(etiquetas) & nzchar(etiquetas)]
  if (!length(etiquetas)) return(NULL)
  tags$ul(class = "crm-etiquetas list-unstyled d-flex flex-wrap mb-0", lapply(etiquetas, function(etiqueta) {
    tags$li(class = "mr-1 mb-1", tags$span(class = "badge font-weight-normal",
                                           style = "background:#e1ecf4;color:#284f6c;font-size:.78rem;", etiqueta))
  }))
}

.subtitulo <- function(texto, nivel = tags$h2) nivel(class = "rf-group-title", texto)

# Ayuda al pasar el cursor e iconos desplegables. Requieren racafeForms 0.10.0.
.ayuda_crm <- function(...) if (.disponible_api("racafeForms", "racafeHint")) racafeForms::racafeHint(...)
.metodologia_crm <- function(items, titulo = "Metodología", icono = "lightbulb") {
  if (is.null(items)) return(NULL)
  if (.disponible_api("racafeForms", "racafeMethodology")) {
    return(racafeForms::racafeMethodology(.nota_pie_crm(items), title = titulo, icon = icono))
  }
  tags$details(class = "ml-2", tags$summary(titulo), .nota_pie_crm(items))
}

# Elemento de una metodología o de un glosario: el concepto en negrita y su cálculo o definición.
.concepto <- function(nombre, ...) tags$span(tags$strong(paste0(nombre, ". ")), ...)

# Iconos de ayuda de una sección: cómo se calcula, qué significa cada término y cómo se lee la gráfica.
.ayudas_crm <- function(metodologia = NULL, glosario = NULL, lectura = NULL) {
  tagList(.metodologia_crm(metodologia), .metodologia_crm(glosario, "Glosario", "book"),
          .metodologia_crm(lectura, "Cómo leer la gráfica", "eye"))
}

# Encabezado de sección: título, ayudas, control opcional a la derecha y una línea de contexto.
.titulo_seccion <- function(texto, control = NULL, descripcion = NULL, ...) {
  div(class = "border-bottom mt-3 mb-2 pb-1",
      # La altura mínima es la de los iconos de ayuda: así quedan alineadas dos secciones vecinas, con y sin ellos.
      div(class = "d-flex flex-wrap align-items-center justify-content-between", style = "min-height:30px;",
          div(class = "d-flex flex-wrap align-items-center", tags$h2(class = "h5 mb-0", texto), .ayudas_crm(...)),
          control),
      if (!is.null(descripcion)) tags$small(class = "text-muted", descripcion))
}

# Sección plegable de toda la app: un título con su flecha, sin recuadro.
.plegable_crm <- function(id, titulo, ..., abierto = FALSE) {
  if (.disponible_api("racafeShiny", "racafeCollapsible")) {
    return(racafeShiny::racafeCollapsible(id, titulo, open = abierto, ..., color = "#6C757D",
                                          header = tags$h2(class = "h5 mb-0", titulo)))
  }
  tags$details(id = id, open = if (abierto) NA, tags$summary(titulo), ...)
}

# Tabla con todas las filas a la vista: se desplaza por dentro, con el encabezado fijo, y no pasa de 500 px con sus
# controles. Requiere racafeShiny 1.6.1: las versiones anteriores tardan más de 30 s con 800 filas.
.tabla_desplazable <- function(d, ...) {
  tabla <- racafeShiny::racafeTableVancouver(d, header_color = "#495057", header_width = 1.5, decimals = NULL,
                                             max_height = 440, ...)
  gt::tab_style(tabla, "position:sticky;top:0;z-index:1;background:#FFFFFF;", gt::cells_column_labels())
}

# Si una salida está a la vista.
.visible_crm <- function(salida, session = shiny::getDefaultReactiveDomain()) {
  isFALSE(session$rootScope()$clientData[[paste0("output_", session$ns(salida), "_hidden")]])
}

# La tabla corporativa calcula sus datos aunque su vista no se haya abierto; así espera a que esté a la vista.
.tabla_completa <- function(id, datos, ...) {
  visibles <- reactive({
    req(.visible_crm(paste0(id, "-tabla")))
    datos()
  })
  racafeModulos::TablaVancouverServer(id, visibles, ..., page_size = .Machine$integer.max,
                                      tabla_fn = .tabla_desplazable,
                                      descargable = requireNamespace("writexl", quietly = TRUE))
}

# Interruptor sin margen inferior, para que quede centrado con el título que lo acompaña.
.interruptor_titulo <- function(id, etiqueta, valor) {
  div(shiny::tagAppendAttributes(racafeForms::racafeInputSwitch(id, etiqueta, value = valor), class = "mb-0"))
}

# Los nombres propios no van en h1-h6: interactions.js les cambia las mayúsculas a esos títulos.
.titulo_dato <- function(texto) div(class = "rf-group-title", role = "heading", `aria-level` = "2", texto)

.boton <- function(id, etiqueta, simbolo) {
  if (.disponible_api("racafeForms", "racafeButton")) {
    return(racafeForms::racafeButton(id, etiqueta, icon = simbolo, size = "xxs", variant = "secondary",
                                     title = etiqueta))
  }
  actionButton(id, etiqueta, icon = icon(simbolo), class = "btn-sm btn-outline-secondary", title = etiqueta)
}

.bloqueado <- function(etiqueta, razon) {
  div(class = "crm-bloqueado", .boton_inactivo(etiqueta), tags$small(razon))
}

# Acción visible que todavía no tiene servicio; el id solo cumple la firma del componente.
.boton_inactivo <- function(etiqueta) {
  id <- paste0("inactivo_", gsub("[^a-z]", "_", tolower(etiqueta)))
  racafeForms::racafeButton(id, etiqueta, size = "xxs", variant = "secondary", disabled = TRUE)
}

.tabla_ui <- function(id) {
  if (.disponible_api("racafeModulos", "TablaVancouverUI")) {
    return(racafeModulos::TablaVancouverUI(id, descargable = FALSE))
  }
  div(class = "crm-tabla table-responsive", tableOutput(id))
}

# Fechas para presentación en Colombia ----

.HoyProductos <- function() as.Date(Sys.time(), tz = "America/Bogota")

.formato_fecha_crm <- function(x, mes = FALSE) {
  if (mes) return(sub("^([0-9]{4})-([0-9]{2})$", "\\2/\\1", as.character(x)))
  if (inherits(x, "POSIXt")) {
    zona <- "America/Bogota"
    fecha <- format(x, "%d/%m/%Y %I:%M", tz = zona)
    sufijo <- ifelse(format(x, "%H", tz = zona) < "12", "a. m.", "p. m.")
    return(ifelse(is.na(x), NA_character_, paste(fecha, sufijo)))
  }
  format(x, "%d/%m/%Y")
}

.meses_crm <- c("Enero", "Febrero", "Marzo", "Abril", "Mayo", "Junio", "Julio", "Agosto", "Septiembre", "Octubre",
                "Noviembre", "Diciembre")
.meses_abreviados_crm <- c("ene", "feb", "mar", "abr", "may", "jun", "jul", "ago", "sep", "oct", "nov", "dic")

.etiquetas_mes_crm <- function(periodos) {
  periodos <- as.character(periodos)
  meses <- which(grepl("^[0-9]{4}-(0[1-9]|1[0-2])$", periodos))
  anios <- substr(periodos[meses], 1L, 4L)
  etiquetas <- .meses_abreviados_crm[as.integer(substr(periodos[meses], 6L, 7L))]
  periodos[meses] <- if (length(unique(anios)) > 1L) paste(etiquetas, anios) else etiquetas
  periodos
}

# Mes completo de una etiqueta abreviada: «ene 2026» pasa a «Enero 2026». Lo que no es un mes queda igual.
.mes_completo_crm <- function(etiquetas) {
  etiquetas <- as.character(etiquetas)
  patron <- "^([a-z]{3})($| [0-9]{4}.*$)"
  mes <- match(sub(patron, "\\1", tolower(etiquetas)), .meses_abreviados_crm)
  ifelse(is.na(mes), etiquetas, paste0(.meses_crm[mes], sub(patron, "\\2", tolower(etiquetas))))
}

.formato_moneda_crm <- function(x) {
  vapply(x, function(valor) {
    if (is.na(valor)) return(NA_character_)
    paste0("$", format(valor, big.mark = ".", decimal.mark = ",", trim = TRUE, scientific = FALSE, digits = 10L))
  }, character(1), USE.NAMES = FALSE)
}

# Encabezados legibles de los campos; los que no están en la lista se separan en palabras.
.etiquetas_columnas <- c(
  PerCod = "Código de cliente", pedido_id = "ID del pedido", PdcCod = "Pedido", CiaCod = "Compañía",
  PdcLin = "Línea",
  LinNegCod = "Línea de negocio", UMeCod = "Unidad", PaiCodDtn = "Destino", PaiCodOri = "Origen",
  PaisDtn = "País de destino", ProCod = "Código de producto", MrcCod = "Código de marca",
  MCCod = "Código de nombre comercial", MrcNom = "Marca", MCNom = "Nombre comercial", ProNom = "Producto",
  CLMrcNom = "Marca", CLMCNom = "Nombre comercial", PdcUsu = "Creado por", fecha_creacion = "Fecha de creación",
  estado_original = "Estado", periodo_cabecera = "Mes de embarque", cantidad = "Cantidad", sacos = "Sacos",
  valor = "Valor", moneda = "Moneda", cohorte = "Cohorte", pedido = "Pedido",
  MNFCC_COP = "MNFCC ($COP)",
  UltimoPedido = "Último pedido", oportunidad_id = "Oportunidad", oferta_id = "Oferta", contacto_id = "Contacto",
  tarea_id = "Tarea", muestra_id = "Muestra", tipo = "Tipo", estado = "Estado", responsable = "Responsable",
  asunto = "Asunto", producto = "Marca o nombre comercial", embarque_estimado = "Embarque estimado", motivo = "Motivo",
  proxima_accion = "Próxima acción", fecha_proxima = "Fecha próxima",
  fecha_proxima_accion = "Fecha de la próxima acción", UsuarioCreacion = "Creado por", item = "Elemento",
  codigo = "Código", periodo = "Mes", grupo = "Elemento", pais = "País", marca = "Marca",
  PesoFCC = "Peso FCC (kg)", VariedadPais = "Elementos en el país", SacosInicial = "Sacos iniciales",
  SacosFinal = "Sacos finales", VariacionSacos = "Variación de sacos", SacosHistoricos = "Sacos históricos",
  Ultimo = "Último", RetencionPct = "Retención (%)", Items = "Elementos", ItemsInicial = "Elementos iniciales",
  ItemsFinal = "Elementos finales", evidencia = "Cestas con ambos", q_valor = "Valor q",
  nombre = "Nombre", correo = "Correo",
  telefono = "Teléfono", red = "Redes sociales o enlaces",
  preferencia_calidad = "Preferencia de calidad", unidad = "Unidad",
  condiciones = "Condiciones", fecha = "Fecha", calidad = "Calidad", resultado = "Resultado",
  actualizada = "Actualizada", seguimiento = "Seguimiento", iso2 = "País (ISO)", pedidos = "Pedidos",
  clientes = "Clientes", creada = "Fecha de registro", Limite = "Fecha límite",
  Elemento = "Marca o nombre comercial", SacosPedidos = "Sacos pedidos", CumplSacos = "Cumplimiento",
  MargenCOP = "Margen ($COP)"
)

.etiqueta_columna <- function(campos) {
  # Los nombres con espacios u otros signos ya son de presentación.
  tecnico <- grepl("^[A-Za-z0-9_]+$", campos) & grepl("^[a-z]|_|[a-z][A-Z]", campos)
  palabras <- tolower(gsub("([a-z])([A-Z])", "\\1 \\2", gsub("_", " ", campos)))
  separados <- paste0(toupper(substr(palabras, 1L, 1L)), substring(palabras, 2L))
  unname(ifelse(campos %in% names(.etiquetas_columnas), .etiquetas_columnas[campos],
                ifelse(tecnico, separados, campos)))
}

.campos_cop <- c("MNFCC", "MNFCC_COP", "PptoMNFCC", "DiferenciaMNFCC", "MargenCOP")
.campos_moneda <- c(.campos_cop, "valor", "PptoMargenUScentLb", "diferencial_venta", "fcc")

# Los conteos van sin decimales y los valores monetarios siguen siendo números, para que ordenen bien.
.formatos_columnas <- function(tabla) {
  formatos <- lapply(names(tabla), function(campo) {
    if (!is.numeric(tabla[[campo]])) return(NULL)
    if (campo %in% .campos_moneda) {
      return(list(format = list(prefix = "$", digits = if (campo %in% .campos_cop) 0 else 2)))
    }
    if (is.integer(tabla[[campo]])) list(format = list(digits = 0))
  })
  Filter(Negate(is.null), stats::setNames(formatos, names(tabla)))
}

# Presenta una tabla con encabezados legibles, formatos y mensaje cuando no hay datos.
.tabla_server <- function(id, datos, output) {
  corporativa <- .disponible_api("racafeModulos", "TablaVancouverServer")
  presentacion <- reactive({
    tabla <- datos()
    if (is.null(tabla)) return(NULL)
    for (campo in names(tabla)) {
      x <- tabla[[campo]]
      if (!corporativa && campo %in% .campos_moneda && is.numeric(x)) tabla[[campo]] <- .formato_moneda_crm(x)
      if (inherits(x, c("Date", "POSIXt"))) tabla[[campo]] <- .formato_fecha_crm(x)
      if (campo %in% c("Mes", "Cohorte", "mes", "cohorte", "periodo", "periodo_cabecera")) {
        tabla[[campo]] <- .formato_fecha_crm(tabla[[campo]], mes = TRUE)
      }
      if (campo %in% c("fecha_creacion_original", "fecha_embarque_original")) {
        hora <- grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}[ T][0-9]{2}:[0-9]{2}", x)
        dia <- !hora & !is.na(.dp_fecha(x))
        tabla[[campo]][dia] <- .formato_fecha_crm(.dp_fecha(x[dia]))
        instante <- as.POSIXct(sub("T", " ", x[hora], fixed = TRUE), format = "%Y-%m-%d %H:%M",
                               tz = "America/Bogota")
        tabla[[campo]][hora] <- .formato_fecha_crm(instante)
      }
    }
    tabla
  })
  if (corporativa) {
    racafeModulos::TablaVancouverServer(id, data = presentacion, descargable = FALSE,
                                        col_labels = reactive({
                                          campos <- names(presentacion())
                                          stats::setNames(as.list(.etiqueta_columna(campos)), campos)
                                        }),
                                        col_specs = reactive(.formatos_columnas(presentacion())))
  } else {
    output[[id]] <- renderTable({
      tabla <- presentacion()
      req(!is.null(tabla), nrow(tabla))
      names(tabla) <- .etiqueta_columna(names(tabla))
      tabla
    }, striped = TRUE, bordered = FALSE, digits = 6, na = "—", spacing = "s")
  }
}

# Identificación comercial ----

.cliente_etiqueta <- function(percod, nombre) {
  nombre <- rep_len(nombre, length(percod))
  ifelse(is.na(nombre) | !nzchar(trimws(nombre)), percod, paste(percod, "·", nombre))
}

.etiquetar_clientes <- function(datos, clientes) {
  if (is.null(datos) || !"PerCod" %in% names(datos)) return(datos)
  nombre <- if ("PerRazSoc" %in% names(datos)) {
    datos$PerRazSoc
  } else if (!is.null(clientes)) clientes$PerRazSoc[match(datos$PerCod, clientes$PerCod)] else NA_character_
  datos$PerCod <- .cliente_etiqueta(datos$PerCod, nombre)
  datos
}

.formulario_crm <- function(contenido) {
  if (.disponible_api("racafeForms", "racafeForm")) {
    racafeForms::racafeForm(contenido, variant = "plain")
  } else contenido
}

# Resume cada cliente con sus pedidos, sacos, margen y último pedido.
.clientes_vista <- function(clientes, pedidos = NULL, margenes = NULL) {
  if (is.null(clientes)) return(NULL)
  ids <- clientes$PerCod
  conteo <- if (is.null(pedidos)) rep(NA_integer_, length(ids)) else {
    tabulate(match(pedidos$PerCod, ids), nbins = length(ids))
  }
  grupos <- if (is.null(pedidos)) list() else split(pedidos$fecha_creacion, pedidos$PerCod)
  ultima <- vapply(grupos, function(x) if (all(is.na(x))) NA_real_ else as.numeric(max(x, na.rm = TRUE)), numeric(1))
  datos <- data.frame(Cliente = .cliente_etiqueta(ids, clientes$PerRazSoc), Estado = rep("Cliente", length(ids)),
                      Pedidos = conteo,
                      Sacos = if (is.null(pedidos)) rep(NA_real_, length(ids)) else
                        .dp_agregar(pedidos$PerCod, pedidos$sacos, ids),
                      MNFCC_COP = if (is.null(margenes)) rep(NA_real_, length(ids)) else
                        .dp_agregar(margenes$PerCod, margenes$MNFCC, ids),
                      UltimoPedido = as.Date(unname(ultima[match(ids, names(ultima))]), origin = "1970-01-01"))
  extras <- c(pais = "País", CiuExtNom = "Ciudad", CliCont = "Contacto", CliTel = "Teléfono",
              CliConCom = "Contacto comercial", CliTelCom = "Teléfono comercial", CliEmlCom = "Correo comercial")
  for (campo in intersect(names(extras), names(clientes))) datos[[extras[[campo]]]] <- clientes[[campo]]
  datos
}

.selector_clientes <- function(id, etiqueta, multiple = FALSE, placeholder = "Buscar por código de cliente o nombre") {
  campo <- shiny::selectizeInput(id, etiqueta, choices = NULL, multiple = multiple,
                                 options = list(placeholder = placeholder, maxOptions = 50))
  shiny::tagAppendAttributes(campo, class = "rf-field crm-pedido-selector")
}

# Sugiere marcas o nombres comerciales ya vendidos y admite uno nuevo.
.selector_comercial <- function(id, etiqueta, opciones = NULL, seleccion = NULL, multiple = FALSE, crear = TRUE,
                                ayuda = if (crear) "Elija o escriba" else "Elija una opción") {
  # Al salir del campo también se agrega lo escrito sin pulsar Enter.
  campo <- shiny::selectizeInput(id, etiqueta, opciones, selected = seleccion, multiple = multiple,
                                 options = list(create = crear, createOnBlur = crear && multiple, placeholder = ayuda,
    render = I("{option_create: function(d, escape) {
      return '<div class=\"create\">Agregar <strong>' + escape(d.input) + '</strong></div>';
    }}")))
  shiny::tagAppendAttributes(campo, class = "rf-field crm-pedido-selector")
}

.comercial_vendidos <- function(lineas, columna) {
  if (!is.null(lineas)) sort(unique(stats::na.omit(.prod_texto(lineas, columna))))
}

# Una opción repetida deja el selector vacío: el valor elegido solo se agrega si falta.
.comercial_opciones <- function(opciones, seleccion) {
  c(as.list(unique(c("", setdiff(seleccion, unlist(opciones))))), as.list(opciones))
}

.actualizar_selector_comercial <- function(session, id, opciones, seleccion) {
  shiny::updateSelectizeInput(session, id, choices = .comercial_opciones(opciones, seleccion),
                              selected = seleccion %||% "")
}

.actualizar_selector_clientes <- function(session, id, clientes, seleccion) {
  opciones <- character()
  if (!is.null(clientes) && nrow(clientes)) {
    nombre <- clientes$PerRazSoc
    rotulos <- .cliente_etiqueta(clientes$PerCod, nombre)
    opciones <- stats::setNames(clientes$PerCod, rotulos)
  }
  # Una selección de longitud cero no borra el valor anterior; la cadena vacía sí.
  seleccion <- intersect(seleccion, opciones)
  shiny::updateSelectizeInput(session, id, choices = opciones, selected = if (length(seleccion)) seleccion else "",
                              server = TRUE)
}
