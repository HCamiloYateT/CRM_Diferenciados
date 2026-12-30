# Prospección: etapas, reglas y operaciones ----

.prosp_compradores <- c("Importador", "Tostador", "Distribuidor", "Cadena", "Casa comercializadora")
.prosp_focos <- c("Estratégico", "Liquidez", "Valor agregado", "Bajo foco", "Potencial")
# Nombres en inglés con los que se guardaron tipos, focos y regiones: se leen con su equivalente en español.
.prosp_equivalencias <- c(Roaster = "Tostador", Distributor = "Distribuidor",
  `Trading House` = "Casa comercializadora", Strategic = "Estratégico", Liquidity = "Liquidez",
  `Value added` = "Valor agregado", `Low focus` = "Bajo foco", Potential = "Potencial", NAM = "Norteamérica",
  `Eur-UE` = "Unión Europea", `Eur-Non EU` = "Europa fuera de la UE",
  `Middle East & Africa` = "Medio Oriente y África", `Asia & Oceania` = "Asia y Oceanía", Latam = "Latinoamérica")
# Región de la ubicación del cliente, no del destino de la carga, según el código ISO de su país.
.prosp_regiones <- lapply(c(
  `Norteamérica` = "US CA BM GL PM",
  `Unión Europea` = "AT BE BG CY CZ DE DK EE ES FI FR GR HR HU IE IT LT LU LV MT NL PL PT RO SE SI SK AX",
  `Europa fuera de la UE` = "AD AL BA BY CH FO GB GG GI IM IS JE LI MC MD ME MK NO RS RU SJ SM UA VA XK",
  `Medio Oriente y África` = paste("AE AM AO AZ BF BH BI BJ BW CD CF CG CI CM CV DJ DZ EG EH ER ET GA GE GH GM GN GQ",
    "GW IL IO IQ IR JO KE KM KW LB LR LS LY MA MG ML MR MU MW MZ NA NE NG OM PS QA RE RW SA SC SD SH SL SN SO SS ST",
    "SY SZ TD TF TG TN TR TZ UG YE YT ZA ZM ZW"),
  `Asia y Oceanía` = paste("AF AS AU BD BN BT CC CK CN CX FJ FM GU HK HM ID IN JP KG KH KI KP KR KZ LA LK MH MM MN",
    "MO MP MV MY NC NF NP NR NU NZ PF PG PH PK PN PW SB SG TH TJ TK TL TM TO TV TW UM UZ VN VU WF WS"),
  `Latinoamérica` = paste("AG AI AR AW BB BL BO BQ BR BS BV BZ CL CO CR CU CW DM DO EC FK GD GF GP GS GT GY HN HT JM",
    "KN KY LC MF MQ MS MX NI PA PE PR PY SR SV SX TC TT UY VC VE VG VI")), function(x) strsplit(x, " ")[[1L]])
.prosp_origenes <- c("Feria", "Referencia", "Visita", "Correo", "Redes sociales", "Otro canal")
# Origen de los clientes que ya compraban al iniciar el registro de prospección. No se puede elegir a mano.
.prosp_carga <- list(origen = "Carga inicial", hasta = as.Date("2026-12-31"))
.prosp_medios <- c("Comentario", "Llamada", "Visita", "Reunión", "Correo", "Feria", "Otro")
.prosp_canales <- c("Correo", "Llamada", "WhatsApp", "Reunión", "Visita")
.prosp_motivos <- c("No cumple el volumen mínimo", "Margen no viable", "Sin interés comercial", "Sin respuesta",
  "Compra a otro proveedor", "Precio no competitivo", "Calidad o certificación no disponible",
  "Riesgo de pago o de crédito", "Dejó de comprar café diferenciado", "Datos inválidos o duplicados", "Otro")
.prosp_previas <- c("CONTACTO", "PROSPECTO", "LEAD")
.prosp_clientes <- c("CLIENTE_NUEVO", "CLIENTE_ACTIVO", "A_RECUPERAR")
# Días sin gestión desde los que una tarjeta se marca en amarillo y en rojo.
.prosp_alertas <- c(15L, 30L)
# Ventana de actividad, en días: ciclos de compra del cliente, con un mínimo y un máximo.
.prosp_ventana <- list(ciclos = 2, minimo = 90, maximo = 365)

.prosp_metodologia <- list(
  .concepto("Días sin gestión", paste("Hoy − fecha del último registro o cambio de etapa. Alerta desde",
                                      .prosp_alertas[1L], "días y crítica desde", paste0(.prosp_alertas[2L], "."))),
  .concepto("Ciclo de compra", "Mediana de los días entre las fechas de pedido consecutivas del cliente.",
            "Necesita al menos tres fechas."),
  .concepto("Ventana de compra", paste0(.prosp_ventana$ciclos, " × ciclo de compra, entre ", .prosp_ventana$minimo,
                                        " y ", .prosp_ventana$maximo, " días. Sin ciclo, el máximo.")),
  .concepto("Por recuperar", "Días desde el último pedido mayores que la ventana de compra."),
  .concepto("Filtros del panel derecho", "Región, país, tipo de comprador, foco y asesor limitan a clientes y",
            "contactos. Los demás solo limitan a los clientes."))
.prosp_glosario <- list(
  .concepto("Contacto", "Primera interacción registrada con la empresa."),
  .concepto("Prospecto", "Cumple los criterios de volumen y margen."),
  .concepto("Lead", "Hay interés de ambas partes."),
  .concepto("Cliente nuevo", "Tiene pedidos vigentes en una sola fecha."),
  .concepto("Cliente activo", "Tiene pedidos vigentes en dos o más fechas y sigue dentro de su ventana de compra."),
  .concepto("Por recuperar", "Cliente que superó su ventana de compra sin un pedido nuevo."),
  .concepto("Región", "Ubicación del cliente, no el destino de la carga. Sale de su país y se puede corregir a mano."),
  .concepto("Descartado", "Se cerró a mano, con un motivo. Un pedido posterior lo devuelve a cliente."),
  .concepto("Pedido vigente", "Pedido en estado A del sistema central. No se espera la factura."),
  .concepto(paste0("Origen «", .prosp_carga$origen, "»"), paste0("Cliente que ya compraba al ",
    format(.prosp_carga$hasta, "%d/%m/%Y"), ". No cuenta en Conversión: no se sabe cuándo pasó por cada etapa.")),
  .concepto("Origen sin registrar", "Cliente posterior a esa fecha, hasta que se cree su contacto y se le vincule el",
            "código de cliente."))

# Etapas a las que se puede pasar a mano; cliente nunca aparece porque depende de los pedidos.
.prosp_destinos <- function(etapa, previa = NA_character_) {
  switch(etapa, CONTACTO = c("PROSPECTO", "LEAD", "DESCARTADO"), PROSPECTO = c("LEAD", "DESCARTADO"),
         LEAD = , A_RECUPERAR = "DESCARTADO", DESCARTADO = if (is.na(previa)) "CONTACTO" else previa, character())
}

# Países del catálogo con código ISO: el nombre es el del sistema central y el valor, su código de dos letras.
.prosp_paises <- function(catalogo) {
  validos <- which(catalogo$iso2 %in% substr(.conversion_iso, 1L, 2L) & !is.na(catalogo$PaiNom))
  paises <- stats::setNames(as.character(catalogo$iso2[validos]), toupper(trimws(catalogo$PaiNom[validos])))
  paises[!duplicated(names(paises))]
}

.prosp_region <- function(iso2) {
  regiones <- utils::stack(.prosp_regiones)
  as.character(regiones$ind)[match(iso2, regiones$values)]
}

.prosp_dia <- function(x) as.Date(x, tz = "America/Bogota")

# Días que puede pasar un cliente sin comprar, según su ciclo; sin ciclo, el máximo.
.prosp_ventana_dias <- function(ciclo) {
  dias <- pmin(pmax(ceiling(.prosp_ventana$ciclos * ciclo), .prosp_ventana$minimo), .prosp_ventana$maximo)
  replace(dias, is.na(dias), .prosp_ventana$maximo)
}

# Resume los pedidos vigentes de cada cliente y calcula su etapa hasta la fecha de corte.
.prosp_compras <- function(pedidos, corte) {
  validos <- which(pedidos$estado_original == "A" & !is.na(pedidos$PerCod) & pedidos$fecha_creacion <= corte)
  p <- pedidos[validos, , drop = FALSE]
  filas <- if (length(validos)) lapply(split(p, p$PerCod), function(x) {
    fechas <- sort(unique(x$fecha_creacion))
    ultimo <- max(fechas)
    ciclo <- if (length(fechas) > 2L) stats::median(as.numeric(diff(fechas))) else NA_real_
    ventana <- .prosp_ventana_dias(ciclo)
    vencida <- as.numeric(corte - ultimo) > ventana
    recientes <- x$fecha_creacion > corte - 365
    data.frame(PerCod = x$PerCod[1L], primer = min(fechas), ultimo = ultimo, ciclo = ciclo, ventana = ventana,
               pedidos = nrow(x), sacos_historicos = sum(x$sacos, na.rm = TRUE), pedidos_anio = sum(recientes),
               sacos_anio = sum(x$sacos[recientes], na.rm = TRUE),
               etapa_cliente = if (vencida) "A_RECUPERAR" else if (length(fechas) == 1L) "CLIENTE_NUEVO" else
                 "CLIENTE_ACTIVO",
               ingreso = if (vencida) ultimo + ventana + 1 else if (length(fechas) == 1L) ultimo else fechas[2L])
  })
  vacia <- data.frame(PerCod = character(), primer = as.Date(character()), ultimo = as.Date(character()),
                      ciclo = numeric(), ventana = numeric(), pedidos = integer(), sacos_historicos = numeric(),
                      pedidos_anio = integer(), sacos_anio = numeric(), etapa_cliente = character(),
                      ingreso = as.Date(character()))
  do.call(rbind, c(list(vacia), unname(filas)))
}

.prosp_vigente <- function(x) unname(ifelse(x %in% names(.prosp_equivalencias), .prosp_equivalencias[x], x))

# Filtros globales que describen a la entidad y la columna de la base con la que se comparan.
.prosp_filtros <- c(responsable = "asesor", region = "region", pais = "ubicacion", comprador = "comprador",
                    foco = "foco")
.prosp_filtrar <- function(base, filtros) {
  for (campo in names(.prosp_filtros)) {
    valores <- filtros[[.prosp_filtros[[campo]]]]
    if (length(valores)) base <- base[base[[campo]] %in% valores, , drop = FALSE]
  }
  base
}

# Una fila por entidad: los registros de prospección y los clientes con pedidos que nunca se registraron.
.prosp_base <- function(tablas, operacional, corte, hoy = .HoyProductos()) {
  d <- .gestion_filas(tablas, "empresas")
  compras <- .prosp_compras(operacional$pedidos, corte)
  clientes <- operacional$clientes %||% data.frame(PerCod = character())
  faltan <- setdiff(compras$PerCod, d$PerCod)
  d$registrada <- rep(TRUE, nrow(d))
  nuevas <- d[rep(NA_integer_, length(faltan)), , drop = FALSE]
  nuevas$empresa_id <- if (length(faltan)) paste0("cliente-", faltan) else character()
  nuevas$PerCod <- faltan
  nuevas$responsable <- rep(.asesor_provisional, length(faltan))
  nuevas$registrada <- rep(FALSE, length(faltan))
  d <- rbind(d, nuevas)
  rownames(d) <- NULL
  # El nombre oficial del cliente reemplaza al que se escribió en el registro.
  i <- match(d$PerCod, clientes$PerCod)
  nombre <- .prod_texto(clientes, "PerRazSoc")[i]
  d$empresa <- ifelse(is.na(nombre), ifelse(is.na(d$empresa), d$PerCod, d$empresa), nombre)
  pais <- .prod_texto(clientes, "pais")[i]
  propio <- !is.na(d$pais)
  d$pais <- ifelse(propio, d$pais, pais)
  # Con el país del sistema central, su código ISO tiene prioridad sobre el que se busca por nombre.
  d$iso2 <- unname(.prosp_paises(operacional$paises_syscafe)[toupper(trimws(d$pais))])
  oficial <- .prod_texto(clientes, "iso2")[i]
  oficial[propio | !oficial %in% substr(.conversion_iso, 1L, 2L)] <- NA
  d$iso2 <- ifelse(is.na(oficial), d$iso2, oficial)
  d$comprador <- .prosp_vigente(d$comprador)
  segmento <- .gestion_filas(tablas, "empresa_segmento")
  segmento <- segmento[match(d$empresa_id, segmento$empresa_id), , drop = FALSE]
  d$foco <- .prosp_vigente(segmento$foco)
  d$region <- ifelse(is.na(segmento$region), .prosp_region(d$iso2), .prosp_vigente(segmento$region))
  # Último cambio de etapa y última gestión de cada registro.
  eventos <- .gestion_filas(tablas, "empresa_eventos")
  eventos <- eventos[order(eventos$fecha), , drop = FALSE]
  ultimo <- function(filas) {
    x <- eventos[filas, , drop = FALSE]
    x <- x[!duplicated(x$empresa_id, fromLast = TRUE), , drop = FALSE]
    x[match(d$empresa_id, x$empresa_id), , drop = FALSE]
  }
  cambio <- ultimo(eventos$tipo != "GESTION")
  d$ingreso <- .prosp_dia(cambio$fecha)
  d$previa <- cambio$desde
  d$motivo <- cambio$motivo
  d$detalle <- cambio$detalle
  gestion <- .prosp_dia(ultimo(rep(TRUE, nrow(eventos)))$fecha)
  # La etapa de cliente sale de los pedidos y solo un descarte sin pedidos posteriores la reemplaza.
  c <- compras[match(d$PerCod, compras$PerCod), , drop = FALSE]
  cliente <- !is.na(c$ultimo) & !(d$etapa %in% "DESCARTADO" & !(c$ultimo > d$ingreso))
  d$etapa[cliente] <- c$etapa_cliente[cliente]
  d$ingreso[cliente] <- c$ingreso[cliente]
  d$dias <- as.integer(hoy - pmax(gestion, d$ingreso, na.rm = TRUE))
  d$dias_etapa <- as.integer(hoy - d$ingreso)
  d$ingreso_registro <- .prosp_dia(d$creada)
  # Quien se registró después de comprar tampoco tiene un origen conocido.
  d$origen[which(c$primer <= .prosp_carga$hasta & (is.na(d$origen) | c$primer < d$ingreso_registro))] <-
    .prosp_carga$origen
  cbind(d, c[setdiff(names(c), c("PerCod", "etapa_cliente", "ingreso"))])
}

# Recorrido de cada registro: fecha de entrada a cada etapa y resultado actual.
.prosp_recorrido <- function(base, eventos) {
  d <- base[base$registrada, , drop = FALSE]
  eventos <- eventos[order(eventos$fecha), , drop = FALSE]
  for (etapa in .prosp_previas) {
    x <- eventos[eventos$hacia %in% etapa, , drop = FALSE]
    d[[etapa]] <- .prosp_dia(x$fecha[match(d$empresa_id, x$empresa_id)])
  }
  # Quien ya compraba antes del registro no es una conversión.
  d$CLIENTE <- replace(d$primer, which(d$primer < d$ingreso_registro), NA)
  d <- d[is.na(d$primer) | !is.na(d$CLIENTE), , drop = FALSE]
  d$resultado <- ifelse(!is.na(d$CLIENTE), "Cliente", ifelse(d$etapa == "DESCARTADO", "Descartada", "En proceso"))
  d
}

# Operaciones sobre las tablas ----
# Reciben y devuelven las tablas, para que la simulación use las mismas reglas que los datos reales.

.prosp_evento <- function(t, id, tipo, usuario, desde = NA_character_, hacia = NA_character_, motivo = NA_character_,
                          detalle = NA_character_) {
  t$empresa_eventos <- rbind(t$empresa_eventos, data.frame(
    evento_id = basename(tempfile("evento-")), empresa_id = id, fecha = Sys.time(), tipo = tipo, desde = desde,
    hacia = hacia, motivo = .gestion_texto(motivo), detalle = .gestion_texto(detalle), usuario = usuario))
  t
}

# Entidad vigente; si es un cliente sin registro, lo crea para poder guardarle historia.
.prosp_tomar <- function(t, operacional, corte, id, etapa = NULL) {
  base <- .prosp_base(t, operacional, corte)
  fila <- base[which(base$empresa_id == id), , drop = FALSE]
  if (nrow(fila) != 1L || (!is.null(etapa) && !identical(fila$etapa, etapa))) {
    stop("El registro cambió de etapa desde que lo abrió. Vuelva a consultarlo.", call. = FALSE)
  }
  if (!fila$registrada) {
    ahora <- Sys.time()
    fila$creada <- ahora
    fila$actualizada <- ahora
    t$empresas <- rbind(t$empresas, fila[names(t$empresas)])
  }
  list(tablas = t, fila = fila)
}

.prosp_opcion <- function(valor, opciones) {
  if (is.na(.gestion_texto(valor))) NA_character_ else .gestion_dominio(valor, opciones)
}

# Todo país guardado debe tener código ISO, porque de él salen el mapa y la región.
.prosp_pais <- function(pais, operacional) {
  pais <- toupper(.gestion_campo(pais, "país"))
  if (!pais %in% names(.prosp_paises(operacional$paises_syscafe))) {
    stop("El país no tiene código ISO en el catálogo del sistema central.", call. = FALSE)
  }
  pais
}

# Crea un contacto o edita la identificación de un registro que aún no es cliente. Al editar, la persona de contacto
# se cambia en Directorio; el país y el tipo, en Segmentación, y el volumen y el margen, en Potencial.
.prosp_guardar <- function(t, operacional, campos, id, esperado, usuario) {
  cliente <- function(valor, etiqueta) {
    valor <- .gestion_texto(valor)
    if (!is.na(valor) && !valor %in% operacional$clientes$PerCod) stop(etiqueta, " no existe.", call. = FALSE)
    valor
  }
  nuevo <- is.null(id)
  if (!nuevo) {
    actual <- t$empresas[which(t$empresas$empresa_id == id), , drop = FALSE]
    if (nrow(actual) != 1L || !identical(actual$actualizada, esperado)) {
      stop("El registro cambió desde que abrió el formulario. Vuelva a consultarlo.", call. = FALSE)
    }
  }
  empresa <- .gestion_campo(campos$empresa, "empresa")
  otras <- t$empresas[!t$empresas$empresa_id %in% id, , drop = FALSE]
  if (toupper(empresa) %in% toupper(trimws(otras$empresa))) stop("Esa empresa ya está registrada.", call. = FALSE)
  percod <- if (nuevo) NA_character_ else cliente(campos$PerCod, "El cliente del sistema central")
  if (!is.na(percod) && percod %in% otras$PerCod) stop("Ese cliente ya está vinculado a otro registro.", call. = FALSE)
  ahora <- Sys.time()
  fila <- if (nuevo) data.frame(empresa_id = basename(tempfile("empresa-")),
    comprador = .prosp_opcion(campos$comprador, .prosp_compradores), pais = .prosp_pais(campos$pais, operacional),
    contacto = .gestion_campo(campos$contacto, "persona de contacto"), correo = .prosp_correo(campos$correo),
    telefono = .gestion_texto(campos$telefono), sacos = .gestion_numero(campos$sacos, "volumen potencial", TRUE),
    margen = .gestion_numero(campos$margen, "margen esperado", TRUE), etapa = "CONTACTO", creada = ahora) else actual
  fila$PerCod <- percod
  fila$empresa <- empresa
  fila$origen <- .gestion_dominio(campos$origen, .prosp_origenes)
  fila$referido <- cliente(campos$referido, "El cliente de referencia")
  fila$responsable <- .asesor_asignado(t, usuario, campos$responsable %||% "")
  fila$actualizada <- ahora
  t$empresas <- .gestion_upsert(t$empresas, fila[names(t$empresas)], "empresa_id")
  if (nuevo) t <- .prosp_evento(t, fila$empresa_id, "REGISTRO", usuario, hacia = "CONTACTO", motivo = campos$origen)
  t
}

.prosp_correo <- function(valor) {
  correo <- .gestion_texto(valor)
  if (!is.na(correo) && !.asesor_correo_valido(correo)) stop("Escriba un correo válido.", call. = FALSE)
  correo
}

.prosp_criterios <- function(fila) {
  .gestion_campo(fila$comprador, "tipo de comprador")
  .gestion_campo(fila$sacos, "volumen potencial")
  .gestion_campo(fila$margen, "margen esperado")
}

# Cambia de etapa con su evidencia: criterios para prospecto, interés para lead y motivo para descartar o reactivar.
.prosp_mover <- function(t, operacional, corte, id, desde, hacia, campos, usuario) {
  tomada <- .prosp_tomar(t, operacional, corte, id, desde)
  t <- tomada$tablas
  .gestion_dominio(hacia, .prosp_destinos(desde, tomada$fila$previa))
  i <- match(id, t$empresas$empresa_id)
  motivo <- NA_character_
  detalle <- campos$detalle
  if (hacia == "DESCARTADO") {
    motivo <- .gestion_dominio(.gestion_campo(campos$motivo, "motivo del descarte"), .prosp_motivos)
    if (motivo == "Otro") .gestion_campo(detalle, "detalle del descarte")
  } else if (desde == "DESCARTADO") {
    .gestion_campo(detalle, "razón de la reactivación")
  } else {
    if (hacia == "LEAD") .gestion_campo(detalle, "interés y plan comercial")
    t$empresas$comprador[i] <- .gestion_texto(campos$comprador)
    t$empresas$sacos[i] <- .gestion_numero(campos$sacos, "volumen potencial", TRUE)
    t$empresas$margen[i] <- .gestion_numero(campos$margen, "margen esperado", TRUE)
    if (hacia == "PROSPECTO") .prosp_criterios(t$empresas[i, , drop = FALSE])
  }
  t$empresas$etapa[i] <- hacia
  t$empresas$actualizada[i] <- Sys.time()
  .prosp_evento(t, id, "ETAPA", usuario, desde, hacia, motivo, detalle)
}

.prosp_gestionar <- function(t, operacional, corte, id, etapa, campos, usuario) {
  tomada <- .prosp_tomar(t, operacional, corte, id, etapa)
  t <- .prosp_evento(tomada$tablas, id, "GESTION", usuario, motivo = .gestion_dominio(campos$medio, .prosp_medios),
                     detalle = .gestion_campo(campos$detalle, "resultado de la gestión"))
  .prosp_vincular(t, tomada$fila, utils::tail(t$empresa_eventos$evento_id, 1L), campos$persona)
}

# Deja una gestión o un recordatorio a nombre de una persona de la entidad; sin persona, queda solo en la entidad.
.prosp_vincular <- function(t, fila, registro, persona) {
  persona <- .prosp_opcion(persona, .prosp_directorio(t, fila$empresa_id, fila$PerCod)$contacto_id)
  if (is.na(persona)) return(t)
  t$empresa_persona_gestion <- rbind(.gestion_filas(t, "empresa_persona_gestion"), data.frame(
    registro_id = registro, empresa_id = fila$empresa_id, persona_id = persona))
  t
}

# Recordatorios ----

# Programa un recordatorio como una tarea, para que también quede en Notas y tareas.
.prosp_recordar <- function(t, operacional, corte, id, campos, usuario, tarea = basename(tempfile("tarea-"))) {
  tomada <- .prosp_tomar(t, operacional, corte, id)
  t <- tomada$tablas
  ahora <- Sys.time()
  canal <- .gestion_dominio(.gestion_campo(campos$canal, "canal"), .prosp_canales)
  fecha <- as.POSIXct(campos$fecha %||% NA)
  if (length(fecha) != 1L || is.na(fecha) || fecha <= ahora) stop("Elija una fecha y hora futura.", call. = FALSE)
  tarea <- data.frame(tarea_id = tarea, PerCod = tomada$fila$PerCod)
  sumar <- function(tabla, ...) t[[tabla]] <<- rbind(.gestion_filas(t, tabla), data.frame(...))
  sumar("tareas", tarea, tipo = "SEGUIMIENTO", asunto = paste(canal, "·", tomada$fila$empresa),
        resultado = .gestion_campo(campos$mensaje, "mensaje"), fecha = .prosp_dia(ahora),
        seguimiento = .prosp_dia(fecha), estado = "PENDIENTE", oportunidad_id = NA_character_,
        muestra_id = NA_character_, responsable = .asesor_asignado(t, usuario, campos$asesor %||% ""),
        actualizada = ahora)
  sumar("tarea_creacion", tarea["tarea_id"], autor = usuario, fecha = ahora)
  sumar("tarea_prioridad", tarea, prioridad = "MEDIA")
  sumar("empresa_recordatorios", tarea["tarea_id"], empresa_id = id, canal = canal,
        hora = format(fecha, "%H:%M", tz = "America/Bogota"))
  .prosp_vincular(t, tomada$fila, tarea$tarea_id, campos$persona)
}

# Recordatorios de una entidad. Todo sale de su tarea, salvo el canal y la hora: lo que cambie en el tablero se ve aquí.
.prosp_recordatorios <- function(tablas, id) {
  d <- .gestion_filas(tablas, "empresa_recordatorios")
  d <- d[d$empresa_id %in% id, , drop = FALSE]
  tareas <- .gestion_filas(tablas, "tareas")
  tareas <- tareas[match(d$tarea_id, tareas$tarea_id), , drop = FALSE]
  archivo <- .gestion_filas(tablas, "tarea_archivo")
  d <- cbind(d[c("tarea_id", "canal")], tareas[c("resultado", "responsable", "estado", "actualizada")],
             fecha = as.POSIXct(paste(tareas$seguimiento, d$hora), tz = "America/Bogota", format = "%Y-%m-%d %H:%M"))
  d$estado[d$estado == "PENDIENTE" & d$tarea_id %in% archivo$tarea_id] <- "ARCHIVADO"
  d[order(d$estado != "PENDIENTE", d$fecha), , drop = FALSE]
}

.prosp_cumplir <- function(t, id, tarea) {
  d <- .prosp_recordatorios(t, id)
  if (!tarea %in% d$tarea_id[d$estado == "PENDIENTE"]) {
    stop("El recordatorio ya no está pendiente. Vuelva a consultarlo.", call. = FALSE)
  }
  i <- match(tarea, t$tareas$tarea_id)
  t$tareas$estado[i] <- "REALIZADA"
  t$tareas$actualizada[i] <- Sys.time()
  t
}

# Segmentación ----

.prosp_segmento <- function(tablas, id) {
  segmento <- .gestion_filas(tablas, "empresa_segmento")
  empresas <- .gestion_filas(tablas, "empresas")
  c(as.list(empresas[match(id, empresas$empresa_id), c("pais", "comprador")]),
    as.list(segmento[match(id, segmento$empresa_id), c("foco", "region")]))
}

# Guarda país, tipo, foco y región. La región queda vacía cuando es la que le corresponde al país.
.prosp_segmentar <- function(t, operacional, corte, id, campos, esperado) {
  tomada <- .prosp_tomar(t, operacional, corte, id)
  if (!identical(.prosp_segmento(t, id), esperado)) {
    stop("La segmentación cambió desde que abrió el formulario. Vuelva a consultarla.", call. = FALSE)
  }
  t <- tomada$tablas
  pais <- .prosp_pais(campos$pais, operacional)
  region <- .prosp_opcion(campos$region, names(.prosp_regiones))
  if (region %in% .prosp_region(.prosp_paises(operacional$paises_syscafe)[[pais]])) region <- NA_character_
  i <- match(id, t$empresas$empresa_id)
  t$empresas$pais[i] <- pais
  t$empresas$comprador[i] <- .prosp_opcion(campos$comprador, .prosp_compradores)
  if (tomada$fila$etapa %in% c("PROSPECTO", "LEAD")) .prosp_criterios(t$empresas[i, , drop = FALSE])
  fila <- data.frame(empresa_id = id, foco = .prosp_opcion(campos$foco, .prosp_focos), region = region)
  t$empresa_segmento <- .gestion_upsert(.gestion_filas(t, "empresa_segmento"), fila, "empresa_id")
  t
}

# Directorio y potencial ----

.prosp_separar <- function(valor) if (is.na(valor)) character() else strsplit(valor, "|", fixed = TRUE)[[1L]]

.prosp_perfil_campos <- c("idioma", "zona", "nivel", "nota")
.prosp_niveles <- c("Decisor", "Influenciador", "Usuario")
.prosp_idiomas <- c("Español", "Inglés", "Alemán", "Francés", "Italiano", "Portugués", "Japonés", "Coreano", "Chino",
                    "Árabe")
.prosp_zonas <- grep("^(Africa|America|Asia|Atlantic|Australia|Europe|Indian|Pacific)/", OlsonNames(),
                     value = TRUE)

# Zona horaria de cada país con una sola hora oficial. Estados Unidos y otros con varias quedan por elegir.
.prosp_zonas_pais <- local({
  archivo <- "/usr/share/zoneinfo/zone.tab"
  lineas <- if (file.exists(archivo)) grep("^#", readLines(archivo, encoding = "UTF-8"), value = TRUE, invert = TRUE)
  partes <- strsplit(as.character(lineas), "\t", fixed = TRUE)
  zonas <- vapply(partes, `[`, character(1), 3L)
  hora <- function(zona) {
    paste(format(as.POSIXct(c("2026-01-15", "2026-07-15"), tz = "UTC"), "%z", tz = zona), collapse = "")
  }
  zonas <- split(zonas, vapply(partes, `[`, character(1), 1L))
  unlist(lapply(zonas, function(x) if (length(unique(vapply(x, hora, character(1)))) == 1L) x[1L]))
})

# Horario laboral supuesto: lunes a viernes de 8:00 a 17:00 en la hora local de la persona.
.prosp_en_horario <- function(zona, ahora = Sys.time()) {
  vapply(zona, function(x) {
    if (is.na(x)) return(NA)
    local <- as.POSIXlt(ahora, tz = x)
    local$wday %in% 1:5 && local$hour %in% 8:16
  }, logical(1), USE.NAMES = FALSE)
}

# Persona del directorio. La que tiene el código de la entidad es el contacto principal: su nombre y sus datos están en
# el registro, y su cargo y sus redes, en la tabla de personas.
.prosp_persona_leer <- function(tablas, id, codigo) {
  d <- .gestion_filas(tablas, "empresa_personas")
  d <- d[d$persona_id %in% codigo, , drop = FALSE]
  perfil <- .gestion_filas(tablas, "empresa_persona_perfil")
  perfil <- as.list(perfil[match(codigo, perfil$persona_id), .prosp_perfil_campos])
  if (codigo != id) return(c(as.list(d), perfil))
  empresas <- .gestion_filas(tablas, "empresas")
  e <- empresas[match(id, empresas$empresa_id), , drop = FALSE]
  c(list(persona_id = id, empresa_id = id, nombre = e$contacto, cargo = d$cargo[1L], telefono = e$telefono,
         correo = e$correo, red = d$red[1L]), perfil)
}

# Personas de una entidad: el contacto principal, el directorio y los contactos creados en Consulta por cliente.
.prosp_directorio <- function(tablas, id, cliente = NA_character_) {
  empresas <- .gestion_filas(tablas, "empresas")
  principal <- empresas[empresas$empresa_id %in% id & !is.na(empresas$contacto), , drop = FALSE]
  personas <- .gestion_filas(tablas, "empresa_personas")
  extra <- personas[match(principal$empresa_id, personas$persona_id), , drop = FALSE]
  personas <- personas[personas$empresa_id %in% id & personas$persona_id != personas$empresa_id, , drop = FALSE]
  contactos <- .gestion_filas(tablas, "contactos")
  contactos <- contactos[!is.na(contactos$PerCod) & contactos$PerCod %in% cliente, , drop = FALSE]
  vacio <- function(d) rep(NA_character_, nrow(d))
  d <- rbind(
    data.frame(contacto_id = principal$empresa_id, nombre = principal$contacto,
               cargo = paste0(rep("Contacto principal", nrow(principal)),
                              ifelse(is.na(extra$cargo), "", paste(" ·", extra$cargo))),
               telefono = principal$telefono, correo = principal$correo, red = extra$red,
               preferencia_calidad = vacio(principal)),
    data.frame(contacto_id = personas$persona_id, personas[c("nombre", "cargo", "telefono", "correo", "red")],
               preferencia_calidad = vacio(personas)),
    data.frame(contacto_id = contactos$contacto_id, nombre = contactos$nombre, cargo = vacio(contactos),
               telefono = contactos$telefono, correo = contactos$correo, red = vacio(contactos),
               preferencia_calidad = contactos$preferencia_calidad))
  d$red <- gsub("|", ", ", d$red, fixed = TRUE)
  d
}

# Directorio con el perfil de cada persona, su hora local y su última gestión. Sin zona propia se usa la del país.
.prosp_personas <- function(tablas, id, cliente, iso2, ahora = Sys.time()) {
  d <- .prosp_directorio(tablas, id, cliente)
  perfil <- .gestion_filas(tablas, "empresa_persona_perfil")
  d <- cbind(d, perfil[match(d$contacto_id, perfil$persona_id), .prosp_perfil_campos], row.names = NULL)
  d$zona_pais <- is.na(d$zona)
  d$zona[d$zona_pais] <- unname(.prosp_zonas_pais[iso2])
  d$horario <- .prosp_en_horario(d$zona, ahora)
  gestiones <- .prosp_persona_gestiones(tablas, d$contacto_id)
  d$ultimo <- .prosp_dia(gestiones$fecha[match(d$contacto_id, gestiones$persona_id)])
  d$dias <- as.integer(.prosp_dia(ahora) - d$ultimo)
  d
}

# Gestiones hechas con esas personas, de la más reciente a la más antigua.
.prosp_persona_gestiones <- function(tablas, personas) {
  vinculo <- .gestion_filas(tablas, "empresa_persona_gestion")
  d <- .gestion_filas(tablas, "empresa_eventos")
  d$persona_id <- vinculo$persona_id[match(d$evento_id, vinculo$registro_id)]
  d <- d[d$persona_id %in% personas, , drop = FALSE]
  d[order(d$fecha, decreasing = TRUE), , drop = FALSE]
}

# Próximo recordatorio pendiente de una persona.
.prosp_persona_proximo <- function(tablas, id, persona) {
  vinculo <- .gestion_filas(tablas, "empresa_persona_gestion")
  d <- .prosp_recordatorios(tablas, id)
  d <- d[d$estado == "PENDIENTE" & d$tarea_id %in% vinculo$registro_id[vinculo$persona_id == persona], , drop = FALSE]
  utils::head(d, 1L)
}

# Crea, edita o, si no recibe campos, elimina una persona del directorio.
.prosp_persona <- function(t, operacional, corte, id, campos = NULL, esperada = NULL) {
  t <- .prosp_tomar(t, operacional, corte, id)$tablas
  personas <- .gestion_filas(t, "empresa_personas")
  codigo <- esperada$persona_id
  if (!is.null(esperada) && !identical(.prosp_persona_leer(t, id, codigo), esperada)) {
    stop("La persona cambió desde que abrió el formulario. Vuelva a consultarla.", call. = FALSE)
  }
  principal <- identical(codigo, id)
  if (is.null(campos)) {
    if (principal) stop("El contacto principal no se elimina: cambie sus datos.", call. = FALSE)
    # Sus gestiones y recordatorios siguen en la entidad.
    for (tabla in c("empresa_personas", "empresa_persona_perfil", "empresa_persona_gestion")) {
      d <- .gestion_filas(t, tabla)
      t[[tabla]] <- d[!d$persona_id %in% codigo, , drop = FALSE]
    }
    return(t)
  }
  nombre <- .gestion_campo(campos$nombre, "nombre")
  otras <- .prosp_directorio(t, id)
  otras <- otras$nombre[!otras$contacto_id %in% codigo]
  if (toupper(nombre) %in% toupper(trimws(otras))) stop("Esa persona ya está en el directorio.", call. = FALSE)
  redes <- unique(trimws(gsub("|", " ", as.character(campos$red), fixed = TRUE)))
  fila <- data.frame(persona_id = codigo %||% basename(tempfile("persona-")), empresa_id = id, nombre = nombre,
                     cargo = .gestion_texto(campos$cargo), telefono = .gestion_texto(campos$telefono),
                     correo = .prosp_correo(campos$correo),
                     red = .gestion_texto(paste(redes[!is.na(redes) & nzchar(redes)], collapse = "|")))
  t$empresa_personas <- .gestion_upsert(personas, fila, "persona_id")
  perfil <- data.frame(fila[c("persona_id", "empresa_id")], idioma = .gestion_texto(campos$idioma),
                       zona = .prosp_opcion(campos$zona, .prosp_zonas),
                       nivel = .prosp_opcion(campos$nivel, .prosp_niveles), nota = .gestion_texto(campos$nota))
  t$empresa_persona_perfil <- .gestion_upsert(.gestion_filas(t, "empresa_persona_perfil"), perfil, "persona_id")
  if (principal) {
    i <- match(id, t$empresas$empresa_id)
    t$empresas[i, c("contacto", "telefono", "correo")] <- fila[c("nombre", "telefono", "correo")]
  }
  t
}

# Volumen y margen de una entidad, que quedan en su registro porque también son criterios de etapa.
.prosp_potencial <- function(tablas, id) {
  empresas <- .gestion_filas(tablas, "empresas")
  as.list(empresas[match(id, empresas$empresa_id), c("sacos", "margen")])
}

.prosp_potencial_guardar <- function(t, operacional, corte, id, campos, esperado) {
  tomada <- .prosp_tomar(t, operacional, corte, id)
  if (!identical(.prosp_potencial(t, id), esperado)) {
    stop("El potencial cambió desde que abrió el formulario. Vuelva a consultarlo.", call. = FALSE)
  }
  t <- tomada$tablas
  i <- match(id, t$empresas$empresa_id)
  t$empresas$sacos[i] <- .gestion_numero(campos$sacos, "volumen potencial", TRUE)
  t$empresas$margen[i] <- .gestion_numero(campos$margen, "margen esperado", TRUE)
  if (tomada$fila$etapa %in% c("PROSPECTO", "LEAD")) .prosp_criterios(t$empresas[i, , drop = FALSE])
  t
}
