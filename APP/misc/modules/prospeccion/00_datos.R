# Prospección: etapas, reglas y operaciones ----

.prosp_compradores <- c("Importador", "Tostador", "Distribuidor", "Cadena")
.prosp_origenes <- c("Feria", "Referencia", "Visita", "Correo", "Redes sociales", "Otro canal")
# Origen de los clientes que ya compraban al iniciar el registro de prospección. No se puede elegir a mano.
.prosp_carga <- list(origen = "Carga inicial", hasta = as.Date("2026-12-31"))
.prosp_medios <- c("Llamada", "Correo", "Reunión", "Visita", "Feria", "Otro")
.prosp_motivos <- c("No cumple el volumen mínimo", "Margen no viable", "Sin interés comercial", "Sin respuesta",
  "Compra a otro proveedor", "Precio no competitivo", "Calidad o certificación no disponible",
  "Riesgo de pago o de crédito", "Dejó de comprar café diferenciado", "Datos inválidos o duplicados", "Otro")
.prosp_si_no <- c("Sí", "No")
.prosp_tipos_compra <- c("Verde", "Tostado", "Ambos")
.prosp_frecuencias <- c("Semanal", "Quincenal", "Mensual", "Trimestral", "Esporádica")
.prosp_certificaciones <- c("Orgánico", "Rainforest Alliance", "Fair Trade", "UTZ", "Ninguna")
.prosp_previas <- c("CONTACTO", "PROSPECTO", "LEAD")
.prosp_clientes <- c("CLIENTE_NUEVO", "CLIENTE_ACTIVO", "A_RECUPERAR")
# Días sin gestión desde los que una tarjeta se marca en amarillo y en rojo.
.prosp_alertas <- c(15L, 30L)
# Ventana de actividad, en días: ciclos de compra del cliente, con un mínimo y un máximo.
.prosp_ventana <- list(ciclos = 2, minimo = 90, maximo = 365)

.prosp_metodologia <- c(
  "Contacto: primera interacción. Prospecto: cumple los criterios de volumen y margen. Lead: interés de ambas partes.",
  paste("Cliente: cambia solo cuando el sistema central tiene un pedido vigente del código de cliente vinculado; no se",
        "espera la factura."),
  "Cliente nuevo: desde su primer pedido vigente (estado A). Con un pedido en otra fecha pasa a cliente activo.",
  paste0("Por recuperar: días sin pedidos por encima de ", .prosp_ventana$ciclos,
         " veces el ciclo del cliente, que es la mediana de días entre sus pedidos. La ventana va de ",
         .prosp_ventana$minimo, " a ", .prosp_ventana$maximo, " días; con menos de tres fechas de pedido se usa ",
         .prosp_ventana$maximo, "."),
  paste0("Origen «", .prosp_carga$origen, "»: clientes que ya compraban al ", format(.prosp_carga$hasta, "%d/%m/%Y"),
         ". No se sabe cuándo pasaron por las etapas anteriores, así que no cuentan en Conversión."),
  paste("Un cliente posterior a esa fecha sin contacto previo queda con origen sin registrar hasta crear su contacto y",
        "vincularle el código de cliente."),
  "Un pedido posterior devuelve al cliente a activo, aunque esté descartado, y conserva su antigüedad.",
  paste("Sin gestión: días desde el último registro o cambio de etapa. Alerta desde", .prosp_alertas[1L],
        "días y crítica desde", .prosp_alertas[2L], "."),
  "Los filtros del panel derecho solo limitan a los clientes; los registros sin código de cliente siempre se muestran.")

# Etapas a las que se puede pasar a mano; cliente nunca aparece porque depende de los pedidos.
.prosp_destinos <- function(etapa, previa = NA_character_) {
  switch(etapa, CONTACTO = c("PROSPECTO", "LEAD", "DESCARTADO"), PROSPECTO = c("LEAD", "DESCARTADO"),
         LEAD = , A_RECUPERAR = "DESCARTADO", DESCARTADO = if (is.na(previa)) "CONTACTO" else previa, character())
}

.prosp_dia <- function(x) as.Date(x, tz = "America/Bogota")

# Resume los pedidos vigentes de cada cliente y calcula su etapa hasta la fecha de corte.
.prosp_compras <- function(pedidos, corte) {
  validos <- which(pedidos$estado_original == "A" & !is.na(pedidos$PerCod) & pedidos$fecha_creacion <= corte)
  p <- pedidos[validos, , drop = FALSE]
  filas <- if (length(validos)) lapply(split(p, p$PerCod), function(x) {
    fechas <- sort(unique(x$fecha_creacion))
    ultimo <- max(fechas)
    ciclo <- if (length(fechas) > 2L) stats::median(as.numeric(diff(fechas))) else NA_real_
    ventana <- if (is.na(ciclo)) .prosp_ventana$maximo else
      min(max(ceiling(.prosp_ventana$ciclos * ciclo), .prosp_ventana$minimo), .prosp_ventana$maximo)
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
  d$pais <- ifelse(is.na(d$pais), pais, d$pais)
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

# Entradas, salidas y tiempo de cada etapa previa a cliente.
.prosp_tasas <- function(recorrido) {
  etapas <- c(.prosp_previas, "CLIENTE")
  filas <- lapply(seq_along(.prosp_previas), function(i) {
    d <- recorrido[!is.na(recorrido[[etapas[i]]]), , drop = FALSE]
    siguientes <- lapply(d[etapas[(i + 1L):length(etapas)]], as.numeric)
    avance <- do.call(pmin, c(siguientes, na.rm = TRUE)) - as.numeric(d[[etapas[i]]])
    avance <- replace(avance, which(avance < 0), NA)
    descartadas <- sum(d$resultado == "Descartada" & d$previa %in% etapas[i])
    avanzaron <- sum(!is.na(avance))
    data.frame(etapa = etapas[i], Etapa = .etapas_crm[[etapas[i]]], Ingresaron = nrow(d), Avanzaron = avanzaron,
               Descartadas = descartadas, Siguen = sum(d$etapa == etapas[i]),
               Avance = .presupuesto_razon(avanzaron, nrow(d)),
               Conversion = .presupuesto_razon(sum(d$resultado == "Cliente"), nrow(d)),
               Dias = if (avanzaron) stats::median(avance, na.rm = TRUE) else NA_real_)
  })
  do.call(rbind, filas)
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

# Crea un contacto o edita los datos de un registro que aún no es cliente.
.prosp_guardar <- function(t, operacional, campos, id, esperado, usuario) {
  opcion <- function(valor, opciones) if (is.na(.gestion_texto(valor))) NA_character_ else
    .gestion_dominio(valor, opciones)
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
  correo <- .gestion_texto(campos$correo)
  if (!is.na(correo) && !.asesor_correo_valido(correo)) stop("Escriba un correo válido.", call. = FALSE)
  otras <- t$empresas[!t$empresas$empresa_id %in% id, , drop = FALSE]
  if (toupper(empresa) %in% toupper(trimws(otras$empresa))) stop("Esa empresa ya está registrada.", call. = FALSE)
  percod <- if (nuevo) NA_character_ else cliente(campos$PerCod, "El cliente del sistema central")
  if (!is.na(percod) && percod %in% otras$PerCod) stop("Ese cliente ya está vinculado a otro registro.", call. = FALSE)
  ahora <- Sys.time()
  fila <- data.frame(empresa_id = if (nuevo) basename(tempfile("empresa-")) else id, PerCod = percod,
    empresa = empresa, comprador = opcion(campos$comprador, .prosp_compradores),
    pais = .gestion_campo(campos$pais, "país"), origen = .gestion_dominio(campos$origen, .prosp_origenes),
    contacto = .gestion_campo(campos$contacto, "persona de contacto"), correo = correo,
    telefono = .gestion_texto(campos$telefono),
    # Al editar, el volumen y el margen se cambian en Potencial.
    sacos = if (nuevo) .gestion_numero(campos$sacos, "volumen potencial", TRUE) else actual$sacos,
    margen = if (nuevo) .gestion_numero(campos$margen, "margen esperado", TRUE) else actual$margen,
    referido = cliente(campos$referido, "El cliente de referencia"),
    responsable = .asesor_asignado(t, usuario, campos$responsable %||% ""),
    etapa = if (nuevo) "CONTACTO" else actual$etapa, creada = if (nuevo) ahora else actual$creada, actualizada = ahora)
  if (!nuevo && actual$etapa != "CONTACTO") .prosp_criterios(fila)
  t$empresas <- .gestion_upsert(t$empresas, fila[names(t$empresas)], "empresa_id")
  if (nuevo) t <- .prosp_evento(t, fila$empresa_id, "REGISTRO", usuario, hacia = "CONTACTO", motivo = campos$origen)
  t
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
  t <- .prosp_tomar(t, operacional, corte, id, etapa)$tablas
  .prosp_evento(t, id, "GESTION", usuario, motivo = .gestion_dominio(campos$medio, .prosp_medios),
                detalle = .gestion_campo(campos$detalle, "resultado de la gestión"))
}

# Directorio y potencial ----

# Personas de una entidad: el contacto principal, el directorio y los contactos creados en Consulta por cliente.
.prosp_directorio <- function(tablas, id, cliente = NA_character_) {
  empresas <- .gestion_filas(tablas, "empresas")
  principal <- empresas[empresas$empresa_id %in% id & !is.na(empresas$contacto), , drop = FALSE]
  personas <- .gestion_filas(tablas, "empresa_personas")
  personas <- personas[personas$empresa_id %in% id, , drop = FALSE]
  contactos <- .gestion_filas(tablas, "contactos")
  contactos <- contactos[!is.na(contactos$PerCod) & contactos$PerCod %in% cliente, , drop = FALSE]
  vacio <- function(d) rep(NA_character_, nrow(d))
  rbind(
    data.frame(contacto_id = principal$empresa_id, nombre = principal$contacto,
               cargo = rep("Contacto principal", nrow(principal)), telefono = principal$telefono,
               correo = principal$correo, red = vacio(principal), preferencia_calidad = vacio(principal)),
    data.frame(contacto_id = personas$persona_id, personas[c("nombre", "cargo", "telefono", "correo", "red")],
               preferencia_calidad = vacio(personas)),
    data.frame(contacto_id = contactos$contacto_id, nombre = contactos$nombre, cargo = vacio(contactos),
               telefono = contactos$telefono, correo = contactos$correo, red = vacio(contactos),
               preferencia_calidad = contactos$preferencia_calidad))
}

# Crea, edita o, si no recibe campos, elimina una persona del directorio.
.prosp_persona <- function(t, operacional, corte, id, campos = NULL, esperada = NULL) {
  t <- .prosp_tomar(t, operacional, corte, id)$tablas
  personas <- .gestion_filas(t, "empresa_personas")
  actual <- personas$persona_id %in% esperada$persona_id
  if (!is.null(esperada) && !identical(as.list(personas[actual, , drop = FALSE]), esperada)) {
    stop("La persona cambió desde que abrió el formulario. Vuelva a consultarla.", call. = FALSE)
  }
  if (is.null(campos)) {
    t$empresa_personas <- personas[!actual, , drop = FALSE]
    return(t)
  }
  nombre <- .gestion_campo(campos$nombre, "nombre")
  correo <- .gestion_texto(campos$correo)
  if (!is.na(correo) && !.asesor_correo_valido(correo)) stop("Escriba un correo válido.", call. = FALSE)
  otras <- .prosp_directorio(t, id)
  otras <- otras$nombre[!otras$contacto_id %in% esperada$persona_id]
  if (toupper(nombre) %in% toupper(trimws(otras))) stop("Esa persona ya está en el directorio.", call. = FALSE)
  fila <- data.frame(persona_id = esperada$persona_id %||% basename(tempfile("persona-")), empresa_id = id,
                     nombre = nombre, cargo = .gestion_texto(campos$cargo), telefono = .gestion_texto(campos$telefono),
                     correo = correo, red = .gestion_texto(campos$red))
  t$empresa_personas <- .gestion_upsert(personas, fila, "persona_id")
  t
}

# Potencial de una entidad, con el volumen y el margen de su registro; vacío si no se ha diligenciado.
.prosp_potencial <- function(tablas, id) {
  d <- .gestion_filas(tablas, "empresa_potencial")
  empresas <- .gestion_filas(tablas, "empresas")
  c(as.list(d[match(id, d$empresa_id), names(d) != "empresa_id"]),
    as.list(empresas[match(id, empresas$empresa_id), c("sacos", "margen")]))
}

# Guarda el potencial completo; volumen y margen quedan en el registro porque también son criterios de etapa.
.prosp_potencial_guardar <- function(t, operacional, corte, id, campos, esperado) {
  tomada <- .prosp_tomar(t, operacional, corte, id)
  t <- tomada$tablas
  if (!identical(.prosp_potencial(t, id), esperado)) {
    stop("El potencial cambió desde que abrió el formulario. Vuelva a consultarlo.", call. = FALSE)
  }
  opcion <- function(valor, opciones) {
    if (is.na(.gestion_texto(valor))) NA_character_ else .gestion_dominio(valor, opciones)
  }
  detalle <- function(respuesta, valor, etiqueta) if (respuesta %in% "Sí") .gestion_campo(valor, etiqueta) else
    NA_character_
  varios <- function(valores) .gestion_texto(paste(unique(trimws(valores[nzchar(trimws(valores))])), collapse = "|"))
  if (!all(campos$certificaciones %in% .prosp_certificaciones)) stop("Seleccione un valor permitido.", call. = FALSE)
  if ("Ninguna" %in% campos$certificaciones && length(campos$certificaciones) > 1L) {
    stop("«Ninguna» no se combina con otras certificaciones.", call. = FALSE)
  }
  anios <- .gestion_numero(campos$anios, "años de operación")
  if (isTRUE(anios < 0)) stop("Valor inválido para años de operación.", call. = FALSE)
  alianza <- opcion(campos$alianza, .prosp_si_no)
  maquila <- opcion(campos$maquila, .prosp_si_no)
  fila <- data.frame(empresa_id = id, tostador = opcion(campos$tostador, .prosp_si_no), alianza = alianza,
    alianza_detalle = detalle(alianza, campos$alianza_detalle, "la tostadora aliada"), maquila = maquila,
    maquila_detalle = detalle(maquila, campos$maquila_detalle, "el detalle de la maquila"), anios = anios,
    tipo_compra = opcion(campos$tipo_compra, .prosp_tipos_compra),
    frecuencia = opcion(campos$frecuencia, .prosp_frecuencias), calidades = varios(campos$calidades),
    certificaciones = varios(campos$certificaciones), observaciones = .gestion_texto(campos$observaciones))
  i <- match(id, t$empresas$empresa_id)
  t$empresas$sacos[i] <- .gestion_numero(campos$sacos, "volumen potencial", TRUE)
  t$empresas$margen[i] <- .gestion_numero(campos$margen, "margen esperado", TRUE)
  if (tomada$fila$etapa %in% c("PROSPECTO", "LEAD")) .prosp_criterios(t$empresas[i, , drop = FALSE])
  t$empresa_potencial <- .gestion_upsert(.gestion_filas(t, "empresa_potencial"), fila, "empresa_id")
  t
}
