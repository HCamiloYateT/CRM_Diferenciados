# Contratos y operaciones comerciales ----

.gestion_estados <- list(oportunidad = c("ABIERTA", "NO_PROSPERO"),
                         muestra = c("SOLICITADA", "EN_PREPARACION", "ENVIADA", "PENDIENTE_RESPUESTA",
                                     "APROBADA", "RECHAZADA"),
                         tarea = c("PENDIENTE", "REALIZADA", "CANCELADA"))

.gestion_razones_descarte <- c("Cliente canceló la solicitud", "Precio no competitivo", "Perdido con la competencia",
  "Presupuesto insuficiente del cliente", "Cliente pospuso la decisión", "Cambio en las condiciones comerciales",
  "Producto o calidad no disponible en el momento requerido", "Volumen no viable operativamente",
  "Cliente cambió de proveedor habitual", "Falta de respuesta del cliente", "Error en el registro de la oportunidad",
  "Otra")

# Tabla base de oportunidades; varias columnas vienen de las sugerencias de venta cruzada ya aceptadas.
.gestion_contrato_oportunidad <- function() {
  prototipo <- data.frame(oportunidad_id = character(), PerCod = character(), tipo = character(),
                          dimension = character(), item = character(), antecedente = character(),
                          soporte = numeric(), confianza = numeric(), lift = numeric(), evidencia = integer(),
                          cestas_modelo = integer(), desde = as.Date(character()), hasta = as.Date(character()),
                          calculado = as.POSIXct(character()), lift_validacion = numeric(), q_valor = numeric(),
                          usuario = character(), aceptada_en = as.POSIXct(character()), responsable = character(),
                          estado = character())
  list(version = "v1", clave = "oportunidad_id", prototipo = prototipo)
}

# Contratos de las tablas de gestión: clave, tipos, campos requeridos y referencias.
.gestion_contratos <- function() {
  ref <- function(tabla, columna) list(tabla = tabla, columnas = columna)
  contrato <- function(id, clases, referencias = list(), requeridos = "PerCod") {
    list(version = "v1", clave = id, requeridos = requeridos, prototipo = clases, referencias = referencias)
  }
  ch <- character()
  fecha <- as.Date(ch)
  instante <- as.POSIXct(ch)
  list(
    asesores = contrato("usuario", data.frame(usuario = ch, nombre = ch, correo = ch, vigente = logical()),
                        requeridos = c("nombre", "correo", "vigente")),
    asesores_orden = contrato("usuario", data.frame(usuario = ch, orden = integer(), eliminado = logical()),
                              requeridos = "eliminado"),
    oportunidades = .gestion_contrato_oportunidad(),
    oportunidad_detalle = contrato("oportunidad_id",
      data.frame(oportunidad_id = ch, PerCod = ch, asunto = ch, producto = ch, sacos = numeric(),
                 embarque_estimado = fecha, pedido_id = ch, motivo = ch),
      list(ref("oportunidades", "oportunidad_id"))),
    # Sin uso: se conserva para poder leer las publicaciones que ya incluyen esta tabla.
    oportunidad_objetivo = contrato("oportunidad_id",
      data.frame(oportunidad_id = ch, PerCod = ch, margen_kg = numeric(), frecuencia_dias = numeric()),
      list(ref("oportunidades", "oportunidad_id"))),
    oportunidad_meta = contrato("oportunidad_id",
      data.frame(oportunidad_id = ch, PerCod = ch, cantidad = numeric(), unidad = ch, margen_usc_lb = numeric()),
      list(ref("oportunidades", "oportunidad_id"))),
    ofertas = contrato("oferta_id", data.frame(oferta_id = ch, oportunidad_id = ch, PerCod = ch,
      producto = ch, sacos = numeric(), valor = numeric(), unidad = ch, condiciones = ch, embarque_estimado = fecha,
      estado = ch, motivo = ch, fecha = fecha, responsable = ch), list(ref("oportunidades", "oportunidad_id"))),
    muestras = contrato("muestra_id", data.frame(muestra_id = ch, PerCod = ch, producto = ch, calidad = ch,
      fecha = fecha, estado = ch, pedido_id = ch, resultado = ch, responsable = ch, actualizada = instante)),
    tareas = contrato("tarea_id", data.frame(tarea_id = ch, PerCod = ch, tipo = ch, asunto = ch, resultado = ch,
      fecha = fecha, seguimiento = fecha, estado = ch, oportunidad_id = ch, muestra_id = ch, responsable = ch,
      actualizada = instante), list(ref("oportunidades", "oportunidad_id"), ref("muestras", "muestra_id")),
                      requeridos = "tipo"),
    tarea_creacion = contrato("tarea_id", data.frame(tarea_id = ch, autor = ch, fecha = instante),
                              list(ref("tareas", "tarea_id")), requeridos = c("autor", "fecha")),
    tarea_prioridad = contrato("tarea_id", data.frame(tarea_id = ch, PerCod = ch, prioridad = ch),
                               list(ref("tareas", "tarea_id")), requeridos = "prioridad"),
    tarea_etiquetas = contrato(c("tarea_id", "etiqueta"),
                               data.frame(tarea_id = ch, PerCod = ch, etiqueta = ch), list(ref("tareas", "tarea_id")),
                               requeridos = character()),
    tarea_actividades = contrato(c("tarea_id", "orden"),
      data.frame(tarea_id = ch, PerCod = ch, orden = integer(), actividad = ch, cumplida = logical()),
      list(ref("tareas", "tarea_id")), requeridos = character()),
    tarea_actividad_cumplimiento = contrato(c("tarea_id", "orden"),
      data.frame(tarea_id = ch, orden = integer(), fecha = instante),
      list(ref("tarea_actividades", c("tarea_id", "orden"))), requeridos = "fecha"),
    tarea_actividad_detalle = contrato(c("tarea_id", "orden"),
      data.frame(tarea_id = ch, orden = integer(), autor = ch, nota = ch),
      list(ref("tarea_actividades", c("tarea_id", "orden"))), requeridos = character()),
    tarea_archivo = contrato("tarea_id", data.frame(tarea_id = ch, estado = ch),
                             list(ref("tareas", "tarea_id")), requeridos = "estado"),
    tarea_comentarios = contrato("comentario_id",
      data.frame(comentario_id = ch, tarea_id = ch, autor = ch, fecha = instante, comentario = ch),
      list(ref("tareas", "tarea_id")), requeridos = c("tarea_id", "autor", "fecha", "comentario")),
    empresas = contrato("empresa_id",
      data.frame(empresa_id = ch, PerCod = ch, empresa = ch, comprador = ch, pais = ch, origen = ch, contacto = ch,
                 correo = ch, telefono = ch, sacos = numeric(), margen = numeric(), referido = ch, responsable = ch,
                 etapa = ch, creada = instante, actualizada = instante),
      requeridos = c("empresa", "responsable", "etapa", "creada")),
    empresa_eventos = contrato("evento_id",
      data.frame(evento_id = ch, empresa_id = ch, fecha = instante, tipo = ch, desde = ch, hacia = ch, motivo = ch,
                 detalle = ch, usuario = ch),
      list(ref("empresas", "empresa_id")), requeridos = c("empresa_id", "fecha", "tipo", "usuario")),
    # Las redes de una persona se guardan separadas por «|».
    empresa_personas = contrato("persona_id",
      data.frame(persona_id = ch, empresa_id = ch, nombre = ch, cargo = ch, telefono = ch, correo = ch, red = ch),
      list(ref("empresas", "empresa_id")), requeridos = c("empresa_id", "nombre")),
    # Va aparte de empresa_personas para no cambiar las columnas de una tabla ya publicada.
    empresa_persona_perfil = contrato("persona_id",
      data.frame(persona_id = ch, empresa_id = ch, idioma = ch, zona = ch, nivel = ch, nota = ch),
      list(ref("empresas", "empresa_id"), ref("empresa_personas", "persona_id")), requeridos = "empresa_id"),
    # Persona con la que se hizo una gestión (evento) o se programó un recordatorio (tarea).
    empresa_persona_gestion = contrato("registro_id",
      data.frame(registro_id = ch, empresa_id = ch, persona_id = ch),
      list(ref("empresas", "empresa_id")), requeridos = c("empresa_id", "persona_id")),
    # La región solo se guarda cuando se corrige a mano: si está vacía, sale del país.
    empresa_segmento = contrato("empresa_id", data.frame(empresa_id = ch, foco = ch, region = ch),
                                list(ref("empresas", "empresa_id")), requeridos = character()),
    # Un recordatorio es una tarea: aquí solo quedan su entidad, su canal y su hora.
    empresa_recordatorios = contrato("tarea_id", data.frame(tarea_id = ch, empresa_id = ch, canal = ch, hora = ch),
      list(ref("tareas", "tarea_id"), ref("empresas", "empresa_id")), requeridos = c("empresa_id", "canal", "hora")),
    # Sin uso hasta que se defina el perfil de los clientes de diferenciados: se conserva para leer lo publicado.
    empresa_potencial = contrato("empresa_id",
      data.frame(empresa_id = ch, tostador = ch, alianza = ch, alianza_detalle = ch, maquila = ch, maquila_detalle = ch,
                 anios = numeric(), tipo_compra = ch, frecuencia = ch, calidades = ch, certificaciones = ch,
                 observaciones = ch),
      list(ref("empresas", "empresa_id")), requeridos = character()),
    contactos = contrato("contacto_id", data.frame(contacto_id = ch, PerCod = ch, nombre = ch,
                                                   correo = ch, telefono = ch, preferencia_calidad = ch))
  )
}

.gestion_actualizar <- function(raiz, funcion, usuario, motivo, referencia) {
  .preloader(shiny::getDefaultReactiveDomain(), "guardar")
  almacen <- AbrirPersistenciaRDS(raiz, list(crm = .gestion_contratos()))
  ActualizarCorteRDS(almacen, "crm", funcion, usuario = usuario, motivo = motivo,
                     referencia = referencia, ampliar = TRUE)
}

.gestion_filas <- function(tablas, nombre) {
  tabla <- tablas[[nombre]]
  if (is.null(tabla)) .gestion_contratos()[[nombre]]$prototipo else tabla
}

# Une cada oportunidad con su detalle y su meta.
.gestion_oportunidades <- function(tablas) {
  oportunidades <- .gestion_filas(tablas, "oportunidades")
  campos <- c("oportunidad_id", "PerCod", "dimension", "item", "estado", "responsable", "aceptada_en")
  oportunidades <- oportunidades[campos]
  detalle <- .gestion_filas(tablas, "oportunidad_detalle")
  meta <- .gestion_filas(tablas, "oportunidad_meta")
  salida <- oportunidades
  for (tabla in list(detalle, meta)) {
    tabla$PerCod <- NULL
    salida <- merge(salida, tabla, by = "oportunidad_id", all.x = TRUE, sort = FALSE)
  }
  salida$creada <- as.Date(salida$aceptada_en, tz = "America/Bogota")
  salida$aceptada_en <- NULL
  salida$asunto <- ifelse(is.na(salida$asunto), salida$item, salida$asunto)
  salida
}

# Valores de una oportunidad para su formulario, con el nombre de la marca o nombre comercial.
.gestion_oportunidad <- function(tablas, id, operacional) {
  d <- .gestion_oportunidades(tablas)
  valores <- as.list(d[which(d$oportunidad_id == id), , drop = FALSE])
  valores$producto <- .oportunidad_elemento(valores, operacional)
  valores
}

# Estado del registro al abrir el formulario, para detectar ediciones simultáneas al guardar.
.gestion_esperado <- function(tablas, tabla, id) {
  filas <- function(nombre, llave = "oportunidad_id") {
    d <- .gestion_filas(tablas, nombre)
    d[which(d[[llave]] == id), , drop = FALSE]
  }
  list(fila = filas(tabla, .gestion_contratos()[[tabla]]$clave), detalle = filas("oportunidad_detalle"),
       meta = filas("oportunidad_meta"))
}

.gestion_texto <- function(valor) {
  if (length(valor) != 1L || is.na(valor) || !nzchar(trimws(valor))) return(NA_character_)
  trimws(valor)
}

.gestion_campo <- function(valor, etiqueta) {
  texto <- .gestion_texto(valor)
  if (is.na(texto)) stop("Complete ", etiqueta, ".", call. = FALSE)
  texto
}

.gestion_fecha <- function(valor, etiqueta, requerida = FALSE) {
  if (length(valor) != 1L || is.na(valor) || !nzchar(trimws(as.character(valor)))) {
    if (requerida) stop("Complete ", etiqueta, ".", call. = FALSE)
    return(as.Date(NA_character_))
  }
  fecha <- .dp_fecha(as.character(valor))
  if (is.na(fecha)) stop("Fecha inválida para ", etiqueta, ".", call. = FALSE)
  fecha
}

.gestion_numero <- function(valor, etiqueta, positivo = FALSE) {
  if (!length(valor) || is.na(valor)) return(NA_real_)
  if (!is.finite(valor) || (positivo && valor <= 0)) stop("Valor inválido para ", etiqueta, ".", call. = FALSE)
  as.numeric(valor)
}

.gestion_dominio <- function(valor, opciones) {
  if (length(valor) != 1L || !valor %in% opciones) stop("Seleccione un valor permitido.", call. = FALSE)
  valor
}

.gestion_vinculo <- function(tabla, clave, id, cliente) {
  if (is.na(id)) return(invisible(NULL))
  filas <- which(tabla[[clave]] == id & tabla$PerCod == cliente)
  if (length(filas) != 1L) stop("La referencia no pertenece a este cliente.", call. = FALSE)
  invisible(filas)
}

.gestion_upsert <- function(tabla, fila, clave) {
  indice <- match(fila[[clave]], tabla[[clave]])
  if (is.na(indice)) return(rbind(tabla, fila))
  tabla[indice, ] <- fila
  tabla
}

.crm_usuario_autenticado <- function(usuario) {
  is.character(usuario) && length(usuario) == 1L && !is.na(usuario) && nzchar(trimws(usuario))
}

.crm_usuario_rstudio <- function(direccion) {
  if (!interactive() || !direccion %in% c("127.0.0.1", "::1", "::ffff:127.0.0.1") ||
      !requireNamespace("rstudioapi", quietly = TRUE) || !rstudioapi::isAvailable()) return(NULL)
  modo <- tryCatch(rstudioapi::versionInfo()$mode, error = function(e) NULL)
  usuario <- unname(Sys.info()[["effective_user"]])
  if (!identical(modo, "server") || !.crm_usuario_autenticado(usuario) ||
      tolower(usuario) %in% c("root", "rstudio", "shiny", "rstudio-connect")) return(NULL)
  usuario
}

.crm_admins <- c("lmgranados", "hcyate")
# Cuentas de RStudio Server con un nombre distinto al usuario de Connect de la misma persona.
.crm_cuentas_rstudio <- c(htamara = "HCYATE")

# Identidad de la sesión. En desarrollo no hay usuario autenticado: solo la cuenta real del sistema de un
# administrador obtiene sus permisos; las demás quedan como sesión local, limitada a notas y tareas personales.
.crm_identidad_notas <- function(session) {
  if (.crm_usuario_autenticado(session$user)) {
    return(list(usuario = session$user, grupos = session$groups, local = FALSE))
  }
  desarrollo <- (interactive() && isTRUE(getOption("crm.desarrollo"))) ||
    !is.null(.crm_usuario_rstudio(session$request$REMOTE_ADDR %||% ""))
  cuenta <- Sys.info()[["effective_user"]]
  if (cuenta %in% names(.crm_cuentas_rstudio)) cuenta <- .crm_cuentas_rstudio[[cuenta]]
  if (desarrollo && .crm_es_admin(cuenta)) {
    return(list(usuario = toupper(cuenta), grupos = session$groups %||% "ANALÍTICA", local = FALSE))
  }
  if (desarrollo) return(list(usuario = "HCYATE", grupos = session$groups %||% "ANALÍTICA", local = TRUE))
  list(usuario = NULL, grupos = session$groups, local = FALSE)
}

.crm_es_admin <- function(usuario, grupos = character()) {
  .crm_usuario_autenticado(usuario) && (tolower(trimws(usuario)) %in% .crm_admins ||
    any(toupper(trimws(grupos)) %in% c("ANALITICA", "ANALÍTICA")))
}

.gestion_autorizada <- function(usuario, grupos = character()) {
  permitidos <- trimws(strsplit(Sys.getenv("CRM_GESTION_USUARIOS"), ",", fixed = TRUE)[[1L]])
  .crm_es_admin(usuario, grupos) || (.crm_usuario_autenticado(usuario) && usuario %in% permitidos)
}

# Avisa y devuelve TRUE cuando la cuenta de la sesión no puede registrar gestión.
.gestion_sin_permiso <- function(session, identidad) {
  if (!identidad$local && .gestion_autorizada(identidad$usuario, identidad$grupos)) return(FALSE)
  detalle <- if (identidad$local) {
    paste0("La cuenta de RStudio «", Sys.info()[["effective_user"]], "» no es administradora del CRM.")
  }
  racafeForms::racafeNotify(session, "La captura requiere una cuenta autorizada", detalle, type = "warning")
  TRUE
}

# Datos mínimos para medir una oportunidad contra los pedidos, con su volumen en sacos de 70 kg.
.oportunidad_validar <- function(campos, registro) {
  dimension <- .gestion_dominio(campos$dimension, .oportunidad_elementos)
  producto <- .gestion_campo(campos$producto, if (dimension == "marca") "marca" else "nombre comercial")
  unidad <- .gestion_dominio(campos$unidad, names(.oportunidad_unidades))
  cantidad <- .gestion_numero(campos$cantidad, "volumen esperado", TRUE)
  .gestion_campo(cantidad, "volumen esperado")
  limite <- .gestion_fecha(campos$embarque, "fecha límite", TRUE)
  if (limite < registro) {
    stop("La fecha límite no puede ser anterior al registro de la oportunidad.", call. = FALSE)
  }
  list(dimension = dimension, producto = producto, unidad = unidad, cantidad = cantidad, limite = limite,
       sacos = cantidad * .oportunidad_unidades[[unidad]] / 70)
}

# Valida permisos, cliente y vínculos antes de guardar un registro de gestión.
.gestion_guardar <- function(raiz, tipo, campos, origen, usuario, clientes, pedidos, esperado = NULL,
                             grupos = character(), sesion_local = FALSE) {
  nota <- tipo == "tarea" && identical(campos$tipo, "NOTA")
  cliente <- .gestion_texto(campos$PerCod)
  sin_cliente <- tipo == "tarea" && (nota || identical(campos$tipo, "SEGUIMIENTO"))
  personal <- sin_cliente && is.na(cliente)
  autorizada <- !sesion_local && .gestion_autorizada(usuario, grupos)
  if (!autorizada && !(personal && .crm_usuario_autenticado(usuario))) {
    stop("La cuenta no tiene permiso para registrar gestión.", call. = FALSE)
  }
  if ((!sin_cliente || !is.na(cliente)) && !cliente %in% clientes$PerCod) {
    stop("Elija un código de cliente del corte operacional.", call. = FALSE)
  }
  id <- if (is.null(origen)) basename(tempfile(paste0(tipo, "-"))) else origen
  estado <- if (tipo != "contacto") .gestion_dominio(campos$estado, .gestion_estados[[tipo]])
  pedido <- .gestion_texto(campos$pedido_id)
  if (!is.na(pedido)) .gestion_vinculo(pedidos, "pedido_id", pedido, cliente)
  # El estado de una oportunidad sale de los pedidos: solo el descarte se decide y se justifica a mano.
  abierta <- tipo == "oportunidad" && estado == "ABIERTA"
  motivo <- if (!abierta) .gestion_campo(campos$motivo, "motivo del registro") else
    if (is.null(origen)) "Registro de la oportunidad" else "Edición de la oportunidad"
  .gestion_actualizar(raiz, function(t) {
    ahora <- Sys.time()
    tabla <- switch(tipo, oportunidad = "oportunidades", muestra = "muestras",
                    tarea = "tareas", contacto = "contactos")
    llave <- .gestion_contratos()[[tabla]]$clave
    if (!is.null(origen)) {
      actual <- t[[tabla]][which(t[[tabla]][[llave]] == id), , drop = FALSE]
      if (nrow(actual) != 1L || !identical(actual$PerCod, cliente)) {
        stop("La referencia no pertenece a este cliente.", call. = FALSE)
      }
      if (!autorizada && (!identical(actual$tipo, campos$tipo) ||
                          !toupper(actual$responsable) %in% toupper(usuario))) {
        stop("Solo puede editar sus propias notas y tareas personales.", call. = FALSE)
      }
      detalle <- t$oportunidad_detalle[t$oportunidad_detalle$oportunidad_id == id, , drop = FALSE]
      meta <- t$oportunidad_meta[t$oportunidad_meta$oportunidad_id == id, , drop = FALSE]
      if (!identical(actual, esperado$fila) || (tipo == "oportunidad" &&
          (!identical(detalle, esperado$detalle) || !identical(meta, esperado$meta)))) {
        stop("El registro cambió desde que abrió el formulario. Vuelva a consultarlo.", call. = FALSE)
      }
    }
    if (tipo == "tarea" && identical(campos$tipo, "SEGUIMIENTO") && estado == "REALIZADA" &&
        (is.null(origen) || actual$estado != "REALIZADA") && (sesion_local || !.crm_es_admin(usuario, grupos))) {
      stop("Solo un administrador puede marcar la tarea como cumplida.", call. = FALSE)
    }
    opp <- .gestion_texto(campos$oportunidad_id)
    muestra <- .gestion_texto(campos$muestra_id)
    .gestion_vinculo(t$oportunidades, "oportunidad_id", opp, cliente)
    .gestion_vinculo(t$muestras, "muestra_id", muestra, cliente)
    if (tipo == "oportunidad") {
      fila <- if (is.null(origen)) t[[tabla]][NA_integer_, , drop = FALSE] else actual
      fila$oportunidad_id <- id
      fila$PerCod <- cliente
      fila$estado <- estado
      if (is.null(origen)) {
        fila$usuario <- usuario
        fila$responsable <- usuario
        fila$aceptada_en <- ahora
      }
      # Un registro antiguo incompleto no se puede medir, pero sí descartar con los datos que tenga.
      meta <- if (abierta) .oportunidad_validar(campos, as.Date(fila$aceptada_en, tz = "America/Bogota")) else
        list(dimension = fila$dimension, producto = .gestion_texto(campos$producto), unidad = campos$unidad,
             cantidad = campos$cantidad, limite = campos$embarque, sacos = campos$sacos)
      fila$dimension <- meta$dimension
      # El asunto repite la marca o nombre comercial: la tabla lo conserva para los registros anteriores.
      nueva <- data.frame(oportunidad_id = id, PerCod = cliente, asunto = meta$producto, producto = meta$producto,
        sacos = meta$sacos, embarque_estimado = meta$limite, pedido_id = pedido, motivo = motivo)
      t$oportunidad_detalle <- .gestion_upsert(t$oportunidad_detalle, nueva, "oportunidad_id")
      meta <- data.frame(oportunidad_id = id, PerCod = cliente, cantidad = meta$cantidad, unidad = meta$unidad,
                         margen_usc_lb = .gestion_numero(campos$margen_usc_lb, "margen esperado", TRUE))
      t$oportunidad_meta <- .gestion_upsert(t$oportunidad_meta, meta, "oportunidad_id")
    } else if (tipo == "muestra") {
      fila <- data.frame(muestra_id = id, PerCod = cliente,
        producto = .gestion_campo(campos$producto, "marca o nombre comercial"),
        calidad = .gestion_texto(campos$calidad), fecha = .gestion_fecha(campos$fecha, "fecha de solicitud", TRUE),
        estado = estado, pedido_id = pedido, resultado = .gestion_texto(campos$resultado),
        responsable = if (is.null(origen)) usuario else actual$responsable, actualizada = ahora)
    } else if (tipo == "tarea") {
      responsable <- if (is.null(origen)) .asesor_asignado(t, usuario, campos$responsable) else actual$responsable
      fila <- data.frame(tarea_id = id, PerCod = cliente,
        tipo = .gestion_dominio(campos$tipo, c("LLAMADA", "REUNION", "COMPROMISO", "SEGUIMIENTO", "NOTA")),
        asunto = .gestion_campo(campos$asunto, "asunto"), resultado = .gestion_texto(campos$resultado),
        fecha = .gestion_fecha(campos$fecha, "fecha de actividad", TRUE),
        seguimiento = .gestion_fecha(campos$seguimiento, "fecha de seguimiento",
                                     requerida = estado == "PENDIENTE"),
        estado = estado, oportunidad_id = opp, muestra_id = muestra,
        responsable = responsable, actualizada = ahora)
    } else {
      fila <- data.frame(contacto_id = id, PerCod = cliente, nombre = .gestion_campo(campos$asunto, "nombre"),
                         correo = .gestion_texto(campos$correo), telefono = .gestion_texto(campos$telefono),
                         preferencia_calidad = .gestion_texto(campos$calidad))
    }
    if (tipo == "tarea") {
      if (is.null(origen)) {
        t$tarea_creacion <- rbind(t$tarea_creacion, data.frame(tarea_id = id, autor = usuario, fecha = ahora))
      }
      prioridad <- .gestion_texto(campos$prioridad)
      if (is.na(prioridad)) prioridad <- "MEDIA"
      if (prioridad == "ALTA") prioridad <- "IMPORTANTE"
      prioridad <- .gestion_dominio(prioridad, names(.colores_prioridad_crm))
      t$tarea_prioridad <- .gestion_upsert(t$tarea_prioridad,
                                           data.frame(tarea_id = id, PerCod = cliente, prioridad = prioridad),
                                           "tarea_id")
      etiquetas <- unique(trimws(as.character(campos$etiquetas)))
      etiquetas <- etiquetas[!is.na(etiquetas) & nzchar(etiquetas)]
      if (length(etiquetas)) {
        t$tarea_etiquetas <- rbind(t$tarea_etiquetas,
                                   data.frame(tarea_id = id, PerCod = cliente, etiqueta = etiquetas))
      }
      actividades <- unique(trimws(as.character(campos$actividades)))
      actividades <- actividades[!is.na(actividades) & nzchar(actividades)]
      if (length(actividades)) {
        cumplidas <- actividades %in% campos$actividades_cumplidas
        t$tarea_actividades <- rbind(t$tarea_actividades,
          data.frame(tarea_id = id, PerCod = cliente, orden = seq_along(actividades), actividad = actividades,
                     cumplida = cumplidas))
        t$tarea_actividad_cumplimiento <- rbind(t$tarea_actividad_cumplimiento,
          data.frame(tarea_id = rep(id, sum(cumplidas)), orden = which(cumplidas), fecha = rep(ahora, sum(cumplidas))))
        t$tarea_actividad_detalle <- rbind(t$tarea_actividad_detalle,
          data.frame(tarea_id = rep(id, sum(cumplidas)), orden = which(cumplidas),
                     autor = rep(usuario, sum(cumplidas)), nota = rep(NA_character_, sum(cumplidas))))
      }
    }
    t[[tabla]] <- .gestion_upsert(t[[tabla]], fila, llave)
    t
  }, usuario, motivo, id)
  invisible(id)
}
