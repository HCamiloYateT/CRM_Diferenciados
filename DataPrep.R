# Librerías ----

# Las dependencias se usan con su namespace para que la app pueda cargar los helpers del ETL.

# Contratos y rutas ----

.rds_nombre <- function(nombre) {
  if (!is.character(nombre) || length(nombre) != 1L || is.na(nombre) ||
      !grepl("^[a-z][a-z0-9_]*$", nombre)) {
    stop("Nombre de RDS inválido.", call. = FALSE)
  }
  nombre
}

.rds_directorio <- function(ruta, raiz) {
  enlace <- Sys.readlink(ruta)
  if (!is.na(enlace) && nzchar(enlace)) {
    stop("La persistencia requiere directorios internos sin enlaces simbólicos.", call. = FALSE)
  }
  if (!dir.exists(ruta)) dir.create(ruta, showWarnings = FALSE, mode = "0700")
  normalizada <- normalizePath(ruta, winslash = "/", mustWork = TRUE)
  if (!startsWith(normalizada, paste0(raiz, "/"))) stop("Ruta de datos fuera del proyecto.", call. = FALSE)
  normalizada
}

# Valida la ruta y los contratos antes de abrir el almacén RDS.
AbrirPersistenciaRDS <- function(raiz, contratos, ruta = Sys.getenv("CRM_DATOS_DIR", "data")) {
  raiz <- normalizePath(raiz, winslash = "/", mustWork = TRUE)
  partes <- strsplit(ruta, "/", fixed = TRUE)[[1L]]
  if (!length(partes) || grepl("^/|/$", ruta) || any(!grepl("^[A-Za-z0-9_-]+$", partes))) {
    stop("CRM_DATOS_DIR debe ser una ruta relativa interna al proyecto.", call. = FALSE)
  }
  if (!is.list(contratos) || !length(contratos) || is.null(names(contratos)) ||
      anyDuplicated(names(contratos)) || !all(names(contratos) %in% c("crm", "operacional"))) {
    stop("Declare los contratos por dominio crm u operacional.", call. = FALSE)
  }
  for (dominio in contratos) {
    if (!is.list(dominio) || !length(dominio) || is.null(names(dominio)) || anyDuplicated(names(dominio))) {
      stop("Cada dominio requiere contratos con nombres únicos.", call. = FALSE)
    }
    for (nombre in names(dominio)) {
      .rds_nombre(nombre)
      if (identical(nombre, "manifiesto")) stop("Nombre de tabla reservado.", call. = FALSE)
      contrato <- dominio[[nombre]]
      .rds_nombre(contrato$version)
      if (!is.data.frame(contrato$prototipo) || nrow(contrato$prototipo) ||
          !length(contrato$clave) || anyDuplicated(names(contrato$prototipo)) ||
          !all(c(contrato$clave, contrato$requeridos) %in% names(contrato$prototipo)) ||
          any(names(contrato$prototipo) %in% c(".fila_anterior", ".fila_posterior"))) {
        stop("Contrato inválido para ", nombre, ".", call. = FALSE)
      }
    }
  }
  datos <- raiz
  for (parte in partes) datos <- .rds_directorio(file.path(datos, parte), raiz)
  list(raiz = raiz, datos = datos, contratos = contratos)
}

ValidarEsquemaRDS <- function(datos, contrato) {
  prototipo <- contrato$prototipo
  if (!is.data.frame(datos) || !identical(names(datos), names(prototipo)) ||
      !identical(lapply(datos, class), lapply(prototipo, class)) ||
      !identical(vapply(datos, typeof, ""), vapply(prototipo, typeof, ""))) {
    stop("Columnas o tipos incompatibles con el contrato RDS.", call. = FALSE)
  }
  requeridos <- unique(c(contrato$clave, contrato$requeridos))
  if (anyNA(datos[requeridos]) || anyDuplicated(datos[contrato$clave])) {
    stop("El RDS contiene una clave duplicada o un valor requerido ausente.", call. = FALSE)
  }
  if (!is.null(contrato$validar)) contrato$validar(datos)
  invisible(TRUE)
}

# Comprueba esquema y referencias de todas las tablas del corte.
.rds_validar_corte <- function(tablas, contratos) {
  if (anyDuplicated(names(tablas)) || !setequal(names(tablas), names(contratos))) {
    stop("El corte debe contener todas las tablas contratadas.", call. = FALSE)
  }
  for (nombre in names(contratos)) {
    contrato <- contratos[[nombre]]
    datos <- tablas[[nombre]]
    ValidarEsquemaRDS(datos, contrato)
    for (ref in contrato$referencias) {
      destino <- tablas[[ref$tabla]]
      clave <- contratos[[ref$tabla]]$clave
      if (is.null(destino) || !length(clave) || length(clave) != length(ref$columnas)) {
        stop("Referencia RDS inválida en ", nombre, ".", call. = FALSE)
      }
      local <- datos[ref$columnas]
      presente <- !is.na(local)
      completo <- rowSums(presente) == length(clave)
      if (any(rowSums(presente) > 0L & !completo)) {
        stop("Referencia compuesta parcial en ", nombre, ".", call. = FALSE)
      }
      local <- local[completo, , drop = FALSE]
      names(local) <- clave
      coincidencias <- merge(local, destino[clave], by = clave)
      if (nrow(coincidencias) != nrow(local)) stop("Referencia sin destino en ", nombre, ".", call. = FALSE)
    }
  }
  invisible(TRUE)
}

# Generaciones y lectura ----

.rds_dominio <- function(almacen, dominio) {
  .rds_nombre(dominio)
  if (!dominio %in% names(almacen$contratos)) stop("Dominio RDS no contratado.", call. = FALSE)
  .rds_directorio(file.path(almacen$datos, dominio), almacen$raiz)
}

.rds_id_generacion <- function(id) {
  if (!is.character(id) || length(id) != 1L || is.na(id) || !grepl("^gen-[A-Za-z0-9]+$", id)) {
    stop("Identificador de generación inválido.", call. = FALSE)
  }
  id
}

# Verifica formato, nombres y firmas de una generación publicada.
.rds_verificar_archivos <- function(carpeta, id) {
  manifiesto <- readRDS(file.path(carpeta, "manifiesto.rds"))
  if (!identical(manifiesto$formato, 1L) || !identical(manifiesto$id, id)) {
    stop(structure(list(message = "Formato de publicación incompatible."),
                   class = c("esquema_publicacion", "error", "condition")))
  }
  nombres <- names(manifiesto$versiones)
  if (!length(nombres) || anyDuplicated(nombres) || !all(vapply(nombres, .rds_nombre, "") == nombres)) {
    stop("Nombres de publicación inválidos.", call. = FALSE)
  }
  archivos <- c(paste0(nombres, ".rds"), "_auditoria.rds")
  firmas <- unname(tools::md5sum(file.path(carpeta, archivos)))
  if (!identical(names(manifiesto$firmas), archivos) || anyNA(firmas) ||
      !identical(firmas, unname(manifiesto$firmas))) {
    stop("Generación RDS incompleta o alterada.", call. = FALSE)
  }
  manifiesto
}

.rds_cargar <- function(ruta, contratos, id) {
  id <- .rds_id_generacion(id)
  carpeta <- file.path(ruta, id)
  manifiesto <- .rds_verificar_archivos(carpeta, id)
  versiones <- vapply(contratos, function(contrato) contrato$version, "")
  if (!identical(manifiesto$versiones, versiones)) stop("Manifiesto RDS incompatible.", call. = FALSE)
  archivos <- names(manifiesto$firmas)
  tablas <- setNames(lapply(file.path(carpeta, archivos[-length(archivos)]), readRDS), names(contratos))
  .rds_validar_corte(tablas, contratos)
  auditoria <- readRDS(file.path(carpeta, "_auditoria.rds"))
  if (!is.list(auditoria)) stop("Auditoría RDS inválida.", call. = FALSE)
  list(manifiesto = manifiesto, tablas = tablas, auditoria = auditoria)
}

.rds_vigente <- function(ruta, contratos) {
  puntero <- file.path(ruta, "vigente.rds")
  if (file.exists(puntero)) return(.rds_cargar(ruta, contratos, readRDS(puntero)))
  if (length(list.files(ruta, pattern = "^gen-"))) {
    stop("Falta el puntero vigente. Revise las generaciones para recuperar el RDS.", call. = FALSE)
  }
  list(manifiesto = NULL, tablas = lapply(contratos, function(x) x$prototipo), auditoria = list())
}

LeerCorteRDS <- function(almacen, dominio) {
  ruta <- .rds_dominio(almacen, dominio)
  .rds_vigente(ruta, almacen$contratos[[dominio]])
}

LeerRDS <- function(almacen, nombre, dominio) {
  .rds_nombre(nombre)
  corte <- LeerCorteRDS(almacen, dominio)
  if (!nombre %in% names(corte$tablas)) stop("RDS no contratado.", call. = FALSE)
  corte$tablas[[nombre]]
}

# Escrituras y auditoría ----

.rds_bloquear <- function(ruta) {
  bloqueo <- file.path(ruta, ".escritura-activa")
  # La creación del directorio es exclusiva. Si un proceso termina abruptamente, revisar el bloqueo antes de retirarlo.
  if (!dir.create(bloqueo, mode = "0700", showWarnings = FALSE)) {
    stop("No se pudo adquirir el bloqueo de escritura en ", bloqueo, ".", call. = FALSE)
  }
  bloqueo
}

.rds_metadatos <- function(usuario, motivo, referencia) {
  metadatos <- list(usuario = usuario, motivo = motivo, referencia = referencia)
  campos <- c("usuario", "motivo", "referencia")
  invalidos <- vapply(metadatos[campos], function(x) {
    !is.character(x) || length(x) != 1L || is.na(x) || !nzchar(trimws(x))
  }, logical(1))
  if (any(invalidos)) stop("Indique usuario, motivo y referencia de auditoría.", call. = FALSE)
  metadatos[campos]
}

# Registra las filas creadas, cambiadas o eliminadas entre dos cortes.
.rds_auditar <- function(antes, despues, contratos, metadatos) {
  eventos <- list()
  fecha <- Sys.time()
  for (nombre in names(contratos)) {
    previo <- antes[[nombre]]
    nuevo <- despues[[nombre]]
    if (identical(previo, nuevo)) next
    clave <- contratos[[nombre]]$clave
    anterior <- previo[clave]
    posterior <- nuevo[clave]
    anterior[[".fila_anterior"]] <- seq_len(nrow(previo))
    posterior[[".fila_posterior"]] <- seq_len(nrow(nuevo))
    cruces <- merge(anterior, posterior, by = clave, all = TRUE, sort = FALSE)
    historial <- isTRUE(contratos[[nombre]]$solo_anexar)
    for (i in seq_len(nrow(cruces))) {
      indice_anterior <- cruces$.fila_anterior[i]
      indice_posterior <- cruces$.fila_posterior[i]
      viejo <- if (!is.na(indice_anterior)) as.list(previo[indice_anterior, , drop = FALSE])
      actual <- if (!is.na(indice_posterior)) as.list(nuevo[indice_posterior, , drop = FALSE])
      if (identical(viejo, actual)) next
      if (historial && !is.null(viejo)) stop("El historial solo admite anexar eventos.", call. = FALSE)
      operacion <- if (is.null(viejo)) "alta" else if (is.null(actual)) "baja" else "modificacion"
      eventos[[length(eventos) + 1L]] <- c(metadatos, list(
        fecha = fecha, tabla = nombre, clave = as.list(cruces[i, clave, drop = FALSE]),
        operacion = operacion, anterior = viejo, nuevo = actual
      ))
    }
  }
  eventos
}

# Escribe una generación completa y la verifica antes de dejarla vigente.
.rds_publicar <- function(ruta, contratos, tablas, auditoria, anterior, procedencia) {
  if (.Platform$OS.type != "unix") stop("La publicación RDS requiere reemplazo atómico en Unix.", call. = FALSE)
  carpeta <- tempfile("gen-", tmpdir = ruta)
  id <- basename(carpeta)
  if (!dir.create(carpeta, mode = "0700")) stop("No se pudo crear una generación RDS.", call. = FALSE)
  puntero_tmp <- tempfile("puntero-", tmpdir = ruta)
  publicado <- FALSE
  on.exit({
    unlink(puntero_tmp)
    if (!publicado) unlink(carpeta, recursive = TRUE)
  })
  archivos <- c(paste0(names(contratos), ".rds"), "_auditoria.rds")
  destinos <- file.path(carpeta, archivos)
  for (nombre in names(contratos)) saveRDS(tablas[[nombre]], file.path(carpeta, paste0(nombre, ".rds")))
  saveRDS(auditoria, tail(destinos, 1L))
  versiones <- vapply(contratos, function(contrato) contrato$version, "")
  manifiesto <- list(formato = 1L, id = id, anterior = anterior, creado_en = Sys.time(),
                     versiones = versiones, procedencia = procedencia,
                     firmas = setNames(unname(tools::md5sum(destinos)), archivos))
  saveRDS(manifiesto, file.path(carpeta, "manifiesto.rds"))
  verificado <- .rds_cargar(ruta, contratos, id)
  if (!identical(verificado$tablas, tablas[names(contratos)]) || !identical(verificado$auditoria, auditoria)) {
    stop("La relectura de la generación RDS no coincide.", call. = FALSE)
  }
  saveRDS(id, puntero_tmp)
  suspendInterrupts({
    if (!identical(readRDS(puntero_tmp), id) || !file.rename(puntero_tmp, file.path(ruta, "vigente.rds"))) {
      stop("No se pudo publicar la generación RDS.", call. = FALSE)
    }
    publicado <- TRUE
  })
  invisible(manifiesto)
}

# Actualiza un dominio con bloqueo exclusivo, validación y auditoría.
ActualizarCorteRDS <- function(almacen, dominio, funcion, usuario = NULL, motivo = NULL,
                               referencia = NULL, procedencia = NULL, ampliar = FALSE) {
  ruta <- .rds_dominio(almacen, dominio)
  bloqueo <- .rds_bloquear(ruta)
  on.exit(unlink(bloqueo, recursive = TRUE))
  contratos <- almacen$contratos[[dominio]]
  disponibles <- contratos
  puntero <- file.path(ruta, "vigente.rds")
  if (ampliar && file.exists(puntero)) {
    id <- .rds_id_generacion(readRDS(puntero))
    versiones <- .rds_verificar_archivos(file.path(ruta, id), id)$versiones
    if (!all(names(versiones) %in% names(contratos))) stop("El corte CRM tiene tablas sin contrato.")
    disponibles <- contratos[names(versiones)]
  }
  vigente <- .rds_vigente(ruta, disponibles)
  if (ampliar) {
    nuevos <- setdiff(names(contratos), names(vigente$tablas))
    vigente$tablas[nuevos] <- lapply(contratos[nuevos], function(x) x$prototipo)
  }
  tablas <- funcion(vigente$tablas)
  .rds_validar_corte(tablas, contratos)
  auditoria <- vigente$auditoria
  if (identical(dominio, "crm")) {
    metadatos <- .rds_metadatos(usuario, motivo, referencia)
    auditoria <- c(auditoria, .rds_auditar(vigente$tablas, tablas, contratos, metadatos))
  }
  .rds_publicar(ruta, contratos, tablas, auditoria, vigente$manifiesto$id, procedencia)
}

ActualizarRDS <- function(almacen, nombre, dominio, funcion, ...) {
  .rds_nombre(nombre)
  ActualizarCorteRDS(almacen, dominio, function(tablas) {
    if (!nombre %in% names(tablas)) stop("RDS no contratado.", call. = FALSE)
    tablas[[nombre]] <- funcion(tablas[[nombre]])
    tablas
  }, ...)
}

GuardarRDS <- function(almacen, datos, nombre, dominio, ...) {
  ActualizarRDS(almacen, nombre, dominio, function(anterior) datos, ...)
}

LeerBackupRDS <- function(almacen, dominio, generacion) {
  ruta <- .rds_dominio(almacen, dominio)
  .rds_cargar(ruta, almacen$contratos[[dominio]], generacion)
}

# Recuperación explícita desde una generación verificada ----

RecuperarCorteRDS <- function(almacen, dominio, generacion, usuario, motivo, referencia) {
  ruta <- .rds_dominio(almacen, dominio)
  bloqueo <- .rds_bloquear(ruta)
  on.exit(unlink(bloqueo, recursive = TRUE))
  contratos <- almacen$contratos[[dominio]]
  vigente <- tryCatch(.rds_vigente(ruta, contratos), error = identity)
  if (!inherits(vigente, "error")) stop("El corte vigente es legible. Use una actualización auditada.", call. = FALSE)
  respaldo <- .rds_cargar(ruta, contratos, generacion)
  metadatos <- .rds_metadatos(usuario, motivo, referencia)
  evento <- c(metadatos, list(fecha = Sys.time(), operacion = "recuperacion", generacion = generacion))
  .rds_publicar(ruta, contratos, respaldo$tablas, c(respaldo$auditoria, list(evento)), generacion,
                respaldo$manifiesto$procedencia)
}

# Lectura de una publicación para consumidores con contratos propios ----

LeerPublicacionRDS <- function(raiz, dominio, ruta = Sys.getenv("CRM_DATOS_DIR", "data")) {
  if (!dominio %in% c("operacional", "crm")) stop("Dominio de publicación inválido.", call. = FALSE)
  partes <- strsplit(ruta, "/", fixed = TRUE)[[1L]]
  if (!length(partes) || grepl("^/|/$", ruta) || any(!grepl("^[A-Za-z0-9_-]+$", partes))) {
    stop("CRM_DATOS_DIR debe ser una ruta relativa interna al proyecto.", call. = FALSE)
  }
  carpeta <- normalizePath(raiz, winslash = "/", mustWork = TRUE)
  for (parte in c(partes, dominio)) {
    carpeta <- file.path(carpeta, parte)
    enlace <- Sys.readlink(carpeta)
    if (!is.na(enlace) && nzchar(enlace)) stop("Directorio de publicación inválido.", call. = FALSE)
  }
  puntero <- file.path(carpeta, "vigente.rds")
  if (!file.exists(puntero)) {
    if (length(list.files(carpeta, pattern = "^gen-"))) stop("Falta el puntero vigente.", call. = FALSE)
    return(NULL)
  }
  id <- .rds_id_generacion(readRDS(puntero))
  generacion <- file.path(carpeta, id)
  manifiesto <- .rds_verificar_archivos(generacion, id)
  nombres <- names(manifiesto$versiones)
  tablas <- setNames(lapply(file.path(generacion, paste0(nombres, ".rds")), readRDS), nombres)
  list(tablas = tablas, manifiesto = manifiesto)
}

# Adaptadores y validaciones ----

.dp_col <- function(datos, nombre) {
  if (nombre %in% names(datos)) return(datos[[nombre]])
  rep(NA_character_, nrow(datos))
}

.dp_clave <- function(datos, columnas, fuente) {
  clave <- datos[columnas]
  invalida <- Reduce(`|`, lapply(clave, function(x) is.na(x) | x == "" | trimws(x) != x))
  if (any(invalida)) stop("Identificadores vacíos o con espacios externos en ", fuente, ".", call. = FALSE)
  if (anyDuplicated(clave)) stop("Clave duplicada en ", fuente, ".", call. = FALSE)
}

.dp_id_pedido <- function(compania, pedido) {
  if (!length(compania)) return(character())
  paste0(nchar(compania, type = "bytes"), ":", compania, pedido)
}

.dp_numero <- function(valor) {
  valido <- !is.na(valor) & grepl("^[-+]?[0-9]+([.][0-9]+)?$", valor)
  convertido <- rep(NA_real_, length(valor))
  convertido[valido] <- suppressWarnings(as.numeric(valor[valido]))
  convertido[!is.finite(convertido)] <- NA_real_
  convertido
}

.dp_fecha <- function(valor) {
  # Se conserva el día fuente y por separado el valor original, incluida la hora si existe.
  patron <- "^[0-9]{4}-[0-9]{2}-[0-9]{2}([ T]([01][0-9]|2[0-3]):[0-5][0-9]:[0-5][0-9]([.][0-9]+)?)?$"
  dia <- ifelse(!is.na(valor) & grepl(patron, valor), substr(valor, 1L, 10L), NA_character_)
  fecha <- as.Date(as.character(dia), format = "%Y-%m-%d")
  invalida <- is.na(fecha) | format(fecha, "%Y-%m-%d") != dia | dia == "1753-01-01"
  fecha[invalida] <- NA
  fecha
}

.dp_periodo <- function(anio, mes) {
  valido <- !is.na(anio) & grepl("^[1-9][0-9]{3}$", anio) & !is.na(mes) & grepl("^(0?[1-9]|1[0-2])$", mes)
  periodo <- rep(NA_character_, length(anio))
  periodo[valido] <- sprintf("%s-%02d", anio[valido], as.integer(mes[valido]))
  periodo
}

.dp_suma <- function(x) {
  if (requireNamespace("racafeCore", quietly = TRUE) && "SumaEstricta" %in% getNamespaceExports("racafeCore")) {
    return(racafeCore::SumaEstricta(x))
  }
  if (anyNA(x)) NA_real_ else sum(x)
}

.dp_agregar <- function(clave, cantidad, universo) {
  grupos <- split(cantidad, clave)
  totales <- vapply(grupos, .dp_suma, numeric(1))
  unname(totales[match(universo, names(totales))])
}

.dp_incidencia <- function(clave, condicion, codigo) {
  ids <- clave[which(condicion)]
  data.frame(clave = ids, codigo = rep(codigo, length(ids)))
}

# Contratos de salida ----

ContratosOperacionales <- function(tablas) {
  claves <- list(clientes = "PerCod", unidades = "UMeCod", pedidos = "pedido_id",
                 lineas_pedido = c("pedido_id", "PdcLin"),
                 primer_pedido_cliente = "PerCod", cohortes_clientes = "PerCod", clientes_comerciales = "PerCod",
                 volumen_cliente = "PerCod", pedidos_por_periodo = "periodo", cohortes_mensuales = "periodo",
                 hechos_productos = "hecho_producto_id", relacion_marca_nombre = "hecho_producto_id",
                 lotes_productos = c("pedido_id", "PdcLin", "lote"), pedidos_por_destino = c("periodo", "pais"),
                 dim_productos = "item", dim_marcas = "item", dim_nombres_comerciales = "item",
                 jerarquia_cuentas = c("PerCod", "desde"), paises = "iso2", paises_syscafe = "PaiCod",
                 margenes = "margen_id", homologaciones = "fuente",
                 referencias_embarque = c("pedido_id", "referencia"),
                 calidad = "incidencia", offer_list = c("CiaCod", "fecha", "secuencia"))
  contratos <- lapply(names(tablas), function(nombre) {
    clave <- claves[[nombre]]
    if (identical(clave, "hecho_producto_id") && !clave %in% names(tablas[[nombre]])) {
      clave <- c("pedido_id", "PdcLin")
    }
    if (startsWith(nombre, "raw_")) clave <- "fuente"
    list(version = "v1", prototipo = tablas[[nombre]][FALSE, , drop = FALSE], clave = clave)
  })
  names(contratos) <- names(tablas)
  ciclo <- intersect(names(tablas), c("lotes", "embarques", "facturas_exterior", "facturas_exterior_lotes",
                                      "facturas_nacionales_lotes", "cartera_pedidos", "cierres_financieros_ref"))
  for (nombre in ciclo) {
    contratos[[nombre]]$clave <- "registro_id"
    contratos[[nombre]]$referencias <- list(list(tabla = "lineas_pedido", columnas = c("pedido_id", "PdcLin")))
  }
  if ("ciclo_pedido_eventos" %in% names(tablas)) {
    contratos$ciclo_pedido_eventos$clave <- "evento_id"
    contratos$ciclo_pedido_eventos$referencias <- list(list(tabla = "pedidos", columnas = "pedido_id"))
  }
  contratos$pedidos$referencias <- list(list(tabla = "clientes", columnas = "PerCod"))
  contratos$lineas_pedido$referencias <- list(list(tabla = "pedidos", columnas = "pedido_id"))
  contratos$referencias_embarque$referencias <- list(list(tabla = "pedidos", columnas = "pedido_id"))
  contratos$primer_pedido_cliente$referencias <- list(list(tabla = "clientes", columnas = "PerCod"),
                                                      list(tabla = "pedidos", columnas = "pedido_id"))
  contratos$hechos_productos$referencias <- list(list(tabla = "lineas_pedido", columnas = c("pedido_id", "PdcLin")))
  contratos$relacion_marca_nombre$referencias <- contratos$hechos_productos$referencias
  contratos$lineas_pedido$validar <- function(datos) {
    if (anyNA(datos$LinNegCod) || any(datos$LinNegCod != "20000")) stop("Línea fuera de alcance.")
  }
  contratos
}

# Identidad y atribución operacional ----

.prod_campos <- list(marca = c("MrcCod", "CLMrcCod", "MrcNom", "CLMrcNom"),
                     nombre = c("MCCod", "CLMCCod", "MCNom", "CLMCNom"))

.prod_texto <- function(datos, columna) {
  x <- as.character(.dp_col(datos, columna))
  x[!is.na(x) & !nzchar(trimws(x))] <- NA_character_
  x
}

.prod_coalesce <- function(x, y) {
  x[is.na(x)] <- y[is.na(x)]
  x
}

.prod_id <- function(compania, codigo) {
  id <- .dp_id_pedido(compania, codigo)
  id[is.na(codigo) | is.na(compania)] <- NA_character_
  id
}

.prod_codigo <- function(d) {
  .prod_coalesce(.prod_texto(d, "ProCod"), .prod_texto(d, "LinProCod"))
}

.prod_nombre_codigo <- function(d) {
  .prod_coalesce(.prod_texto(d, "ProNom"), .prod_texto(d, "LinProNom"))
}

# Construye los hechos de producto por pedido y línea.
.prod_hechos <- function(publicacion) {
  tablas <- publicacion$tablas
  lineas <- tablas$lineas_pedido
  pedidos <- tablas$pedidos
  if (is.null(lineas) || is.null(pedidos)) return(NULL)
  .dp_clave(lineas, c("pedido_id", "PdcLin"), "líneas de productos")
  .dp_clave(pedidos, "pedido_id", "pedidos de productos")
  if (anyNA(lineas$LinNegCod) || any(lineas$LinNegCod != "20000")) stop("Línea ajena a productos.")
  cab <- pedidos[match(lineas$pedido_id, pedidos$pedido_id), , drop = FALSE]
  if (anyNA(cab$pedido_id)) stop("Hay líneas sin cabecera en productos.")
  fuentes_linea <- tablas$raw_lineas
  originales <- which(fuentes_linea$fuente %in% c("EXPPEDI1", "lineas.csv"))
  raw <- if (length(originales)) fuentes_linea$datos[[originales[1L]]] else NULL
  if (is.null(raw)) raw <- data.frame()
  if (nrow(raw)) {
    claves <- c("CiaCod", "PdcCod", "PdcLin")
    .dp_clave(raw, claves, "detalle original de productos")
    raw$pedido_id <- .dp_id_pedido(raw$CiaCod, raw$PdcCod)
    raw <- raw[match(.prod_id(lineas$pedido_id, lineas$PdcLin), .prod_id(raw$pedido_id, raw$PdcLin)), , drop = FALSE]
  } else raw <- lineas
  base <- data.frame(pedido_id = lineas$pedido_id, PdcLin = lineas$PdcLin, CiaCod = cab$CiaCod,
                     PerCod = cab$PerCod, fecha = cab$fecha_creacion, pais = lineas$PaiCodDtn, sacos = lineas$sacos,
                     estado = cab$estado_original, creador = .prod_texto(cab, "PdcUsu"),
                     comercial = .prod_texto(cab, "comercial"))
  raw_pedidos <- tablas$raw_pedidos$datos[[1L]]
  if (!is.null(raw_pedidos) && "Comercial" %in% names(raw_pedidos)) {
    .dp_clave(raw_pedidos, c("CiaCod", "PdcCod"), "cabecera original de productos")
    ids <- .dp_id_pedido(raw_pedidos$CiaCod, raw_pedidos$PdcCod)
    base$comercial <- .prod_texto(raw_pedidos, "Comercial")[match(base$pedido_id, ids)]
  }
  for (dimension in names(.prod_campos)) {
    campos <- .prod_campos[[dimension]]
    base[[dimension]] <- .prod_coalesce(.prod_texto(lineas, campos[1L]), .prod_texto(raw, campos[2L]))
    base[[paste0(dimension, "_nombre")]] <- .prod_coalesce(.prod_texto(raw, campos[3L]), .prod_texto(raw, campos[4L]))
  }
  base$producto <- .prod_codigo(lineas)
  base$producto_nombre <- .prod_nombre_codigo(lineas)
  base$lote <- rep(NA_character_, nrow(base))
  base$embarcado <- base$peso_fcc <- base$fcc <- rep(NA_real_, nrow(base))
  base$fecha_embarque <- rep(as.Date(NA_character_), nrow(base))

  # Solo se acepta un puente certificado por el productor del corte, con cantidades propias o asignadas.
  lotes <- tablas$lotes_productos
  indice_lotes <- which(fuentes_linea$fuente == "lotes_productos.csv")
  if (is.null(lotes) && length(indice_lotes)) {
    lotes <- .prod_normalizar_lotes(fuentes_linea$datos[[indice_lotes[1L]]])
  }
  base$fuente <- rep("línea", nrow(base))
  base$conflicto <- rep(FALSE, nrow(base))
  if (is.null(lotes) || !nrow(lotes)) return(base)
  .prod_lotes(base, lotes)
}

# Valida el puente lote–producto y lo incorpora a los hechos.
.prod_lotes <- function(base, lotes) {
  claves <- c("pedido_id", "PdcLin", "lote")
  requeridas <- c(claves, "LinNegCod", "marca", "nombre", "marca_nombre", "nombre_nombre", "sacos",
                  "embarcado", "fecha_embarque", "peso_fcc", "fcc")
  if (!all(requeridas %in% names(lotes)) || anyNA(lotes$LinNegCod) || any(lotes$LinNegCod != "20000") ||
      !inherits(lotes$fecha_embarque, "Date") ||
      !all(vapply(lotes[c("sacos", "embarcado", "peso_fcc", "fcc")], is.numeric, logical(1)))) {
    stop("El puente lote–producto tiene un esquema incompatible.")
  }
  .dp_clave(lotes, claves, "puente lote–producto")
  repetidos <- duplicated(lotes$lote) | duplicated(lotes$lote, fromLast = TRUE)
  evidencia <- .prod_texto(lotes, "evidencia")
  if (any(repetidos) && (anyNA(evidencia[repetidos]) || anyDuplicated(evidencia[repetidos]))) {
    stop("Cada asignación de un lote compartido requiere evidencia distinta.")
  }
  if (any(!is.finite(lotes$sacos) | lotes$sacos < 0) ||
      any(!is.na(lotes$embarcado) & (lotes$embarcado < 0 | !is.finite(lotes$embarcado))) ||
      any(!is.na(lotes$embarcado) & is.na(lotes$fecha_embarque)) ||
      any(!is.na(lotes$fcc) & (!is.finite(lotes$fcc) | is.na(lotes$peso_fcc) |
                              !is.finite(lotes$peso_fcc) | lotes$peso_fcc <= 0))) {
    stop("Las cantidades o el peso FCC del puente requieren conciliación.")
  }
  llave <- .prod_id(base$pedido_id, base$PdcLin)
  indice <- match(.prod_id(lotes$pedido_id, lotes$PdcLin), llave)
  if (anyNA(indice)) stop("Hay lotes de productos sin línea elegible.")
  filas <- base[indice, , drop = FALSE]
  columnas <- setdiff(requeridas, c("pedido_id", "PdcLin", "LinNegCod"))
  conflicto <- function(dimension) {
    original <- filas[[dimension]]
    nuevo <- .prod_texto(lotes, dimension)
    !is.na(original) & !is.na(nuevo) & original != nuevo
  }
  filas$conflicto <- conflicto("marca") | conflicto("nombre")
  filas[columnas] <- lotes[columnas]
  for (dimension in c("marca", "nombre")) filas[[dimension]] <- .prod_texto(lotes, dimension)
  if ("pais" %in% names(lotes)) filas$pais <- .prod_coalesce(.prod_texto(lotes, "pais"), filas$pais)
  filas$fuente <- "lote"
  asignados <- .dp_agregar(as.character(indice), lotes$sacos, as.character(seq_len(nrow(base))))
  saldo <- base$sacos - asignados
  if (any(saldo < -1e-7, na.rm = TRUE)) stop("El volumen de lotes supera el volumen de la línea.")
  sin_lote <- base[is.na(asignados), , drop = FALSE]
  residual <- base[!is.na(asignados) & (is.na(saldo) | saldo > 1e-7), , drop = FALSE]
  residual$sacos <- saldo[!is.na(asignados) & (is.na(saldo) | saldo > 1e-7)]
  sin_atribuir <- c("marca", "nombre", "marca_nombre", "nombre_nombre")
  residual[sin_atribuir] <- lapply(residual[sin_atribuir], function(x) rep(NA_character_, length(x)))
  residual$fuente <- rep("saldo sin atribución", nrow(residual))
  rbind(sin_lote, filas, residual)
}

# Adaptación de la exportación certificada de lotes ----

.prod_normalizar_lotes <- function(raw) {
  claves <- c("CiaCod", "CLPdcCod", "CLPdcLin", "CLLotCod")
  if (!all(c(claves, "CLLinNegCo", "SacosAsignados") %in% names(raw)) ||
      anyNA(raw$CLLinNegCo) || any(!grepl("^[0-9]+$", raw$CLLinNegCo))) {
    stop("La exportación de lotes no contiene llaves, línea original y asignación verificable.")
  }
  raw <- raw[raw$CLLinNegCo == "20000", , drop = FALSE]
  .dp_clave(raw, claves, "lotes comerciales")
  campos <- c("SacosAsignados", "SacosEmbarcados", "PesoFCCKg", "MNFCCCOPKg")
  numeros <- lapply(campos, function(campo) {
    texto <- .dp_col(raw, campo)
    valor <- .dp_numero(texto)
    if (any(!is.na(texto) & is.na(valor))) stop("Cantidad inválida de lotes: ", campo)
    valor
  })
  data.frame(pedido_id = .dp_id_pedido(raw$CiaCod, raw$CLPdcCod), PdcLin = raw$CLPdcLin,
             lote = .prod_id(raw$CiaCod, raw$CLLotCod), LinNegCod = raw$CLLinNegCo,
             evidencia = .prod_texto(raw, "ReferenciaAsignacion"),
             marca = .prod_texto(raw, "CLMrcCod"), nombre = .prod_texto(raw, "CLMCCod"),
             marca_nombre = .prod_texto(raw, "CLMrcNom"), nombre_nombre = .prod_texto(raw, "CLMCNom"),
             pais = .prod_texto(raw, "CLPaiCodDt"), sacos = numeros[[1L]], embarcado = numeros[[2L]],
             fecha_embarque = .dp_fecha(.dp_col(raw, "FechaEmbarqueEfectivo")),
             peso_fcc = numeros[[3L]], fcc = numeros[[4L]])
}

.prod_crecimiento <- function(datos, periodo) {
  mitad <- periodo[1L] + floor(as.numeric(diff(periodo)) / 2)
  d <- datos[!is.na(datos$item) & !is.na(datos$fecha), , drop = FALSE]
  dplyr::summarise(dplyr::group_by(d, item, CiaCod, codigo),
                   SacosInicial = .dp_suma(sacos[fecha <= mitad]), SacosFinal = .dp_suma(sacos[fecha > mitad]),
                   Diferencia = SacosFinal - SacosInicial,
                   Variacion = if (is.finite(SacosInicial) && SacosInicial > 0) Diferencia / SacosInicial else NA_real_,
                   .groups = "drop")
}

# Publicación operacional ----

PublicarOperacionalRDS <- function(raiz, tablas, contratos, procedencia) {
  # La transformación se completa antes de publicar y documenta sus exportaciones de origen.
  campos <- c("fuentes", "corte")
  if (!is.list(procedencia) || !all(campos %in% names(procedencia)) ||
      !length(procedencia$fuentes) || !length(procedencia$corte)) {
    stop("Indique las fuentes y el corte de las exportaciones operacionales.", call. = FALSE)
  }
  almacen <- AbrirPersistenciaRDS(raiz, list(operacional = contratos))
  ruta <- .rds_dominio(almacen, "operacional")
  bloqueo <- .rds_bloquear(ruta)
  on.exit(unlink(bloqueo, recursive = TRUE))
  anterior <- LeerPublicacionRDS(raiz, "operacional")
  .rds_validar_corte(tablas, contratos)
  .rds_publicar(ruta, contratos, tablas, list(), anterior$manifiesto$id, procedencia)
}

# Extracción operacional y catálogos SysCafe ----

.dp_resultado_sql <- function(consulta, sql) {
  datos <- consulta("syscafe", sql)
  if (!is.data.frame(datos) || anyDuplicated(names(datos))) {
    stop("SysCafe devolvió una estructura incompatible.", call. = FALSE)
  }
  datos[] <- lapply(datos, function(x) {
    if (!is.numeric(x) || inherits(x, c("Date", "POSIXt", "integer64"))) return(as.character(x))
    salida <- as.character(x)
    salida[!is.na(x)] <- trimws(format(x[!is.na(x)], scientific = FALSE, digits = 17L, trim = TRUE))
    salida
  })
  datos
}

.dp_catalogo_valor <- function(claves, catalogo, clave, valor) {
  if (!all(c(clave, valor) %in% names(catalogo))) return(rep(NA_character_, length(claves)))
  grupos <- split(as.character(catalogo[[valor]]), catalogo[[clave]])
  unicos <- vapply(grupos, function(x) {
    valores <- unique(x[!is.na(x) & nzchar(x)])
    if (length(valores) == 1L) valores[[1L]] else NA_character_
  }, character(1))
  unname(unicos[match(claves, names(unicos))])
}

.dp_completar <- function(datos, campo, valor) {
  actual <- .dp_col(datos, campo)
  faltan <- is.na(actual) | !nzchar(trimws(actual))
  actual[faltan] <- valor[faltan]
  datos[[campo]] <- actual
  datos
}

# Normalización del ciclo del pedido ----

.dp_fecha_ciclo <- function(x) {
  x <- trimws(as.character(x))
  corta <- grepl("^[0-9]{2}-[0-9]{2}-[0-9]{2}$", x)
  x[corta] <- sub("^(..)-(..)-(..)$", "20\\3-\\2-\\1", x[corta])
  .dp_fecha(x)
}

.dp_nombre_sucursal <- function(codigo, nombre = rep(NA_character_, length(codigo))) {
  sucursales <- c("15" = "BACHUÉ", "20" = "MEDELLÍN", "26" = "POPAYÁN", "30" = "ARMENIA",
                  "32" = "ARENALES", "35" = "PEREIRA", "50" = "BUCARAMANGA", "55" = "HUILA")
  etiqueta <- unname(sucursales[sub("^0+", "", trimws(as.character(codigo)))])
  faltan <- is.na(etiqueta)
  etiqueta[faltan] <- trimws(nombre[faltan])
  etiqueta[!is.na(etiqueta) & (!nzchar(etiqueta) | grepl("^[0-9]+$", etiqueta))] <- NA_character_
  etiqueta
}

# Normaliza fechas y cantidades del ciclo, y descarta fechas reales posteriores al corte.
.dp_normalizar_ciclo <- function(d, lineas, corte, nombre) {
  if (is.null(d)) return(NULL)
  d$pedido_id <- .dp_id_pedido(d$CiaCod, d$PdcCod)
  llaves <- .prod_id(d$pedido_id, d$PdcLin)
  d <- d[!is.na(llaves) & llaves %in% .prod_id(lineas$pedido_id, lineas$PdcLin), , drop = FALSE]
  fechas <- names(d)[startsWith(names(d), "fecha_")]
  programables <- c("fecha_buque", "fecha_embarque_registrada", "fecha_cierre_puerto", "fecha_vencimiento")
  for (campo in fechas) {
    original <- .dp_fecha_ciclo(d[[campo]])
    d[[campo]] <- original
    if (!campo %in% programables) d[[campo]][which(original > corte)] <- NA
  }
  montos <- intersect(c("cantidad_asignada", "sacos_produccion", "sacos_despacho", "kg_despacho",
                        "kg_facturados", "sacos_operacion", "valor", "saldo"), names(d))
  for (campo in montos) d[[campo]] <- .dp_numero(d[[campo]])
  if ("kg_facturados" %in% names(d)) d$sacos_facturados_70 <- d$kg_facturados / 70
  if ("kg_despacho" %in% names(d)) {
    verificado <- !is.na(d$fecha_despacho) & !is.na(d$kg_despacho) & d$kg_despacho > 0
    d$sacos_despachados_70 <- ifelse(verificado, d$kg_despacho / 70, NA_real_)
  }
  if (nombre == "facturas_exterior") {
    d$anulada_al_corte <- ifelse(!is.na(d$fecha_anulacion), TRUE, NA)
  }
  d$registro_id <- seq_len(nrow(d))
  llave <- switch(nombre, lotes = c("sucursal", "lote"),
                  embarques = c("anio_embarque", "consecutivo"),
                  facturas_exterior = c("prefijo", "factura"),
                  cartera_pedidos = c("tipo", "factura", "PerCod", "fecha_cartera"),
                  c("prefijo", "factura", "sucursal", "lote"))
  campos <- d[c("pedido_id", "PdcLin", llave)]
  d$clave_repetida <- duplicated(campos) | duplicated(campos, fromLast = TRUE)
  d$clave_incompleta <- Reduce(`|`, lapply(campos, function(x) is.na(x) | !nzchar(trimws(x))))
  d
}

# Reúne en una sola tabla los eventos fechados del ciclo del pedido.
.dp_eventos_ciclo <- function(tablas) {
  eventos <- function(d, campo, etapa, fuente, tipo = "registrado") {
    if (is.null(d) || !campo %in% names(d)) return(NULL)
    filas <- which(!is.na(d[[campo]]))
    data.frame(pedido_id = d$pedido_id[filas], PdcLin = .dp_col(d, "PdcLin")[filas], fecha = d[[campo]][filas],
               etapa = rep(etapa, length(filas)), fuente = rep(fuente, length(filas)),
               campo = rep(campo, length(filas)),
               tipo = rep(tipo, length(filas)),
               registro_id = as.character(.dp_col(d, if (fuente == "margenes") "margen_id" else "registro_id")[filas]))
  }
  d <- do.call(rbind, list(
    eventos(tablas$pedidos, "fecha_creacion", "creacion", "pedidos"),
    eventos(tablas$pedidos, "fecha_cierre_comercial", "cierre_comercial", "pedidos"),
    eventos(tablas$lineas_pedido, "fecha_embarque_linea", "embarque_programado", "lineas_pedido", "programado"),
    eventos(tablas$lineas_pedido, "fecha_estimada", "fecha_estimada_linea", "lineas_pedido", "programado"),
    eventos(tablas$lotes, "fecha_asignacion", "asignacion", "lotes"),
    eventos(tablas$lotes, "fecha_produccion", "produccion", "lotes"),
    eventos(tablas$lotes, "fecha_despacho", "despacho", "lotes"),
    eventos(tablas$embarques, "fecha_cierre_puerto", "fecha_cierre_puerto", "embarques", "referencia"),
    eventos(tablas$embarques, "fecha_envio_confirmacion", "envio_confirmacion", "embarques"),
    eventos(tablas$embarques, "fecha_zarpe_efectivo", "zarpe_efectivo", "embarques"),
    eventos(tablas$embarques, "fecha_bl", "fecha_bl", "embarques"),
    eventos(tablas$embarques, "fecha_buque", "fecha_buque", "embarques", "referencia"),
    eventos(tablas$embarques, "fecha_embarque_registrada", "embarque_registrado", "embarques", "referencia"),
    eventos(tablas$embarques, "fecha_envio_documentos", "envio_documentos", "embarques"),
    eventos(tablas$embarques, "fecha_entrega_documentos", "entrega_documentos", "embarques"),
    eventos(tablas$embarques, "fecha_pago_registrada", "pago_registrado", "embarques"),
    eventos(tablas$facturas_nacionales_lotes, "fecha_factura", "facturacion", "facturas_nacionales_lotes"),
    eventos(tablas$facturas_exterior, "fecha_envio_documentos", "envio_documentos", "facturas_exterior"),
    eventos(tablas$facturas_exterior, "fecha_entrega_documentos", "entrega_documentos", "facturas_exterior"),
    eventos(tablas$facturas_exterior, "fecha_factura", "facturacion", "facturas_exterior"),
    eventos(tablas$facturas_exterior, "fecha_anulacion", "anulacion_factura", "facturas_exterior"),
    eventos(tablas$facturas_exterior, "fecha_contabilizacion", "contabilizacion", "facturas_exterior"),
    eventos(tablas$cartera_pedidos, "fecha_cartera", "cartera", "cartera_pedidos"),
    eventos(tablas$margenes, "periodo_pyg", "periodo_pyg", "margenes", "referencia"),
    eventos(tablas$margenes, "fecha", "referencia_factura_pyg", "margenes", "referencia")
  ))
  d <- d[order(d$pedido_id, d$fecha, d$etapa), , drop = FALSE]
  d$evento_id <- seq_len(nrow(d))
  d
}

.prod_dimension <- function(datos, dimension) {
  datos$codigo <- datos[[dimension]]
  datos$descripcion <- datos[[paste0(dimension, "_nombre")]]
  datos$item <- .prod_id(datos$CiaCod, datos$codigo)
  datos
}

# Resume el catálogo de productos y marca los códigos con descripciones distintas.
.prod_catalogo <- function(datos, corte) {
  identificados <- datos[!is.na(datos$item), , drop = FALSE]
  grupos <- split(identificados, identificados$item)
  filas <- lapply(grupos, function(x) {
    nombres <- sort(unique(x$descripcion[!is.na(x$descripcion)]))
    data.frame(item = x$item[1L], CiaCod = x$CiaCod[1L], codigo = x$codigo[1L],
               nombre = if (length(nombres) == 1L) nombres else NA_character_,
               descripciones = paste(nombres, collapse = " | "), conflicto = length(nombres) > 1L,
               linea_negocio = "20000", fuente = paste(sort(unique(x$fuente)), collapse = ", "),
               corte = rep(as.character(corte)[1L], 1L))
  })
  if (!length(filas)) {
    return(data.frame(item = character(), CiaCod = character(), codigo = character(), nombre = character(),
                      descripciones = character(), conflicto = logical(), linea_negocio = character(),
                      fuente = character(), corte = character()))
  }
  do.call(rbind, filas)
}

.prod_contar <- function(x) length(unique(x[!is.na(x) & nzchar(x)]))

# Margen total en COP del consolidado PyG por lote ----

.dp_clave_pyg <- function(x) {
  x <- trimws(as.character(x))
  numericos <- which(grepl("^[0-9]+([.]0+)?$", x))
  x[numericos] <- sub("^0+(?=[0-9])", "", sub("[.]0+$", "", x[numericos]), perl = TRUE)
  x[!nzchar(x)] <- NA_character_
  x
}

.PYG_GASTOS_COMERCIALES <- c("FLETES", "GASTOS_PUERTO", "PROVISION_GTOS_PTO", "PROVISION_ESCOLTA",
                             "GASTOS_EMPAQUE", "CONTRIBUCION", "SEGUROS", "REGISTRO_BNA", "PESOS_COMISION_AGEN",
                             "PESOS_COMIS_VENDED_AG", "OTROS_COSTOS")
.PYG_GASTOS_FINANCIEROS <- c("INTERESES_PREF", "GASTOS_OF_PPAL", "CUATRO_MIL")

.dp_excel_pyg <- function(ruta) {
  hojas <- readxl::excel_sheets(ruta)
  bases <- hojas[grepl("^BASE( [0-9]{4})?$", hojas, ignore.case = TRUE)]
  if (length(bases) == 0L) stop("El archivo PyG debe contener una hoja BASE o BASE AAAA.")
  base <- sort(bases, decreasing = TRUE)[1L]
  as.data.frame(readxl::read_excel(ruta, sheet = base))
}

# Normaliza el PyG de la línea 20000 y lo vincula con pedidos de cabecera única.
.dp_margenes_pyg <- function(pyg, pedidos, corte) {
  campos <- c("LINNEG", "CLIENTE", "PED_SISTEMA", "SUCURSAL", "LOTE", "FACTURA", "FECFACTURA", "MNFCC")
  if (!is.data.frame(pyg)) stop("El PyG no contiene una tabla.")
  names(pyg) <- toupper(trimws(names(pyg)))
  equivalencias <- c(MNFCC = "MARGEN", LINNEG = "LIN_NEG", FECFACTURA = "FEC_FACTURA", SACOS70 = "SS_70_KLS")
  for (nombre in names(equivalencias)) {
    alterno <- equivalencias[[nombre]]
    if (!nombre %in% names(pyg) && alterno %in% names(pyg)) pyg[[nombre]] <- pyg[[alterno]]
  }
  if (!all(campos %in% names(pyg))) {
    message("Columnas que faltan en el PyG: ", paste(setdiff(campos, names(pyg)), collapse = ", "), ".")
    stop("El PyG no contiene los campos requeridos.")
  }
  importes <- c("VR_FACTURA_COMER", "LLAM_MARG_COMER", "COSTO_VENTAS_COMER",
                .PYG_GASTOS_COMERCIALES, .PYG_GASTOS_FINANCIEROS)
  opcionales <- c("SACOS70", "KILOS", "TASA_FACT", "OBS", "MARCA", "FECHA_CORTE_ARCHIVO", "ANOMES_FACT", importes)
  campos <- c(campos, intersect(opcionales, names(pyg)))
  d <- pyg[which(.dp_clave_pyg(pyg$LINNEG) == "20000"), campos, drop = FALSE]
  total <- nrow(d)
  d$fecha <- .dp_fecha(as.character(d$FECFACTURA))
  d <- d[which(d$fecha <= corte), , drop = FALSE]
  # El número de pedido debe identificar una cabecera única dentro del mismo cliente.
  llaves <- .prod_id(.dp_clave_pyg(pedidos$PerCod), .dp_clave_pyg(pedidos$PdcCod))
  ambigua <- duplicated(llaves) | duplicated(llaves, fromLast = TRUE)
  clave_pyg <- .prod_id(.dp_clave_pyg(d$CLIENTE), .dp_clave_pyg(d$PED_SISTEMA))
  indice <- match(clave_pyg, llaves)
  indice[is.na(clave_pyg)] <- NA_integer_
  validos <- which(!is.na(indice) & !ambigua[indice])
  d <- d[validos, , drop = FALSE]
  indice <- indice[validos]
  clave <- c("SUCURSAL", "LOTE", "FACTURA", "CLIENTE", "PED_SISTEMA")
  # El PyG puede traer varias filas por lote. Se excluyen las claves repetidas hasta confirmar su grano.
  claves_lote <- as.data.frame(lapply(d[clave], .dp_clave_pyg))
  completos <- stats::complete.cases(claves_lote)
  unicos <- completos & !duplicated(claves_lote) & !duplicated(claves_lote, fromLast = TRUE)
  d <- d[unicos, , drop = FALSE]
  indice <- indice[unicos]
  if (length(validos) != total || any(!unicos)) {
    message("PyG: se omitieron filas sin fecha de corte aplicable o sin vínculo único.")
  }
  monto <- suppressWarnings(as.numeric(as.character(d$MNFCC)))
  monto[!is.finite(monto)] <- NA_real_
  sacos <- .dp_numero(trimws(as.character(.dp_col(d, "SACOS70"))))
  kilos <- .dp_numero(trimws(as.character(.dp_col(d, "KILOS"))))
  sacos[is.na(sacos)] <- kilos[is.na(sacos)] / 70
  partidas <- as.data.frame(stats::setNames(lapply(importes, function(campo) {
    .dp_numero(trimws(as.character(.dp_col(d, campo))))
  }), importes))
  gastos_comerciales <- rowSums(partidas[.PYG_GASTOS_COMERCIALES])
  gastos_financieros <- rowSums(partidas[.PYG_GASTOS_FINANCIEROS])
  ingresos <- partidas$VR_FACTURA_COMER + partidas$LLAM_MARG_COMER
  costos <- partidas$COSTO_VENTAS_COMER + gastos_comerciales + gastos_financieros
  calculado <- ingresos - costos
  tasa <- .dp_numero(trimws(as.character(.dp_col(d, "TASA_FACT"))))
  libras <- ifelse(is.finite(kilos) & kilos > 0, kilos / 0.45359237, NA_real_)
  margen_usd <- ifelse(is.finite(tasa) & tasa > 0, monto / tasa, NA_real_)
  anomes <- trimws(as.character(.dp_col(d, "ANOMES_FACT")))
  periodo_factura <- .dp_periodo(substr(anomes, 1L, 4L), substr(anomes, 5L, 6L))
  periodo_factura[!grepl("^[0-9]{6}$", anomes)] <- NA_character_
  resultado <- data.frame(margen_id = seq_len(nrow(d)), pedido_id = pedidos$pedido_id[indice],
    PerCod = pedidos$PerCod[indice], sucursal = d$SUCURSAL, lote = d$LOTE, factura = d$FACTURA, fecha = d$fecha,
    MNFCC = monto, sacos_cierre_70 = sacos, kilos_pyg = kilos, tasa_factura = tasa, libras_pyg = libras,
    ingresos_cop = ingresos, costos_cop = costos, gastos_comerciales_cop = gastos_comerciales,
    gastos_financieros_cop = gastos_financieros, mnfcc_calculado_cop = calculado,
    diferencia_mnfcc_cop = calculado - monto, mnfcc_usd = margen_usd,
    mcff_centavos_usd_lb = 100 * margen_usd / libras, observacion_pyg = .dp_col(d, "OBS"),
    marca_pyg = .dp_col(d, "MARCA"),
    periodo_pyg = .dp_fecha(as.character(.dp_col(d, "FECHA_CORTE_ARCHIVO"))),
    periodo_factura_pyg = periodo_factura)
  cbind(resultado, partidas)
}

# Flujo secuencial del ETL ----

EjecutarDataPrep <- function(corte = as.Date(Sys.time(), tz = "America/Bogota"),
                             raiz = ".", consulta = racafeBD::ConsultaSistema,
                             ruta_pyg = Sys.getenv("CRM_PYG_LOTE_RDS"), publicar_connect = FALSE,
                             cargar_pyg = racafeBD::CargarDatos,
                             ruta_pyg_excel = Sys.getenv("CRM_PYG_LOTE_XLSX"),
                             ruta_lotes_productos = Sys.getenv("CRM_LOTES_PRODUCTOS_CSV")) {
  ## Configuración del corte ----
  fecha_corte <- .dp_fecha(as.character(corte))
  if (length(fecha_corte) != 1L || is.na(fecha_corte) || !identical(as.character(fecha_corte), as.character(corte))) {
    stop("Indique una fecha de corte YYYY-MM-DD.", call. = FALSE)
  }

  leer <- function(sql) .dp_resultado_sql(consulta, sql)
  fecha_sql <- format(fecha_corte + 1, "%Y%m%d")
  limite <- paste0("(pd.PdcFecCre IS NULL OR pd.PdcFecCre < CONVERT(date, '", fecha_sql, "', 112))")
  enlace <- "p1.CiaCod = pd.CiaCod AND p1.PdcCod = pd.PdcCod"

  ## Catálogos y tablas de homologación ----
  # Los catálogos pertenecen a SysCafe y no alteran la granularidad de los hechos.
  sql <- c(personas = "SELECT PerCod, PerRazSoc FROM NPERSONA",
           clientes = "SELECT CliNit, CiuExtCod, CliCont, CliTel, CliConCom, CliTelCom, CliEmlCom FROM NCLIENTE",
           ciudades = "SELECT CiuExtCod, CiuExtNom, PaiExtCod FROM NCIUEXT",
           paises = "SELECT * FROM NPAISES",
           puertos = "SELECT PaiCod, PueCod, PueNom FROM NPUERTOS",
           marcas = "SELECT MrcCod, MrcNom FROM NMARCAS",
           productos = "SELECT CiaCod, LinProCod, LinProNom FROM NTIPPROD",
           negocios = "SELECT CiaCod, LinNegCod, LinNegNom FROM NLINEANE WHERE LinNegCod = 20000",
           unidades = "SELECT UMeCod, UMeNom, UMeFac, UMeSgl FROM NUNIMEDI",
           preparaciones = "SELECT CodPre, NomPre, MrcCla FROM NPREPARA",
           pagos = "SELECT ForPagCod, ForPagNom, ForPagFrf, ForPagPlz FROM NFORPAG")
  catalogos <- lapply(sql, leer)
  esquema <- tryCatch(names(leer("SELECT * FROM NNOMCOM WHERE 1 = 0")), error = function(e) character())
  tabla_nombres <- if (all(c("MCCod", "MCNom") %in% esquema)) "NNOMCOM" else "NMARCOM"
  catalogos$nombres <- leer(paste("SELECT MCCod, MCNom FROM", tabla_nombres))
  paises <- catalogos$paises
  paises$iso2 <- toupper(trimws(paises$PaiSglDian))
  paises$iso2[!is.na(paises$iso2) & !grepl("^[A-Z]{2}$", paises$iso2)] <- NA_character_

  ## Extracción de pedidos y tablas individuales ----
  ofertas <- leer(paste("SELECT CiaCod, OffLisFec, OffLisSec, OffLisSac, OffLisCal, OffLisEmb, OffLisPre, OffLisNot",
                        "FROM EXPOFFLL WHERE CiaCod = 10 AND OffLisFec < CONVERT(date,",
                        paste0("'", fecha_sql, "', 112)")))
  fechas_oferta <- .dp_fecha(ofertas$OffLisFec)
  vigentes <- which(!is.na(fechas_oferta) & fechas_oferta <= fecha_corte & ofertas$CiaCod == "10")
  ofertas <- unique(data.frame(CiaCod = ofertas$CiaCod[vigentes], fecha = fechas_oferta[vigentes],
                               secuencia = ofertas$OffLisSec[vigentes], sacos = .dp_numero(ofertas$OffLisSac[vigentes]),
                               calidad = trimws(ofertas$OffLisCal[vigentes]),
                               embarque = trimws(ofertas$OffLisEmb[vigentes]),
                               precio = trimws(ofertas$OffLisPre[vigentes]),
                               notas = trimws(ofertas$OffLisNot[vigentes])))

  pedidos <- leer(paste("SELECT pd.* FROM EXPPEDID pd WHERE", limite,
                        "AND EXISTS (SELECT 1 FROM EXPPEDI1 p1 WHERE", enlace, "AND p1.LinNegCod = 20000)"))
  lineas <- leer(paste("SELECT p1.* FROM EXPPEDI1 p1 WHERE p1.LinNegCod = 20000",
                       "AND EXISTS (SELECT 1 FROM EXPPEDID pd WHERE", enlace, "AND", paste0(limite, ")")))
  desde_linea <- function(compania, pedido, linea) {
    paste("EXISTS (SELECT 1 FROM EXPPEDI1 p1 INNER JOIN EXPPEDID pd",
          "ON pd.CiaCod = p1.CiaCod AND pd.PdcCod = p1.PdcCod",
          "WHERE p1.LinNegCod = 20000 AND", limite,
          "AND p1.CiaCod =", compania, "AND p1.PdcCod =", pedido, "AND p1.PdcLin =", paste0(linea, ")"))
  }
  exterior <- paste(desde_linea("h.CiaCod", "h.PdcCod", "h.PdcLin"),
                    "AND h.FctFec < CONVERT(date,", paste0("'", fecha_sql, "', 112)"))
  lote_en_linea <- function(cabecera) {
    paste("EXISTS (SELECT 1 FROM EXPCUALO l WHERE l.CiaCod = d.CiaCod",
          "AND l.CLSucCod = d.FctSucCod AND l.CLLotCod = d.FctLot",
          paste0("AND l.CLPdcCod = ", cabecera, ".PdcCod AND l.CLPdcLin = ", cabecera, ".PdcLin)"))
  }
  nacional <- paste("FROM FCTFACN1 d LEFT JOIN FCTFACNA h ON d.CiaCod = h.CiaCod",
                    "AND d.FcnPrf = h.FcnPrf AND d.FcnNum = h.FcnNum",
                    "WHERE", desde_linea("d.CiaCod", "d.PdcCod", "d.PdcLin"),
                    "AND (h.FcnFec IS NULL OR h.FcnFec < CONVERT(date,", paste0("'", fecha_sql, "', 112))"))
  consultas <- list(
    lotes = paste("SELECT l.CiaCod, l.CLPdcCod AS PdcCod, l.CLPdcLin AS PdcLin,",
                  "l.CLSucCod AS sucursal, l.CLSucNom AS sucursal_nombre, l.CLLotCod AS lote,",
                  "l.CLLotFec AS fecha_asignacion, l.CLLotCan AS cantidad_asignada,",
                  "l.CLLotFecPr AS fecha_produccion, l.CLLotSacPr AS sacos_produccion, l.CLLotFchDe AS fecha_despacho,",
                  "l.CLLotTKilD AS kg_despacho, l.CLLotSacDe AS sacos_despacho, l.CLLotEst AS estado,",
                  "l.CLIDeCod AS instruccion_despacho, l.CLFecEnvFa AS fecha_envio_factura",
                  "FROM EXPCUALO l WHERE", desde_linea("l.CiaCod", "l.CLPdcCod", "l.CLPdcLin")),
    embarques = paste("SELECT e.*, e.CEPdcCod AS PdcCod, e.CEPdcLin AS PdcLin,",
      "e.CEAnoEmb AS anio_embarque, e.CECns AS consecutivo, e.CEIdSuc AS sucursal,",
      "e.CEPdcFecEm AS fecha_embarque_registrada, e.CEPdcFecBu AS fecha_buque, e.CECnfEmb AS confirmacion,",
      "e.CECodPre AS preparacion_codigo, e.CEPdcEstEm AS estado, e.CEBuqNom AS buque,",
      "e.CENavNom AS naviera, e.CELMaNom AS linea_maritima, e.CEPdcResNr AS reserva, e.CEAgente AS agente_carga,",
      "e.CELotes AS lotes_registrados, e.CEInsDes AS instruccion_despacho, e.CESacDes AS sacos_operacion,",
      "e.CEPueNomOr AS puerto_origen, e.CEPueNomDt AS puerto_destino, e.CEPaiNomDt AS pais_destino,",
      "e.CEPdcFecCi AS fecha_cierre_puerto, e.CEFecEnvCe AS fecha_envio_confirmacion,",
      "e.CENumFac AS factura_referenciada, e.CECurrier AS mensajeria, e.CEGuia AS guia,",
      "e.CEFecEnvFa AS fecha_envio_documentos, e.CEFecEntFa AS fecha_entrega_documentos,",
      "e.CEFecPago AS fecha_pago_registrada, e.CEFacPag AS referencia_pago",
      "FROM EXPCUAEM e WHERE", desde_linea("e.CiaCod", "e.CEPdcCod", "e.CEPdcLin")),
    facturas_exterior = paste("SELECT h.*, h.FctPrf AS prefijo, h.FctNum AS factura,",
      "h.FctFec AS fecha_factura, h.FctFecAnu AS fecha_anulacion, h.FctEtd AS estado, h.FctEtdCtb AS estado_contable,",
      "h.FctKil AS kg_facturados, h.FctVal AS valor, h.FctSal AS saldo, h.FctFecVto AS fecha_vencimiento,",
      "h.FctFecEnv AS fecha_envio_documentos, h.FctFecEntD AS fecha_entrega_documentos,",
      "h.FctGuiEnv AS guia, h.FctFecCtbS AS fecha_contabilizacion FROM FCTFACCA h WHERE", exterior),
    facturas_exterior_lotes = paste("SELECT d.*, h.PdcCod, h.PdcLin, h.FctPrf AS prefijo, h.FctNum AS factura,",
      "d.FctSucCod AS sucursal, d.FctLot AS lote, d.FctKilLot AS kg_facturados,",
      "d.FctValLot AS valor, d.FctLotAnu AS lote_anulado, d.DXNumCie AS numero_cierre, d.DxAno AS anio_cierre",
      "FROM FCTFACCA h INNER JOIN FCTFACC2 d ON d.CiaCod = h.CiaCod AND d.FctNum = h.FctNum",
      "WHERE NOT EXISTS (SELECT 1 FROM FCTFACCA otra WHERE otra.CiaCod = h.CiaCod AND otra.FctNum = h.FctNum",
      "AND (otra.FctPrf IS NULL OR otra.FctPrf <> h.FctPrf OR otra.PdcCod IS NULL OR otra.PdcCod <> h.PdcCod))",
      "AND (NOT EXISTS (SELECT 1 FROM FCTFACCA otra WHERE otra.CiaCod = h.CiaCod AND otra.FctNum = h.FctNum",
      "GROUP BY otra.CiaCod, otra.FctNum HAVING COUNT(*) > 1) OR (", lote_en_linea("h"),
      "AND NOT EXISTS (SELECT 1 FROM FCTFACCA otra WHERE otra.CiaCod = h.CiaCod AND otra.FctNum = h.FctNum",
      "AND otra.PdcLin <> h.PdcLin AND", paste0(lote_en_linea("otra"), "))) AND"), exterior),
    facturas_nacionales_lotes = paste("SELECT d.CiaCod, d.PdcCod, d.PdcLin, d.FcnPrf AS prefijo, d.FcnNum AS factura,",
      "d.FcnLot AS lote, d.FcnSucCod AS sucursal, d.FcnKilLot AS kg_facturados, d.FcnValLot AS valor,",
      "d.FcnLotAnu AS lote_anulado, h.FcnFec AS fecha_factura, h.FcnEtd AS estado", nacional),
    cartera_pedidos = paste("SELECT c.CiaCod, c.TCEPdcRef AS PdcCod, c.TCEPdcLin AS PdcLin,",
                            "c.TCEFctNum AS factura, c.TCETip AS tipo, c.PerCod, c.TCEFch AS fecha_cartera,",
                            "c.TCEFchVto AS fecha_vencimiento, c.TCETot AS valor, c.TCESal AS saldo,",
                            "c.TCECupMda AS codigo_moneda, c.TCESgl AS moneda, c.TCEEst AS estado",
                            "FROM TESHCARE c WHERE c.LinNegCod = 20000 AND",
                            desde_linea("c.CiaCod", "c.TCEPdcRef", "c.TCEPdcLin"),
                            "AND EXISTS (SELECT 1 FROM EXPPEDID p WHERE p.CiaCod = c.CiaCod AND p.PdcCod = c.TCEPdcRef",
                            "AND p.CliNit = c.PerCod) AND c.TCEFch < CONVERT(date,", paste0("'", fecha_sql, "', 112)")))
  ciclo <- lapply(names(consultas), function(nombre) {
    tryCatch(leer(consultas[[nombre]]), error = function(e) {
      message("Fuente del ciclo no disponible: ", nombre)
      NULL
    })
  })
  names(ciclo) <- names(consultas)

  ## Homologación de pedidos, líneas y unidades ----
  ids <- unique(c(catalogos$clientes$CliNit, pedidos$CliNit))
  ids <- ids[!is.na(ids) & nzchar(ids)]
  nombre <- .dp_catalogo_valor(ids, catalogos$personas, "PerCod", "PerRazSoc")
  ciudad <- .dp_catalogo_valor(ids, catalogos$clientes, "CliNit", "CiuExtCod")
  codigo_pais <- .dp_catalogo_valor(ciudad, catalogos$ciudades, "CiuExtCod", "PaiExtCod")
  clientes <- data.frame(PerCod = ids, PerRazSoc = nombre, CiuExtCod = ciudad, PaiCod = codigo_pais,
                         Pais = .dp_catalogo_valor(codigo_pais, paises, "PaiCod", "PaiNom"),
                         ISO2 = .dp_catalogo_valor(codigo_pais, paises, "PaiCod", "iso2"))
  clientes$CiuExtNom <- .dp_catalogo_valor(ciudad, catalogos$ciudades, "CiuExtCod", "CiuExtNom")
  for (campo in c("CliCont", "CliTel", "CliConCom", "CliTelCom", "CliEmlCom")) {
    clientes[[campo]] <- .dp_catalogo_valor(ids, catalogos$clientes, "CliNit", campo)
  }
  for (campo in c("ForPagNom", "ForPagFrf", "ForPagPlz")) {
    etiqueta <- .dp_catalogo_valor(.dp_col(pedidos, "ForPagCod"), catalogos$pagos, "ForPagCod", campo)
    pedidos <- .dp_completar(pedidos, campo, etiqueta)
  }
  lineas <- .dp_completar(lineas, "MCCod", .dp_col(lineas, "NomComCod"))
  lineas <- .dp_completar(lineas, "MrcNom",
                          .dp_catalogo_valor(.dp_col(lineas, "MrcCod"), catalogos$marcas, "MrcCod", "MrcNom"))
  lineas <- .dp_completar(lineas, "MCNom",
                          .dp_catalogo_valor(lineas$MCCod, catalogos$nombres, "MCCod", "MCNom"))
  for (campo in c("productos", "negocios")) {
    cat <- catalogos[[campo]]
    codigo <- if (campo == "productos") "LinProCod" else "LinNegCod"
    etiqueta <- paste0(sub("Cod$", "", codigo), "Nom")
    cat$llave <- .prod_id(cat$CiaCod, cat[[codigo]])
    llave <- .prod_id(lineas$CiaCod, .dp_col(lineas, codigo))
    lineas <- .dp_completar(lineas, etiqueta, .dp_catalogo_valor(llave, cat, "llave", etiqueta))
  }
  puertos <- catalogos$puertos
  puertos$llave <- .prod_id(puertos$PaiCod, puertos$PueCod)
  for (lado in c("Ori", "Dtn")) {
    pais <- .dp_col(lineas, paste0("PaiCod", lado))
    puerto <- .dp_col(lineas, paste0("PueCod", lado))
    lineas <- .dp_completar(lineas, paste0("Pais", lado), .dp_catalogo_valor(pais, paises, "PaiCod", "PaiNom"))
    lineas <- .dp_completar(lineas, paste0("ISO2", lado), .dp_catalogo_valor(pais, paises, "PaiCod", "iso2"))
    lineas <- .dp_completar(lineas, paste0("Puerto", lado),
                            .dp_catalogo_valor(.prod_id(pais, puerto), puertos, "llave", "PueNom"))
  }
  unidades_raw <- catalogos$unidades
  ids_unidad <- unique(unidades_raw$UMeCod[!is.na(unidades_raw$UMeCod)])
  siglas <- .dp_catalogo_valor(ids_unidad, unidades_raw, "UMeCod", "UMeSgl")
  nombres <- .dp_catalogo_valor(ids_unidad, unidades_raw, "UMeCod", "UMeNom")
  kg <- .dp_catalogo_valor(ids_unidad, unidades_raw, "UMeCod", "UMeFac")
  # La unidad de sacos procede del catálogo. El factor kg no implica un peso universal por saco.
  saco <- toupper(trimws(siglas)) %in% c("SAC", "SACO", "SACOS") |
    grepl("^SACOS?([[:space:]]|$)", toupper(trimws(nombres)))
  unidades <- data.frame(UMeCod = ids_unidad, UMeNom = nombres, UMeSgl = siglas,
                         KgPorUnidad = kg, SacosPorUnidad = ifelse(saco, "1", NA_character_))
  raw_pedidos <- pedidos
  raw_lineas <- lineas
  raw_clientes <- clientes
  raw_unidades <- unidades

  ## Consolidación de la base analítica ----
  .dp_clave(raw_pedidos, c("CiaCod", "PdcCod"), "pedidos")
  .dp_clave(raw_lineas, c("CiaCod", "PdcCod", "PdcLin"), "lineas")
  .dp_clave(raw_clientes, "PerCod", "clientes")
  if (anyNA(raw_lineas$LinNegCod) || any(!grepl("^[0-9]+$", raw_lineas$LinNegCod))) {
    stop("El código original de línea falta o es inválido en lineas.csv.", call. = FALSE)
  }
  cabecera_id <- .dp_id_pedido(raw_pedidos$CiaCod, raw_pedidos$PdcCod)
  lineas <- raw_lineas[raw_lineas$LinNegCod == "20000", , drop = FALSE]
  linea_id <- .dp_id_pedido(lineas$CiaCod, lineas$PdcCod)
  if (any(!linea_id %in% cabecera_id)) stop("Hay líneas 20000 sin cabecera.", call. = FALSE)
  cab <- raw_pedidos[cabecera_id %in% linea_id, , drop = FALSE]
  pedido_id <- cabecera_id[cabecera_id %in% linea_id]
  if (anyNA(cab$CliNit) || any(!cab$CliNit %in% raw_clientes$PerCod)) {
    stop("Hay pedidos 20000 sin PerCod verificable en clientes.csv.", call. = FALSE)
  }
  fecha <- .dp_fecha(cab$PdcFecCre)
  if (any(fecha > fecha_corte, na.rm = TRUE)) stop("Hay pedidos 20000 creados después del corte.", call. = FALSE)
  periodo <- .dp_periodo(.dp_col(cab, "PdcAnoEmb"), .dp_col(cab, "PdcMesEmb"))
  fact_pedidos <- data.frame(pedido_id, CiaCod = cab$CiaCod, PdcCod = cab$PdcCod, PerCod = cab$CliNit,
                             fecha_creacion = fecha, fecha_creacion_original = cab$PdcFecCre,
                             estado_original = .dp_col(cab, "PdcEst"), periodo_cabecera = periodo)
  fact_pedidos$cantidad_cabecera <- .dp_numero(.dp_col(cab, "PdcCanTot"))
  fact_pedidos$unidad_cabecera <- .dp_col(cab, "UMeCod")
  unidad <- .dp_col(lineas, "UMeCod")
  falta_unidad <- is.na(unidad)
  unidad[falta_unidad] <- .dp_col(cab, "UMeCod")[match(linea_id[falta_unidad], pedido_id)]
  origen_unidad <- ifelse(is.na(unidad), NA_character_, ifelse(falta_unidad, "cabecera", "linea"))
  cantidad <- .dp_numero(lineas$PdcCan)
  factor_kg <- factor_sacos <- rep(NA_real_, length(unidad))
  if (is.null(raw_unidades)) raw_unidades <- data.frame(UMeCod = character())
  .dp_clave(raw_unidades, "UMeCod", "unidades")
  dim_unidades <- data.frame(UMeCod = raw_unidades$UMeCod,
                             nombre = raw_unidades$UMeNom, sigla = raw_unidades$UMeSgl,
                             factor_kg = .dp_numero(.dp_col(raw_unidades, "KgPorUnidad")),
                             factor_sacos = .dp_numero(.dp_col(raw_unidades, "SacosPorUnidad")))
  if (nrow(dim_unidades)) {
    indice <- match(unidad, raw_unidades$UMeCod)
    factor_kg <- dim_unidades$factor_kg[indice]
    factor_sacos <- dim_unidades$factor_sacos[indice]
    if (any(c(factor_kg, factor_sacos) <= 0, na.rm = TRUE)) stop("Factor de unidad no positivo.", call. = FALSE)
  }
  kg <- cantidad * factor_kg
  sacos <- cantidad * factor_sacos
  fecha_embarque <- .dp_col(lineas, "PdcFecEmb")
  valor <- .dp_numero(.dp_col(lineas, "ValorLinea"))
  moneda <- .dp_col(lineas, "MonedaLinea")
  valor[is.na(moneda) | !grepl("^[A-Z]{3}$", moneda)] <- NA_real_
  moneda[is.na(valor)] <- NA_character_
  preparacion_codigo <- trimws(.dp_col(lineas, "PdcPrep"))
  embarques <- ciclo$embarques
  if (is.null(embarques)) embarques <- data.frame(CiaCod = character(), PdcCod = character(), PdcLin = character())
  clave_embarque <- .prod_id(.dp_id_pedido(embarques$CiaCod, embarques$PdcCod), embarques$PdcLin)
  preparacion_embarque <- trimws(.dp_col(embarques, "preparacion_codigo"))
  preparacion_embarque[which(preparacion_embarque == "0")] <- NA_character_
  catalogo_embarque <- data.frame(clave = clave_embarque, preparacion = preparacion_embarque)
  falta_preparacion <- is.na(preparacion_codigo) | preparacion_codigo %in% c("", "0")
  preparacion_codigo[falta_preparacion] <- .dp_catalogo_valor(.prod_id(linea_id, lineas$PdcLin),
    catalogo_embarque, "clave", "preparacion")[falta_preparacion]
  preparacion <- .dp_catalogo_valor(preparacion_codigo, catalogos$preparaciones, "CodPre", "NomPre")
  texto <- which(is.na(preparacion) & grepl("[[:alpha:]]", preparacion_codigo))
  preparacion[texto] <- preparacion_codigo[texto]
  fact_lineas <- data.frame(pedido_id = linea_id, PdcLin = lineas$PdcLin, LinNegCod = lineas$LinNegCod,
                            cantidad_original = lineas$PdcCan, cantidad, UMeCod = unidad,
                            origen_unidad = as.character(origen_unidad), factor_kg, factor_sacos, kg, sacos,
                            unidad_presentacion = .dp_catalogo_valor(unidad, raw_unidades, "UMeCod", "UMeNom"),
                            preparacion_codigo, preparacion,
                            valor, moneda,
                            fecha_embarque_original = fecha_embarque, fecha_embarque_linea = .dp_fecha(fecha_embarque),
                            LinProCod = .dp_col(lineas, "LinProCod"), MCCod = .dp_col(lineas, "MCCod"),
                            MrcCod = .dp_col(lineas, "MrcCod"), PaiCodDtn = .dp_col(lineas, "PaiCodDtn"),
                            PaiCodOri = .dp_col(lineas, "PaiCodOri"), PueCodDtn = .dp_col(lineas, "PueCodDtn"),
                            PueCodOri = .dp_col(lineas, "PueCodOri"),
                            producto_homologado = rep(NA_character_, nrow(lineas)))
  for (campo in c("ProCod", "ProNom")) {
    origen <- match(tolower(campo), tolower(names(lineas)))
    if (!is.na(origen)) fact_lineas[[campo]] <- lineas[[origen]]
  }
  for (campo in c("ForPagCod", "ForPagNom", "ForPagFrf", "ForPagPlz", "PdcUsu", "PdcCntCli",
                  "PdcLotNyc", "PcLotNyc", "PdcPrePes", "PdcBasMes", "PdcSig", "PdcPtos", "PdcVtaNal")) {
    fact_pedidos[[campo]] <- .dp_col(cab, campo)
  }
  signo <- .dp_col(cab, "PdcSig")
  puntos <- .dp_numero(.dp_col(cab, "PdcPtos"))
  fact_pedidos$diferencial_venta <- ifelse(signo == "+", puntos, ifelse(signo == "-", -puntos,
    ifelse(!is.na(signo) & trimws(signo) == "", 0, NA_real_)))
  etiquetas <- c("LinNegNom", "LinProNom", "MrcNom", "MCNom", "PaisDtn", "ISO2Dtn", "PuertoDtn",
                 "PaisOri", "ISO2Ori", "PuertoOri")
  for (campo in etiquetas) fact_lineas[[campo]] <- .dp_col(lineas, campo)
  fact_pedidos$kg <- .dp_agregar(linea_id, kg, pedido_id)
  fact_pedidos$sacos <- .dp_agregar(linea_id, sacos, pedido_id)
  monedas <- split(moneda, linea_id)
  moneda_pedido <- vapply(monedas, function(x) {
    if (anyNA(x) || length(unique(x)) != 1L) NA_character_ else x[[1L]]
  }, character(1))
  fact_pedidos$moneda <- unname(moneda_pedido[match(pedido_id, names(moneda_pedido))])
  fact_pedidos$valor <- .dp_agregar(linea_id, valor, pedido_id)
  fact_pedidos$valor[is.na(fact_pedidos$moneda)] <- NA_real_
  dim_clientes <- data.frame(PerCod = raw_clientes$PerCod, PerRazSoc = .dp_col(raw_clientes, "PerRazSoc"),
                             codigo_pais = .dp_col(raw_clientes, "PaiCod"), pais = .dp_col(raw_clientes, "Pais"),
                             iso2 = .dp_col(raw_clientes, "ISO2"))
  for (campo in c("CiuExtNom", "CliCont", "CliTel", "CliConCom", "CliTelCom", "CliEmlCom")) {
    dim_clientes[[campo]] <- .dp_col(raw_clientes, campo)
  }
  calidad <- rbind(
    .dp_incidencia(pedido_id, is.na(fecha), "creacion_sin_fecha_valida"),
    .dp_incidencia(pedido_id, substr(cab$PdcFecCre, 1L, 10L) == "1753-01-01", "creacion_centinela"),
    .dp_incidencia(pedido_id, is.na(periodo) & (!is.na(.dp_col(cab, "PdcAnoEmb")) |
                                               !is.na(.dp_col(cab, "PdcMesEmb"))), "periodo_cabecera_invalido"),
    .dp_incidencia(paste(linea_id, lineas$PdcLin, sep = "/"), is.na(cantidad), "cantidad_sin_numero_valido"),
    .dp_incidencia(paste(linea_id, lineas$PdcLin, sep = "/"), is.na(sacos), "sacos_no_verificables"),
    .dp_incidencia(paste(linea_id, lineas$PdcLin, sep = "/"),
                   !is.na(.dp_col(lineas, "ValorLinea")) & is.na(valor), "valor_no_verificable"),
    .dp_incidencia(paste(linea_id, lineas$PdcLin, sep = "/"),
                   !is.na(fecha_embarque) & is.na(fact_lineas$fecha_embarque_linea), "fecha_embarque_no_valida")
  )
  tablas <- list(clientes = dim_clientes, unidades = dim_unidades, pedidos = fact_pedidos, lineas_pedido = fact_lineas,
                 raw_clientes = raw_clientes, raw_pedidos = cab, raw_lineas = lineas, raw_unidades = raw_unidades,
                 calidad = calidad, offer_list = ofertas)

  tablas$pedidos$fecha_cierre_comercial <- .dp_fecha(.dp_col(cab, "PdcCerrFec"))
  tablas$lineas_pedido$fecha_estimada <- .dp_fecha_ciclo(.dp_col(lineas, "PdcFecEst"))
  tablas$pedidos$fecha_cierre_comercial[which(tablas$pedidos$fecha_cierre_comercial > fecha_corte)] <- NA
  for (nombre in names(ciclo)) {
    d <- .dp_normalizar_ciclo(ciclo[[nombre]], tablas$lineas_pedido, fecha_corte, nombre)
    if ("sucursal" %in% names(d)) d$sucursal_nombre <- .dp_nombre_sucursal(d$sucursal, .dp_col(d, "sucursal_nombre"))
    tablas[[nombre]] <- d
  }
  detalle <- tablas$facturas_exterior_lotes
  if (!is.null(detalle)) {
    numero <- .dp_numero(as.character(detalle$numero_cierre))
    anio <- .dp_numero(as.character(detalle$anio_cierre))
    filas <- which(numero > 0 & anio >= 1900)
    campos <- c("registro_id", "pedido_id", "PdcLin", "prefijo", "factura", "sucursal", "lote",
                "numero_cierre", "anio_cierre", "clave_repetida", "clave_incompleta")
    tablas$cierres_financieros_ref <- detalle[filas, campos, drop = FALSE]
  }
  fuentes <- c(raw_clientes = "NPERSONA/NCLIENTE", raw_pedidos = "EXPPEDID",
               raw_lineas = "EXPPEDI1", raw_unidades = "NUNIMEDI")
  for (nombre in names(fuentes)) {
    tablas[[nombre]] <- data.frame(fuente = unname(fuentes[nombre]), datos = I(list(tablas[[nombre]])))
  }
  tablas$homologaciones <- data.frame(fuente = names(catalogos), datos = I(unname(catalogos)))
  iso <- sort(unique(stats::na.omit(paises$iso2)))
  tablas$paises <- data.frame(iso2 = iso, nombre = .dp_catalogo_valor(iso, paises, "iso2", "PaiNom"),
                              nombre_ingles = .dp_catalogo_valor(iso, paises, "iso2", "PaiNomEng"),
                              nombre_corto = .dp_catalogo_valor(iso, paises, "iso2", "PaiNomMin"))
  tablas$paises_syscafe <- unique(paises)
  tablas$paises_syscafe <- tablas$paises_syscafe[!is.na(tablas$paises_syscafe$PaiCod), , drop = FALSE]

  # Objetos analíticos para la app ----
  pedidos <- tablas$pedidos
  candidatos <- pedidos[!is.na(pedidos$fecha_creacion), , drop = FALSE]
  candidatos <- candidatos[order(candidatos$fecha_creacion, candidatos$pedido_id, method = "radix"), , drop = FALSE]
  incompletos <- pedidos$PerCod[is.na(pedidos$fecha_creacion)]
  primero <- candidatos[!duplicated(candidatos$PerCod) & !candidatos$PerCod %in% incompletos,
                       c("PerCod", "pedido_id", "fecha_creacion"), drop = FALSE]
  primero$cohorte <- format(primero$fecha_creacion, "%Y-%m")
  primero$antiguedad_dias <- as.integer(fecha_corte - primero$fecha_creacion)
  tablas$primer_pedido_cliente <- primero
  tablas$cohortes_clientes <- primero[c("PerCod", "cohorte", "fecha_creacion", "pedido_id")]
  cohortes <- table(primero$cohorte)
  tablas$cohortes_mensuales <- data.frame(periodo = as.character(names(cohortes)), clientes = as.integer(cohortes))
  tablas$clientes_comerciales <- merge(tablas$clientes, primero, by = "PerCod", all.x = TRUE, sort = FALSE)
  clientes <- tablas$clientes_comerciales
  clientes$tiene_pedidos <- clientes$PerCod %in% pedidos$PerCod
  clientes$fecha_primera_observable <- !is.na(clientes$fecha_creacion)
  volumen <- unique(pedidos["PerCod"])
  volumen$sacos <- .dp_agregar(pedidos$PerCod, pedidos$sacos, volumen$PerCod)
  volumen$kg <- .dp_agregar(pedidos$PerCod, pedidos$kg, volumen$PerCod)
  volumen$pedidos <- as.integer(table(pedidos$PerCod)[volumen$PerCod])
  tablas$volumen_cliente <- volumen
  ultima <- tapply(as.numeric(candidatos$fecha_creacion), candidatos$PerCod, max)
  indices <- match(clientes$PerCod, names(ultima))
  clientes$ultimo_pedido <- as.Date(as.numeric(unname(ultima)[indices]), origin = "1970-01-01")
  clientes$pedidos_del_universo <- as.integer(table(pedidos$PerCod)[clientes$PerCod])
  clientes$sacos_del_universo <- .dp_agregar(pedidos$PerCod, pedidos$sacos, clientes$PerCod)
  tablas$clientes_comerciales <- clientes
  mes <- format(candidatos$fecha_creacion, "%Y-%m")
  periodos <- unique(mes)
  tablas$pedidos_por_periodo <- data.frame(periodo = periodos, pedidos = as.integer(table(mes)[periodos]),
                                           sacos = .dp_agregar(mes, candidatos$sacos, periodos))
  # Referencias candidatas sin precedencia ni evaluación de cumplimiento.
  lineas <- tablas$lineas_pedido
  cab <- pedidos[!is.na(pedidos$periodo_cabecera), c("pedido_id", "periodo_cabecera"), drop = FALSE]
  det <- lineas[!is.na(lineas$fecha_embarque_linea), c("pedido_id", "PdcLin", "fecha_embarque_linea"), drop = FALSE]
  tablas$referencias_embarque <- rbind(
    data.frame(pedido_id = cab$pedido_id, referencia = rep("cabecera", nrow(cab)),
               origen = rep("cabecera", nrow(cab)), periodo = cab$periodo_cabecera,
               fecha = rep(as.Date(NA_character_), nrow(cab))),
    data.frame(pedido_id = det$pedido_id, referencia = if (nrow(det)) paste0("linea:", det$PdcLin) else character(),
               origen = rep("linea", nrow(det)), periodo = rep(NA_character_, nrow(det)),
               fecha = det$fecha_embarque_linea)
  )

  if (nzchar(ruta_lotes_productos)) {
    lotes <- utils::read.csv(ruta_lotes_productos, colClasses = "character", check.names = FALSE,
                             fileEncoding = "UTF-8")
    lotes <- .prod_normalizar_lotes(lotes)
    lineas_llave <- .prod_id(lineas$pedido_id, lineas$PdcLin)
    incluir <- .prod_id(lotes$pedido_id, lotes$PdcLin) %in% lineas_llave
    lotes <- lotes[incluir, , drop = FALSE]
    posteriores <- which(lotes$fecha_embarque > fecha_corte)
    lotes$fecha_embarque[posteriores] <- NA
    lotes$embarcado[posteriores] <- NA
    tablas$lotes_productos <- lotes
  }
  hechos <- .prod_hechos(list(tablas = tablas))
  asignacion <- ifelse(is.na(hechos$lote), "linea", paste0("lote/", hechos$lote))
  hechos$hecho_producto_id <- .prod_id(.prod_id(hechos$pedido_id, hechos$PdcLin), asignacion)
  tablas$hechos_productos <- hechos
  tablas$dim_productos <- .prod_catalogo(.prod_dimension(hechos, "producto"), fecha_corte)
  tablas$dim_marcas <- .prod_catalogo(.prod_dimension(hechos, "marca"), fecha_corte)
  tablas$dim_nombres_comerciales <- .prod_catalogo(.prod_dimension(hechos, "nombre"), fecha_corte)
  observadas <- !is.na(hechos$marca) & !is.na(hechos$nombre)
  campos <- c("hecho_producto_id", "pedido_id", "PdcLin", "CiaCod", "PerCod", "fecha", "marca", "nombre",
              "sacos", "fuente")
  tablas$relacion_marca_nombre <- hechos[observadas, campos, drop = FALSE]

  # Un pedido con varios destinos cuenta una vez por destino. Los sacos se conservan en su grano de línea.
  destino <- hechos[!is.na(hechos$fecha), , drop = FALSE]
  destino$periodo <- format(destino$fecha, "%Y-%m")
  destino$pais[is.na(destino$pais) | !nzchar(destino$pais)] <- "Sin código"
  grupos <- split(destino, .prod_id(destino$periodo, destino$pais))
  filas <- lapply(grupos, function(x) {
    data.frame(periodo = x$periodo[1L], pais = x$pais[1L], pedidos = .prod_contar(x$pedido_id),
               clientes = .prod_contar(x$PerCod), sacos = .dp_suma(x$sacos))
  })
  tablas$pedidos_por_destino <- if (length(filas)) do.call(rbind, filas) else
    data.frame(periodo = character(), pais = character(), pedidos = integer(), clientes = integer(), sacos = numeric())

  tablas$calidad$incidencia <- seq_len(nrow(tablas$calidad))

  pendientes <- c("exportaciones", "zarpe_verificado", "fecha_cierre_financiero", "historial_movimientos_cartera",
                  "facturas_exterior_lotes_sin_cabecera_univoca",
                  names(ciclo)[vapply(ciclo, is.null, logical(1))])
  fuentes <- c("EXPPEDID", "EXPPEDI1", "NPERSONA", "NCLIENTE", "NCIUEXT", "NPAISES", "NPUERTOS",
               "NMARCAS", "NTIPPROD", "NLINEANE", "NUNIMEDI", "NPREPARA", "EXPOFFLL", "NFORPAG", tabla_nombres)
  fuentes <- stats::setNames(rep("syscafe", length(fuentes)), fuentes)
  fuentes_ciclo <- c(lotes = "EXPCUALO", embarques = "EXPCUAEM", facturas_exterior = "FCTFACCA",
                     facturas_exterior_lotes = "FCTFACC2", facturas_nacionales_lotes = "FCTFACN1/FCTFACNA",
                     cartera_pedidos = "TESHCARE", cierres_financieros_ref = "FCTFACC2 (DXNumCie / DxAno)")
  disponibles <- intersect(names(fuentes_ciclo), names(tablas))
  fuentes <- c(fuentes, fuentes_ciclo[disponibles])
  if (nzchar(ruta_lotes_productos)) {
    fuentes <- c(fuentes, lotes_productos = "Asignación certificada por lote (CSV)")
  }
  # Usar el objeto PyGFinanciero del servidor cuando no se indique otra fuente de PyG.
  pyg_servidor <- "/home/compartido/data/PyGFinanciero/datos/PyGTotal.rds"
  if (!nzchar(ruta_pyg) && !nzchar(ruta_pyg_excel) && file.exists(pyg_servidor)) {
    ruta_pyg <- pyg_servidor
  }
  origen_pyg <- if (nzchar(ruta_pyg)) "PyG por lote (RDS)" else if (nzchar(ruta_pyg_excel)) {
    "PyG por lote (Excel)"
  } else "CRMNALMARLOT"
  margenes <- tryCatch({
    pyg <- switch(origen_pyg, "PyG por lote (RDS)" = readRDS(ruta_pyg),
                  "PyG por lote (Excel)" = .dp_excel_pyg(ruta_pyg_excel),
                  cargar_pyg("CRMNALMARLOT", condicion = "LINNEG = 20000"))
    datos <- .dp_margenes_pyg(pyg, tablas$pedidos, fecha_corte)
    message("PyG ", origen_pyg, ": ", nrow(datos), " filas vinculadas a ", length(unique(datos$pedido_id)),
            " pedidos del corte.")
    datos
  }, error = function(e) {
    message("No se pudo incorporar el PyG desde ", origen_pyg, ".")
    NULL
  })
  if (!is.null(margenes)) {
    tablas$margenes <- margenes
    totales <- .dp_agregar(margenes$PerCod, margenes$MNFCC, tablas$clientes_comerciales$PerCod)
    tablas$clientes_comerciales$MNFCC_COP <- totales
    fuentes <- c(fuentes, PYG = origen_pyg)
  } else pendientes <- c(pendientes, "margenes")
  tablas$ciclo_pedido_eventos <- .dp_eventos_ciclo(tablas)
  procedencia <- list(fuentes = fuentes, corte = fecha_corte, pendientes = pendientes)
  ## Exportación RDS para la app ----
  manifiesto <- PublicarOperacionalRDS(raiz, tablas, ContratosOperacionales(tablas), procedencia)
  message("Corte operacional publicado: ", manifiesto$id, " · ", length(tablas), " objetos.")
  ## Publicación en Posit Connect ----
  if (isTRUE(publicar_connect)) {
    servidor <- Sys.getenv("CRM_CONNECT_SERVER")
    guid <- Sys.getenv("CRM_CONNECT_GUID")
    clave_api <- Sys.getenv("CRM_CONNECT_API_KEY")
    if (!all(nzchar(c(servidor, guid, clave_api)))) {
      stop("Configure CRM_CONNECT_SERVER, CRM_CONNECT_GUID y CRM_CONNECT_API_KEY.", call. = FALSE)
    }
    if (!requireNamespace("connectapi", quietly = TRUE) || !requireNamespace("rsconnect", quietly = TRUE)) {
      stop("La publicación requiere connectapi y rsconnect.", call. = FALSE)
    }

    # El bundle conserva la estructura APP/ y lleva solo la generación operacional recién exportada.
    carpeta <- tempfile("crm-connect-")
    dir.create(carpeta, mode = "0700")
    on.exit(unlink(carpeta, recursive = TRUE), add = TRUE)
    scripts <- list.files(file.path(raiz, "APP"), pattern = "[.]R$", recursive = TRUE)
    principales <- c("global.R", "ui.R", "server.R")
    if (!all(principales %in% scripts)) stop("No se encontraron los scripts de la app.", call. = FALSE)
    scripts <- c("DataPrep.R", file.path("APP", scripts))
    directorio_datos <- Sys.getenv("CRM_DATOS_DIR", "data")
    operacional <- file.path(directorio_datos, "operacional")
    generacion <- file.path(operacional, manifiesto$id)
    datos <- file.path(generacion, c("manifiesto.rds", names(manifiesto$firmas)))
    archivos <- c(scripts, datos)
    destino <- file.path(carpeta, archivos)
    for (directorio in unique(dirname(destino))) dir.create(directorio, recursive = TRUE, showWarnings = FALSE)
    if (!all(file.copy(file.path(raiz, archivos), destino))) stop("No se pudo preparar el bundle.", call. = FALSE)
    saveRDS(manifiesto$id, file.path(carpeta, operacional, "vigente.rds"))
    writeLines('shiny::shinyAppDir("APP")', file.path(carpeta, "app.R"))
    .rds_verificar_archivos(file.path(carpeta, generacion), manifiesto$id)
    rsconnect::writeManifest(appDir = carpeta, appPrimaryDoc = "app.R")
    cliente <- connectapi::connect(server = servidor, api_key = clave_api)
    tarea <- connectapi::deploy(cliente, connectapi::bundle_dir(carpeta), guid = guid)
    connectapi::poll_task(tarea)
  }
  invisible(manifiesto)
}

if (sys.nframe() == 0L) {
  argumentos <- commandArgs(trailingOnly = TRUE)
  publicar <- "--publicar-connect" %in% argumentos
  argumentos <- argumentos[argumentos != "--publicar-connect"]
  if (length(argumentos) > 1L) {
    stop("Uso: Rscript DataPrep.R [YYYY-MM-DD] [--publicar-connect]", call. = FALSE)
  }
  if (length(argumentos)) {
    EjecutarDataPrep(corte = argumentos[[1L]], publicar_connect = publicar)
  } else EjecutarDataPrep(publicar_connect = publicar)
}
