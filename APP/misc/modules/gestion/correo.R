# Correo de asignación de notas y tareas ----

# Mientras se prueban los correos, todos llegan a esta persona. Con NULL llegan al responsable asignado.
.correo_pruebas <- "HCYATE"

# Evento de día completo, en iCalendar, para agregar la tarea al calendario de Outlook.
.correo_calendario <- function(id, titulo, detalle, fecha) {
  texto <- function(x) gsub("\r?\n", "\\\\n", gsub("([\\\\;,])", "\\\\\\1", x))
  lineas <- c("BEGIN:VCALENDAR", "VERSION:2.0", "PRODID:-//Racafe//CRM Diferenciados//ES", "METHOD:PUBLISH",
              "BEGIN:VEVENT", paste0("UID:", id, "@crm-diferenciados"),
              format(Sys.time(), "DTSTAMP:%Y%m%dT%H%M%SZ", tz = "UTC"),
              format(fecha, "DTSTART;VALUE=DATE:%Y%m%d"), format(fecha + 1L, "DTEND;VALUE=DATE:%Y%m%d"),
              paste0("SUMMARY:", texto(titulo)), paste0("DESCRIPTION:", texto(detalle)),
              "TRANSP:TRANSPARENT", "END:VEVENT", "END:VCALENDAR")
  # iCalendar pide líneas cortas: las largas continúan en la siguiente después de un espacio.
  paste0(gsub("(.{36})(?=.)", "\\1\r\n ", enc2utf8(lineas), perl = TRUE), "\r\n", collapse = "")
}

# Redacta el mensaje: destinatario, asunto, bloques de la plantilla corporativa y calendario si es tarea.
.correo_asignacion <- function(id, campos, creador, catalogo, cliente = NA_character_) {
  tarea <- campos$tipo != "NOTA"
  clase <- if (tarea) "tarea" else "nota"
  responsable <- .asesor_usuario(campos$responsable %||% creador)
  creador <- .asesor_usuario(creador)
  destino <- .correo_pruebas %||% responsable
  correo_de <- function(usuario) {
    correo <- catalogo$correo[match(usuario, catalogo$usuario)]
    if (is.na(correo)) .asesor_correo(usuario) else correo
  }
  titulo <- trimws(gsub("[[:cntrl:]]+", " ", campos$asunto))
  descripcion <- .gestion_texto(campos$resultado)
  parrafos <- if (is.na(descripcion)) character() else trimws(strsplit(descripcion, "\r?\n")[[1L]])
  parrafos <- parrafos[nzchar(parrafos)]
  vence <- if (tarea) as.Date(campos$seguimiento)
  etiquetas <- trimws(as.character(campos$etiquetas))
  etiquetas <- etiquetas[!is.na(etiquetas) & nzchar(etiquetas)]
  actividades <- as.character(campos$actividades)
  actividades <- paste0(actividades, ifelse(actividades %in% campos$actividades_cumplidas, " (cumplida)", ""))
  datos <- c(if (tarea) paste("**Fecha de cumplimiento:**", .formato_fecha_crm(vence)),
             paste("**Prioridad:**", campos$prioridad),
             if (!is.na(cliente)) paste("**Cliente:**", cliente),
             paste("**Creada por:**", .asesor_nombre(creador, catalogo)),
             paste("**Responsable:**", .asesor_nombre(responsable, catalogo)),
             if (length(etiquetas)) paste("**Etiquetas:**", paste(etiquetas, collapse = ", ")))
  parrafo <- function(texto) list(tipo = "parrafo", texto = texto)
  entrada <- if (creador == responsable) paste("Registró una", clase, "a su nombre en CRM Diferenciados:") else
    paste0("**", .asesor_nombre(creador, catalogo), "** le asignó una ", clase, " en CRM Diferenciados:")
  bloques <- c(
    if (!is.null(.correo_pruebas)) {
      list(parrafo(sprintf("**Correo de prueba.** El destinatario final será %s (%s).",
                           .asesor_nombre(responsable, catalogo), correo_de(responsable))))
    },
    list(list(tipo = "saludo", nombre = .asesor_nombre(responsable, catalogo)), parrafo(entrada),
         list(tipo = "destacado", texto = titulo)),
    lapply(parrafos, parrafo),
    list(list(tipo = "lista", titulo = paste("Datos de la", clase), items = datos)),
    if (length(campos$actividades)) list(list(tipo = "lista", titulo = "Actividades", items = actividades)),
    if (tarea) list(parrafo("Para agendarla, abra el archivo adjunto **tarea.ics** y guárdela en Outlook.")),
    list(parrafo("Puede consultarla en CRM Diferenciados, en Gestión comercial, Notas y tareas."))
  )
  asunto <- paste0(if (!is.null(.correo_pruebas)) "[PRUEBA] ", "CRM Diferenciados | Nueva ", clase, ": ", titulo)
  detalle <- paste(c(parrafos, gsub("**", "", datos, fixed = TRUE), if (length(campos$actividades)) actividades),
                   collapse = "\n")
  list(para = correo_de(destino), bloques = bloques, asunto = asunto,
       preencabezado = paste(if (tarea) "Tarea asignada" else "Nota asignada"),
       calendario = if (tarea) .correo_calendario(id, titulo, detalle, vence))
}

# Envía el mensaje con la plantilla y las credenciales de racafeMail, y adjunta el calendario.
.correo_enviar <- function(mensaje, config) {
  contenido <- racafeMail::racafeMailRender("personalizado", mensaje[c("asunto", "preencabezado", "bloques")], config)
  correo <- blastula::compose_email(body = htmltools::HTML(contenido$html),
                                    template = function(html_body, ...) html_body)
  if (!is.null(mensaje$calendario)) {
    archivo <- tempfile(fileext = ".ics")
    on.exit(unlink(archivo), add = TRUE)
    writeBin(charToRaw(mensaje$calendario), archivo)
    correo <- blastula::add_attachment(correo, archivo, filename = "tarea.ics")
  }
  suppressMessages(blastula::smtp_send(correo, to = mensaje$para, from = config$remitente, subject = contenido$asunto,
                                       credentials = blastula::creds_file(config$credenciales)))
}

# Avisa por correo la asignación. El registro ya está guardado: una falla solo muestra un aviso.
.correo_notificar <- function(session, id, campos, creador, catalogo, cliente = NA_character_) {
  aviso <- function(detalle) {
    racafeForms::racafeNotify(session, "Registro guardado. Correo sin enviar", detalle, type = "warning")
  }
  if (!requireNamespace("racafeMail", quietly = TRUE) || utils::packageVersion("racafeMail") < "0.2.6") {
    return(aviso("Instale racafeMail 0.2.6 o una versión posterior."))
  }
  tryCatch({
    config <- racafeMail::racafeMailConfig()
    if (!nzchar(config$remitente) || !utils::file_test("-f", config$credenciales) ||
        file.access(config$credenciales, 4L) != 0L) {
      return(aviso("Falta configurar RACAFE_MAIL_FROM o RACAFE_MAIL_CRED en el servidor."))
    }
    mensaje <- .correo_asignacion(id, campos, creador, catalogo, cliente)
    .preloader(session, "enviar")
    .correo_enviar(mensaje, config)
    racafeForms::racafeNotify(session, "Correo enviado", mensaje$para, type = "success")
  }, error = function(e) {
    # El detalle del proveedor puede traer datos de la cuenta: queda por fuera del aviso.
    aviso("Verifique el servicio de correo y la dirección del responsable.")
  })
}
