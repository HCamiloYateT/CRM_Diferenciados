# Datos simulados de prospección ----
# Se generan en memoria para revisar las vistas: nunca se publican ni se mezclan con los datos reales.

.prosp_simular <- function(hoy = .HoyProductos()) shiny::repeatable(function() {
  n <- 110L
  elegir <- function(x, prob = NULL) sample(x, 1L, prob = prob)
  paises <- c("ESTADOS UNIDOS", "ALEMANIA", "JAPÓN", "CANADÁ", "COREA DEL SUR", "BÉLGICA", "REINO UNIDO")
  t <- list(empresas = .gestion_filas(NULL, "empresas"), empresa_eventos = .gestion_filas(NULL, "empresa_eventos"))
  pedidos <- list()
  comprar <- function(cliente, desde) {
    fechas <- desde + c(0, cumsum(sample(25:80, elegir(0:9), TRUE)))
    fechas <- fechas[fechas <= hoy]
    pedidos[[length(pedidos) + 1L]] <<- data.frame(PerCod = cliente, fecha_creacion = fechas, estado_original = "A",
                                                    sacos = sample(50:320, length(fechas), TRUE))
  }
  evento <- function(id, fecha, tipo, desde = NA, hacia = NA, motivo = NA, detalle = NA) {
    data.frame(evento_id = "", empresa_id = id, fecha = as.POSIXct(paste(fecha, "10:00"), tz = "America/Bogota"),
               tipo = tipo, desde = as.character(desde), hacia = as.character(hacia), motivo = as.character(motivo),
               detalle = as.character(detalle), usuario = "SIMULACIÓN")
  }
  for (i in seq_len(n)) {
    id <- sprintf("simulada-%02d", i)
    creada <- hoy - ceiling(2 + 480 * stats::runif(1L)^2)
    etapa <- "CONTACTO"
    dia <- creada
    origen <- elegir(.prosp_origenes, c(5, 4, 3, 3, 2, 1))
    eventos <- list(evento(id, creada, "REGISTRO", hacia = etapa, motivo = origen))
    cliente <- NA_character_
    # Avanza por las etapas hasta llegar a hoy, comprar o descartarse.
    while (etapa %in% .prosp_previas) {
      dia <- dia + elegir(10:80)
      if (dia > hoy) break
      if (elegir(1:3) > 1L) eventos <- c(eventos, list(evento(id, dia - 5, "GESTION", motivo = elegir(.prosp_medios),
                                                               detalle = "Gestión simulada")))
      sigue <- switch(etapa, CONTACTO = elegir(c("PROSPECTO", "LEAD", "DESCARTADO"), c(7, 1, 2)),
                      PROSPECTO = elegir(c("LEAD", "DESCARTADO"), c(8, 2)),
                      LEAD = elegir(c("CLIENTE", "DESCARTADO"), c(8, 2)))
      if (sigue == "CLIENTE") {
        cliente <- sprintf("S%03d", i)
        comprar(cliente, dia)
        break
      }
      eventos <- c(eventos, list(evento(id, dia, "ETAPA", etapa, sigue,
        motivo = if (sigue == "DESCARTADO") elegir(utils::head(.prosp_motivos, -1L), 10:1) else NA,
        detalle = "Cambio simulado")))
      etapa <- sigue
    }
    criterios <- etapa != "CONTACTO" || elegir(1:2) == 1L
    t$empresas <- rbind(t$empresas, data.frame(empresa_id = id, PerCod = cliente,
      empresa = sprintf("Empresa simulada %02d", i),
      comprador = if (criterios) elegir(.prosp_compradores, c(3, 4, 3, 2, 2)) else NA_character_,
      pais = elegir(paises, 7:1), origen = origen, contacto = sprintf("Contacto simulado %02d", i),
      correo = NA_character_, telefono = NA_character_, sacos = if (criterios) elegir(seq(100, 1500, 50)) else NA_real_,
      margen = if (criterios) elegir(8:30) else NA_real_, referido = NA_character_,
      responsable = elegir(c("LMGRANADOS", "JFCASTRO", "PCAICEDOP")), etapa = etapa,
      creada = eventos[[1L]]$fecha, actualizada = eventos[[length(eventos)]]$fecha))
    t$empresa_eventos <- do.call(rbind, c(list(t$empresa_eventos), eventos))
  }
  t$empresa_eventos$evento_id <- sprintf("simulado-%04d", seq_len(nrow(t$empresa_eventos)))
  # Clientes anteriores al registro de prospección.
  antiguos <- sprintf("A%03d", 1:18)
  for (codigo in antiguos) comprar(codigo, hoy - elegir(60:900))
  pedidos <- do.call(rbind, pedidos)
  convertidas <- t$empresas[!is.na(t$empresas$PerCod), ]
  clientes <- data.frame(PerCod = c(convertidas$PerCod, antiguos),
                         PerRazSoc = c(convertidas$empresa, sprintf("Cliente simulado %02d", seq_along(antiguos))),
                         pais = c(convertidas$pais, sample(paises, length(antiguos), TRUE)))
  operacional <- list(clientes = clientes, pedidos = pedidos, paises_syscafe = data.frame(
    PaiNom = paises, iso2 = c("US", "DE", "JP", "CA", "KR", "BE", "GB")))
  # Algunos descartes de clientes y reactivaciones, con las mismas reglas de los registros reales.
  mover <- function(desde, cuantos, campos) {
    d <- .prosp_base(t, operacional, hoy, hoy)
    d <- utils::head(d[d$etapa == desde, , drop = FALSE], cuantos)
    for (i in seq_len(nrow(d))) {
      hacia <- if (desde == "DESCARTADO") d$previa[i] else "DESCARTADO"
      t <<- .prosp_mover(t, operacional, hoy, d$empresa_id[i], desde, hacia, campos, "SIMULACIÓN")
    }
  }
  mover("DESCARTADO", 2L, list(detalle = "Reactivación simulada"))
  mover("A_RECUPERAR", 3L, list(motivo = "Dejó de comprar café diferenciado", detalle = "Descarte simulado"))
  # Directorio, foco y recordatorios de una parte de las entidades.
  for (id in t$empresas$empresa_id[seq(1L, n, 3L)]) {
    for (i in seq_len(elegir(1:3))) {
      t <- .prosp_persona(t, operacional, hoy, id, list(nombre = paste("Persona simulada", i),
        cargo = elegir(c("Compras", "Calidad", "Gerencia")), telefono = NULL, correo = NULL,
        red = if (i == 1L) c("https://www.linkedin.com/in/persona-simulada", "Instagram: @simulada"),
        idioma = elegir(.prosp_idiomas[1:4]), nivel = elegir(.prosp_niveles),
        nota = if (i == 1L) "Prefiere que le escriban por la mañana"))
    }
    # Las gestiones de la entidad se reparten entre sus personas.
    personas <- .prosp_directorio(t, id)$contacto_id
    gestiones <- t$empresa_eventos$evento_id[t$empresa_eventos$empresa_id == id & t$empresa_eventos$tipo == "GESTION"]
    for (gestion in gestiones) t <- .prosp_vincular(t, list(empresa_id = id, PerCod = NA), gestion, elegir(personas))
    actual <- .prosp_segmento(t, id)
    t <- .prosp_segmentar(t, operacional, hoy, id, utils::modifyList(actual, list(foco = elegir(.prosp_focos))), actual)
    t <- .prosp_recordar(t, operacional, hoy, id, list(asesor = "LMGRANADOS", canal = elegir(.prosp_canales),
      fecha = Sys.time() + 86400 * elegir(1:20), mensaje = "Recordatorio simulado",
      persona = elegir(personas)), "SIMULACIÓN")
  }
  # Tipo y foco de los clientes, también de los anteriores al registro, para ver los filtros con datos.
  for (codigo in antiguos) {
    id <- paste0("cliente-", codigo)
    pais <- clientes$pais[clientes$PerCod == codigo]
    t <- .prosp_segmentar(t, operacional, hoy, id, list(pais = pais, comprador = elegir(.prosp_compradores),
                                                        foco = elegir(.prosp_focos)), .prosp_segmento(t, id))
  }
  # Compras del PyG: cada pedido se factura unas semanas después y algunos dejan pérdida.
  compras <- pedidos[pedidos$fecha_creacion <= hoy - 15, , drop = FALSE]
  operacional$ventas <- data.frame(PerCod = compras$PerCod, fecha = compras$fecha_creacion + 15,
    sacos = compras$sacos, margen = compras$sacos * sample(seq(-15000, 95000, 5000), nrow(compras), TRUE))
  operacional$ventas$cop <- operacional$ventas$margen
  operacional$ventas$base <- .presupuesto_factor * compras$sacos * 4000
  operacional$ventas$usados <- compras$sacos
  list(tablas = t, operacional = operacional)
}, seed = 7L)()
