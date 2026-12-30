# Servidor ----

server <- function(input, output, session) {
  # Datos reactivos ----
  publicaciones <- reactiveVal(list(operacional = NULL, crm = NULL))
  cargando <- reactiveVal(FALSE)
  refrescar <- function() {
    if (isolate(cargando())) return(invisible(NULL))
    cargando(TRUE)
    espera <- .preloader_manual(session, "actualizar")
    espera$show()
    session$onFlushed(function() {
      # La tarjeta se cierra en el ciclo siguiente, cuando la pantalla ya muestra los datos nuevos.
      on.exit({
        cargando(FALSE)
        session$onFlushed(espera$hide, once = TRUE)
      })
      publicaciones(.leer_dominios(.raiz_crm))
    }, once = TRUE)
  }
  # Los perfiles no dependen de los filtros; se piden dentro de un reactivo porque la prospección se crea después.
  filtros <- Filtros("Filtros", publicaciones, reactive(prospeccion$perfiles()))
  operativo <- reactive(.filtrar_operacional(publicaciones(), filtros()))

  identidad <- .crm_identidad_notas(session)
  usuario <- reactive(toupper(identidad$usuario %||% ""))
  grupo <- reactive(toupper(identidad$grupos))

  refrescar_gestion <- function() {
    actualizado <- isolate(publicaciones())
    actualizado$crm <- LeerPublicacionRDS(.raiz_crm, "crm")
    publicaciones(actualizado)
  }
  CapturaOportunidad("CapturaOportunidad", publicaciones, .raiz_crm, refrescar_gestion)
  capturar_oportunidad <- CapturaOportunidad("CapturaOportunidadModal", publicaciones, .raiz_crm, refrescar_gestion,
                                             en_modal = TRUE)
  capturar <- .GestionCapturaServer(publicaciones, .raiz_crm, refrescar_gestion)
  abrir_accion <- function(id, cliente = NULL) {
    if (id == "oportunidad") return(capturar_oportunidad(cliente = cliente))
    tipo <- if (id == "gestion") "tarea" else id
    capturar(tipo, cliente = cliente)
  }

  # Carga inicial ----
  # Va antes que las demás salidas: el preloader de inicio se cierra cuando la app ya tiene sus datos.
  observeEvent(TRUE, publicaciones(.leer_dominios(.raiz_crm)), once = TRUE, priority = 1000)

  # Outputs ----
  ## Controlbar ----
  editar_nota <- CrearNotas("CrearNota", publicaciones, .raiz_crm, refrescar_gestion, usuario = usuario)
  prospeccion <- .ProspeccionDatos(publicaciones, operativo, filtros, .raiz_crm, refrescar_gestion)
  CapturaContacto("CapturaContacto", prospeccion, publicaciones)
  observeEvent(input$control_muestra, abrir_accion("muestra"))

  ## Header ----
  observeEvent(input$actualizar, refrescar())

  output$descarga_clientes <- downloadHandler(
    filename = function() paste0("clientes-diferenciados-", Sys.Date(), ".xlsx"),
    contentType = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet",
    content = function(ruta) {
      clientes <- .clientes_vista(operativo()$clientes, operativo()$pedidos,
                                  .margenes_filtrados(publicaciones(), operativo()$pedidos))
      if (is.null(clientes)) {
        clientes <- .clientes_vista(data.frame(PerCod = character(), PerRazSoc = character()))
      }
      writexl::write_xlsx(list(Clientes = clientes), path = ruta)
    }
  )

  output$user <- renderUI({
    catalogo <- .asesores_catalogo(publicaciones()$crm$tablas)
    nombre <- if (nzchar(usuario())) .asesor_nombre(usuario(), catalogo) else "Sin usuario"
    tags$span(class = "template-user-identidad", toupper(nombre))
  })
  output$groups <- renderUI(lapply(grupo(), function(nombre) tags$span(class = "badge badge-secondary", nombre)))

  ### Indicadores, notas y tareas ----
  vigentes <- .IndicadoresHeaderServer(input, session)
  .NotasTareasHeaderServer(input, output, session, publicaciones, editar_nota)

  ## Body ----
  navegar <- function(tab) updatebs4TabItems(session, "navegacion", selected = tab)
  # Solo la primera visita prepara la vista. Shiny la dibuja en un ciclo posterior a la navegación: el cierre
  # se programa y espera a que R termine ese ciclo. La comparación de indicadores tiene su propia tarjeta.
  visitadas <- c("inicio", "comparacion_indicadores")
  observeEvent(input$navegacion, {
    if (input$navegacion %in% visitadas) return()
    visitadas <<- c(visitadas, input$navegacion)
    espera <- .preloader_manual(session, "modulo")
    espera$show()
    later::later(espera$hide, 0.3)
  })

  ### Generalidades ----
  ComparacionIndicadores("comparacion_indicadores",
                         reactive(identical(input$navegacion, "comparacion_indicadores")), vigentes)

  ### Gestión comercial ----
  presupuesto <- .PresupuestoCeroServer("presupuesto_cero", publicaciones, filtros, prospeccion$perfiles,
                                        function(codigos) analitica$segmento(codigos))
  .ResumenEjecutivo("resumen", publicaciones, operativo, filtros, navegar, prospeccion$base_real, presupuesto)
  CrearNotas("CrearNotaModal", publicaciones, .raiz_crm, refrescar_gestion, usuario = usuario,
             abrir = reactive(input[["notas-crear"]]))
  TableroTareas("notas", publicaciones, .raiz_crm, refrescar_gestion, editar_nota)
  OportunidadesServer("oportunidades", publicaciones, operativo, capturar_oportunidad, capturar)
  for (id in intersect(.vistas_navegacion, setdiff(names(.gestion_vistas), "muestras"))) {
    GestionServer(id, publicaciones, operativo, capturar)
  }

  ### Consultas ----
  .ConsultasComercialesServer("consultas_individuales", publicaciones, operativo, filtros, abrir_accion)
  base_historica <- reactive(.historico_base(publicaciones(), operativo()))
  for (id in .consultas_historicas) local({
    vista <- id
    HistoricasServer(vista, base_historica, reactive(identical(input$navegacion, vista)))
  })

  ### Prospección ----
  consultar_cliente <- function(cliente) {
    navegar("consulta_cliente")
    .actualizar_selector_clientes(session, "consultas_individuales-cliente", operativo()$clientes, cliente)
  }
  acciones_prospeccion <- ProspeccionAcciones("prospeccion", prospeccion, publicaciones, capturar_oportunidad,
                                              consultar_cliente)
  ProspeccionKanban("kanban", prospeccion, acciones_prospeccion)
  for (id in names(.prosp_vistas)) ProspeccionEtapa(id, prospeccion, acciones_prospeccion)
  Conversion("conversiones", prospeccion, acciones_prospeccion)

  ### Analítica comercial ----
  Cohortes("cohortes", prospeccion, acciones_prospeccion, publicaciones)
  analitica <- .AnaliticaDatos(publicaciones, operativo, filtros, prospeccion)
  Rfmv("analitica_rfm", analitica, consultar_cliente)
  Canasta("analitica_canasta", analitica, consultar_cliente)
  Canales("analitica_canales", analitica, prospeccion, acciones_prospeccion)
  Recompra("analitica_recompra", analitica, operativo, consultar_cliente)
  Valor("analitica_valor", analitica, publicaciones, consultar_cliente)
  Estacionalidad("analitica_estacionalidad", analitica, publicaciones, consultar_cliente)

  ### Administración ----
  .AsesoresServer("catalogos", publicaciones, .raiz_crm, refrescar_gestion)
  consultas <- setdiff(.vistas_navegacion, c("resumen", "notas", "oportunidades", .consultas_comerciales,
                                             .consultas_historicas, "muestras", names(.gestion_vistas),
                                             names(.grupos[["Prospección"]]), names(.grupos[["Analítica comercial"]])))
  for (id in consultas) VistaServer(id, .vistas[[id]], publicaciones, operativo, filtros, abrir_accion, cargando)
}
