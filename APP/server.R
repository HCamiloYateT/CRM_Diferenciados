# Servidor ----

server <- function(input, output, session) {
  # Datos reactivos ----
  publicaciones <- reactiveVal(list(operacional = NULL, crm = NULL))
  cargando <- reactiveVal(FALSE)
  refrescar <- function() {
    if (isolate(cargando())) return(invisible(NULL))
    cargando(TRUE)
    session$sendCustomMessage("crm-carga", TRUE)
    session$onFlushed(function() {
      on.exit({
        cargando(FALSE)
        session$sendCustomMessage("crm-carga", FALSE)
      })
      publicaciones(.leer_dominios(.raiz_crm))
    }, once = TRUE)
  }
  filtros <- Filtros("Filtros", publicaciones)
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

  # Carga diferida ----
  session$onFlushed(refrescar, once = TRUE)

  # Outputs ----
  ## Controlbar ----
  editar_nota <- CrearNotas("CrearNota", publicaciones, .raiz_crm, refrescar_gestion, usuario = usuario)
  observeEvent(input$control_contacto, abrir_accion("contacto"))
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

  ### Generalidades ----
  ComparacionIndicadores("comparacion_indicadores",
                         reactive(identical(input$navegacion, "comparacion_indicadores")), vigentes)

  ### Gestión comercial ----
  presupuesto <- .PresupuestoCeroServer("presupuesto_cero", publicaciones, filtros)
  .ResumenEjecutivo("resumen", publicaciones, operativo, filtros, navegar, presupuesto)
  CrearNotas("CrearNotaModal", publicaciones, .raiz_crm, refrescar_gestion, usuario = usuario,
             abrir = reactive(input[["notas-crear"]]))
  TableroTareas("notas", publicaciones, .raiz_crm, refrescar_gestion, editar_nota)
  segmentos_clientes <- reactive(.comercial_segmentos(publicaciones()))
  .ConsultasComercialesServer("consultas_individuales", publicaciones, operativo, segmentos_clientes)
  .SegmentacionComercialServer("segmentacion", operativo, segmentos_clientes)
  OportunidadesServer("oportunidades", publicaciones, operativo, capturar_oportunidad, capturar)
  for (id in intersect(.vistas_navegacion, setdiff(names(.gestion_vistas), "muestras"))) {
    GestionServer(id, publicaciones, operativo, capturar)
  }

  ### Productos ----
  ProductosServer("analisis_productos", publicaciones, filtros, .raiz_crm, function() {
    refrescar_gestion()
    updatebs4TabItems(session, "navegacion", selected = "oportunidades")
  })

  ### Operación y consultas ----
  .AsesoresServer("catalogos", publicaciones, .raiz_crm, refrescar_gestion)
  for (id in intersect(.vistas_navegacion, names(.operacion_vistas))) {
    OperacionServer(id, publicaciones, operativo, filtros)
  }
  consultas <- setdiff(.vistas_navegacion, c("resumen", "notas", "oportunidades", .consultas_comerciales, "muestras",
                                             "segmentacion", names(.operacion_vistas), names(.gestion_vistas)))
  for (id in consultas) {
    VistaServer(id, .vistas[[id]], publicaciones, operativo, filtros, abrir_accion, cargando, navegar)
  }
}
