# Guía de inicio ----

.InicioDiferenciadosUI <- function() {
  secciones <- c(
    "Generalidades" = "Resumen ejecutivo de la línea 20000 y comparación de referencias del mercado.",
    "Gestión comercial" = paste("Presupuesto provisional, oportunidades, tareas y notas.",
                                "El presupuesto mensual provisional usa los embarques efectivos conciliados."),
    "Prospección" = paste("Kanban y una vista por etapa, desde el primer contacto hasta el cliente activo, por",
                          "recuperar o descartado. El primer pedido vigente convierte un lead en cliente."),
    "Cohortes de clientes" = paste("Identifica clientes nuevos por la fecha de su primera compra observada.",
                                   "Una cobertura histórica incompleta limita esta identificación."),
    "Analítica comercial" = paste("Segmentación RFM de los clientes. En construcción: canasta de productos, canales,",
                                  "recompra, valor, concentración, precio y estacionalidad."),
    "Muestras" = "En construcción.",
    "Consultas individuales" = "Consulta por pedido y consulta por cliente, con su historial y su segmentación.",
    "Consultas históricas" = paste("Tendencia y comparación entre años por producto, país de destino, cliente y",
                                   "usuario creador del pedido."),
    "Administración" = "Catálogos, fuentes, auditoría y homologaciones, según el acceso y los datos disponibles."
  )
  iconos <- c("clipboard-list", "briefcase", "filter", "chart-gantt", "magnifying-glass-chart", "flask",
              "magnifying-glass", "clock-rotate-left", "gear")
  alcance <- paste("El CRM analiza la línea original 20000. Actualizar vuelve a leer el corte publicado.",
                   "Los indicadores de mercado se consultan desde su menú en el encabezado.")
  if (!.disponible_api("racafeForms", "racafeInfoGrid")) {
    return(div(class = "crm-vista", shiny::h1(.titulo), .nota(alcance),
               div(class = "crm-form-grid", lapply(seq_along(secciones), function(i) {
                 div(class = "crm-panel", shiny::h2(names(secciones)[i]), shiny::tags$p(secciones[i]))
               }))))
  }

  shiny::div(class = "crm-vista", shiny::h1(.titulo),
             racafeForms::racafeForm(id = "inicio_diferenciados", variant = "plain",
               racafeForms::racafePanel(title = "Información para la gestión comercial",
                                        variant = "highlighted", padding = "comfortable", shiny::tags$p(alcance)),
               racafeForms::racafePanel(title = "Consulta y actualización de la información", variant = "muted",
                 racafeForms::racafeInfoGrid(columns = 2,
                   racafeForms::racafeInfoItem("ALCANCE DE LA CONSULTA",
                     "La barra lateral derecha reúne los filtros. Cada vista conserva su período y grano de análisis."),
                   racafeForms::racafeInfoItem("DISPONIBILIDAD DE LOS DATOS",
                     "La sesión usa el corte disponible. Una nueva publicación se incorpora con Actualizar."))),
               .subtitulo("Secciones de la plataforma"),
               racafeForms::racafeInfoGrid(columns = 2, lapply(seq_along(secciones), function(i) {
                 simbolo <- shiny::tagAppendAttributes(shiny::icon(iconos[i]), class = "text-danger")
                 racafeForms::racafeCard(title = names(secciones)[i], variant = "default", padding = "normal",
                                         icon = simbolo, shiny::tags$p(secciones[i]))
               })),
               racafeForms::racafePanel(title = "Criterios para interpretar los resultados",
                 racafeForms::racafeInfoGrid(columns = 2,
                   racafeForms::racafeInfoItem("PEDIDOS Y EJECUCIÓN",
                     "La fecha de creación y la fecha de embarque efectivo corresponden a hechos distintos."),
                   racafeForms::racafeInfoItem("COBERTURA Y MEDIDAS",
                     "Cada cifra depende del corte, la cobertura histórica y la unidad de medida indicada.")))))
}
