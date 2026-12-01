# Guía de inicio ----

.InicioDiferenciadosUI <- function() {
  secciones <- c(
    "Generalidades" = "Resumen ejecutivo de la línea 20000 y comparación de referencias del mercado.",
    "Gestión comercial" = paste("Presupuesto provisional, oportunidades, actividades, tareas y notas.",
                                "El presupuesto en sacos se compara con la programación mensual de embarques."),
    "Prospección" = paste("Seguimiento por Kanban, contactos, prospectos, leads, clientes y descartados.",
                           "La conversión se observa en el primer pedido; los flujos de gestión requieren datos."),
    "Cohortes de clientes" = paste("Identifica clientes nuevos por la fecha de su primera compra observada.",
                                   "Una cobertura histórica incompleta limita esta identificación."),
    "Productos" = paste("Marcas y nombres comerciales independientes, ventas cruzadas y calidad.",
                        "El volumen sin atribución se conserva y las asociaciones requieren revisión comercial."),
    "Muestras" = "Solicitudes, envíos y evaluaciones. El circuito y sus responsables siguen por validar.",
    "Clientes" = "Directorio y consulta por código de cliente. Cada código corresponde a una cuenta individual.",
    "Pedidos y embarques" = "Creación, compromisos y ejecución efectiva se muestran con sus calendarios propios.",
    "Rentabilidad" = "Margen anticipado y FCC requieren fuentes, unidades y asignaciones verificables.",
    "Potencial" = "El potencial y la penetración requieren denominadores comparables.",
    "Mercados internacionales" = "País del cliente y destinos se conservan separados; los mapas dependen de ISO.",
    "Administración" = "Catálogos, fuentes, auditoría y homologaciones, según el acceso y los datos disponibles."
  )
  iconos <- c("clipboard-list", "briefcase", "filter", "chart-gantt", "boxes-stacked", "flask",
              "users", "ship", "chart-line", "calculator", "globe", "gear")
  alcance <- paste("El CRM analiza la línea original 20000. Actualizar vuelve a leer el corte publicado.",
                   "Los indicadores de mercado se consultan desde su menú en el encabezado.")
  if (!.disponible_api("racafeForms", "racafeInfoGrid")) {
    return(div(class = "crm-vista", shiny::h1(.titulo), .nota(alcance),
               div(class = "crm-form-grid", lapply(seq_along(secciones), function(i) {
                 div(class = "crm-panel", shiny::h2(names(secciones)[i]), shiny::tags$p(secciones[i]))
               }))))
  }

  shiny::div(class = "crm-vista",
    racafeForms::racafeForm(id = "inicio_diferenciados", variant = "plain",
      racafeForms::racafePanel(title = "CRM Diferenciados · Información para la gestión comercial",
        variant = "highlighted", padding = "comfortable", shiny::tags$p(alcance)),
      racafeForms::racafePanel(title = "Consulta y actualización de la información", variant = "muted",
        racafeForms::racafeInfoGrid(columns = 2,
          racafeForms::racafeInfoItem("ALCANCE DE LA CONSULTA",
            "La barra lateral derecha reúne los filtros. Cada vista conserva su período y grano de análisis."),
          racafeForms::racafeInfoItem("DISPONIBILIDAD DE LOS DATOS",
            "La sesión usa el corte disponible. Una nueva publicación se incorpora con Actualizar."))),
      shiny::tags$h3("Secciones de la plataforma"),
      racafeForms::racafeInfoGrid(columns = 2, lapply(seq_along(secciones), function(i) {
        simbolo <- shiny::tagAppendAttributes(shiny::icon(iconos[i]), class = "text-danger")
        racafeForms::racafeCard(title = toupper(names(secciones)[i]), variant = "default", padding = "normal",
                                icon = simbolo, shiny::tags$p(secciones[i]))
      })),
      racafeForms::racafePanel(title = "Criterios para interpretar los resultados",
        racafeForms::racafeInfoGrid(columns = 2,
          racafeForms::racafeInfoItem("PEDIDOS Y EJECUCIÓN",
            "La fecha de creación y la fecha de embarque efectivo corresponden a hechos distintos."),
          racafeForms::racafeInfoItem("COBERTURA Y MEDIDAS",
            "Cada cifra depende del corte, la cobertura histórica y la unidad de medida indicada.")))))
}
