# Encabezado: identidad y acciones a la izquierda, menús a la derecha ----

.escala_header <- function(titulo, colores) {
  tagList(tags$strong(titulo), lapply(names(colores), function(nombre) {
    div(tags$span(class = "kb-scale-swatch", style = paste0("background:", colores[[nombre]])), nombre)
  }))
}

header <- bs4DashNavbar(
  status = "white", border = FALSE, controlbarIcon = icon("gears"),
  # Solo el logo enlaza al portal; dashboardBrand() enlazaría también el título.
  title = div(class = "brand-link template-brand",
              tags$a(href = url_portal, target = "_blank", tags$img(src = .logo_crm, alt = "Portal de analítica")),
              tags$span(class = "brand-text", .titulo)),
  leftUi = tags$li(
    class = "dropdown template-user",
    uiOutput("user", inline = TRUE),
    tags$span(class = "template-user-separador", `aria-hidden` = "true", "|"),
    uiOutput("groups", inline = TRUE),
    div(
      class = "template-acciones",
      .boton_header("actualizar", "Actualizar corte operacional", "sync"),
      tagAppendAttributes(
        racafeForms::racafeButtonDownload("descarga_clientes", label = NULL, icon = "users",
                                          variant = "ghost", size = "md"),
        title = "Descargar clientes", `aria-label` = "Descargar clientes"
      ),
      .GlosarioHeaderUI(),
      div(class = "dropdown",
          tagAppendAttributes(.boton_header("escalas_color", "Escalas de color", "palette"),
                              `data-toggle` = "dropdown", `aria-haspopup` = "true", `aria-expanded` = "false"),
          div(class = "dropdown-menu kb-scale-menu",
              .escala_header("ETAPA DE LA ENTIDAD", stats::setNames(.colores_etapa_crm, .etapas_crm)),
              tags$hr(),
              .escala_header("PRIORIDAD DE TAREAS", .colores_prioridad_crm)))
    )
  ),
  rightUi = tagList(
    if (.MenuIndicadoresCorporativo()) {
      racafeModulos::MenuHeaderUI("MenuIndicadores", icon = icon("arrow-trend-up"),
                                  min_width = "400px", title = "Indicadores")
    } else {
      tags$li(class = "nav-item dropdown", .boton_header("abrir_indicadores", "Indicadores", "arrow-trend-up"))
    },
    .SeguimientoHeaderUI()
  )
)
