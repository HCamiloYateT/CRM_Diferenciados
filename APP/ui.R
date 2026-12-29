# Ensamble del dashboard ----

sidebar <- .sidebar_crm()
body <- .body_crm()

ui <- bs4DashPage(
  title = .titulo, dark = NULL, scrollToTop = TRUE, help = NULL,
  preloader = .preloaders$inicio,
  header = header,
  sidebar = sidebar,
  body = body,
  controlbar = controlbar,
  footer = footer
)
# Recursos externos opcionales desactivados, como en la plantilla.
tagList(htmltools::suppressDependencies("ionicons", "googlefonts"), ui)
