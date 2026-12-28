# Badge de entorno y pie corporativo ----

footer <- bs4DashFooter(
  left = tags$span(class = paste0("app-badge app-badge--", badge_estado), toupper(badge_estado)),
  right = tags$img(src = paste0(.url_imagenes, "/logo.png"), alt = "Racafé", height = "40"),
  fixed = TRUE
)
