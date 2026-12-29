# Preloaders corporativos ----

# Una tarjeta por tipo de espera. Requieren racafeShiny 1.7.0: con una versión anterior la app abre sin ellos.
.preloaders <- if (.disponible_api("racafeShiny", "racafePreloaderAnimado")) {
  Map(function(gif, texto) racafeShiny::racafePreloaderAnimado(gif = gif, text = texto, tiempo = FALSE),
      c(inicio = 1, modulo = 3, consultar = 4, actualizar = 5, calculando = 7, guardar = 9, enviar = 13),
      c("Cargando aplicación", "Cargando módulo", "Consultando información", "Actualizando información",
        "Realizando cálculos", "Guardando información", "Enviando correo"))
}

# Muestra «Realizando cálculos» mientras R esté ocupado y ninguna otra tarjeta explique la espera. Esa tarjeta, la de
# módulo y la de consulta aparecen solo si la espera pasa de 0,6 s; las demás aparecen siempre.
.preloaders_ui <- if (length(.preloaders)) tagList(
  racafeShiny::racafeLoaderUI(startup = FALSE, busy = TRUE, animaciones = .preloaders["calculando"]),
  tags$style(HTML(paste0(
    "@keyframes crm-espera { from { opacity: 0; pointer-events: none; } }",
    "#rsh-loader-host, body > .waiter-overlay:has(img[src*='loading_module'], img[src*='querying_data'])",
    " { animation: crm-espera 1ms .6s both; }",
    # waiter fija la posición con medidas de la página: dentro de un panel la tarjeta debe ceñirse a él.
    ".crm-espera-panel { position: relative !important; min-height: 180px; }",
    ".crm-espera-panel > .waiter-overlay { inset: 0 !important; width: auto !important; height: auto !important; }")))
)

# Control ----

# Tarjeta que se abre y se cierra a mano. Con id cubre solo ese contenedor del módulo.
.preloader_manual <- function(session, tipo, id = NULL) {
  if (is.null(session) || !length(.preloaders)) return(list(show = function() NULL, hide = function() NULL))
  racafeShiny::racafeLoader(session, preloader = .preloaders[[tipo]], id = id)
}

# Tarjeta para el trabajo del ciclo actual: se cierra cuando Shiny termina de actualizar la pantalla, también con error.
.preloader <- function(session, tipo) {
  espera <- .preloader_manual(session, tipo)
  espera$show()
  if (!is.null(session)) session$onFlushed(espera$hide, once = TRUE)
}
