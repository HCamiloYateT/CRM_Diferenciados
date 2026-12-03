# Configuraciones iniciales ----

Sys.setenv(TZ = "America/Bogota")
options(encoding = "UTF-8", shiny.autoreload = FALSE)

# Librerías ----

library(shiny)
library(bs4Dash)

# Versiones y recursos compartidos ----

.ruta_app <- normalizePath(if (file.exists("global.R")) "." else "APP", mustWork = TRUE)
.raiz_crm <- dirname(.ruta_app)
.url_compartido <- paste0("https://raw.githubusercontent.com/HCamiloYateT/Compartido/",
                          "f95a29a33f3d2b36d19bae5a46bb89a01f61381e")
.url_compartido_pedidos <- paste0("https://raw.githubusercontent.com/HCamiloYateT/Compartido/",
                                  "78e6a22f97b9228b291558efaa37bc4776b89b54")
.compartido_local <- Sys.getenv("CRM_COMPARTIDO_DIR")
.banderas_locales <- nzchar(.compartido_local) && dir.exists(file.path(.compartido_local, "img", "banderas"))
.url_banderas <- if (.banderas_locales) "crm-marca/banderas" else paste0(.url_compartido_pedidos, "/img/banderas")
.logo_crm <- paste0(.url_compartido, "/img/logo2.png")
if (nzchar(.compartido_local)) {
  if (!file.exists(file.path(.compartido_local, "img", "logo2.png")) ||
      !file.exists(file.path(.compartido_local, "Styles", "style.css"))) {
    stop("CRM_COMPARTIDO_DIR debe señalar un checkout de Compartido.", call. = FALSE)
  }
  shiny::addResourcePath("crm-marca", file.path(.compartido_local, "img"))
  .logo_crm <- "crm-marca/logo2.png"
}

.incluir_recurso <- function(recurso, incluir, origen = .url_compartido, local = nzchar(.compartido_local)) {
  ruta <- if (local) file.path(.compartido_local, recurso) else
    paste0(origen, "/", recurso)
  tryCatch(shiny::tags$head(incluir(ruta)), error = function(e) {
    message("Recurso de Compartido no disponible: ", recurso)
    NULL
  })
}

# Impresiones ----

.titulo <- "CRM Diferenciados"
badge_estado <- "staging"

# Datos ----

source(file.path(.raiz_crm, "DataPrep.R"), local = TRUE)

# Sources ----

for (.archivo in c("config/vistas.R", "compartido/componentes.R", "datos/publicacion_ui.R",
                   "modules/vista.R", "modules/generalidades/resumen_ejecutivo/01_modulo.R", "modules/productos/datos.R", "modules/productos/cestas.R",
                   "modules/productos/modulo.R", "modules/gestion/datos.R", "modules/gestion/asesores.R", "modules/gestion/modulo.R",
                   "modules/operacion/constantes.R", "modules/operacion/funciones.R",
                   "modules/operacion/facturacion.R", "modules/operacion/cartera.R", "modules/operacion/cierre_financiero.R", "modules/operacion/trazabilidad.R", "modules/operacion/modulo.R",
                   "modules/orientacion.R", "modules/gestion_comercial/consultas.R", "modules/gestion_comercial/clientes.R",
                   "modules/gestion_comercial/presupuesto/00_datos.R",
                   "modules/gestion_comercial/presupuesto/01_modulo.R",
                   "modules/gestion_comercial/presupuesto/02_graficas.R", "modules/indicadores_mercado/constantes.R",
                   "modules/indicadores_mercado/datos.R", "modules/indicadores_mercado/modulos.R",
                   "modules/encabezado/00_header.R", "modules/encabezado/01_tabla_indicadores.R",
                   "modules/encabezado/02_notificaciones_tareas.R",
                   "modules/controlbar/01_filtros.R", "modules/controlbar/03_crear_nota.R",
                   "modules/gestion_comercial/notas_tareas/01_modulo.R", "modules/controlbar/03_editar_nota.R")) {
  source(file.path(.ruta_app, "misc", .archivo), local = TRUE)
}

.recursos_compartidos <- shiny::singleton(shiny::tagList(
  tags$span(hidden = NA, `data-rf-interactions` = "true"),
  if (.disponible_api("racafeForms", "racafeFormsDependencies")) racafeForms::racafeFormsDependencies(),
  if (.disponible_api("racafeModulos", "MenuAccionesDependencies")) racafeModulos::MenuAccionesDependencies(),
  .incluir_recurso("Styles/style.css", shiny::includeCSS),
  .incluir_recurso("Scripts/clipboard.js", shiny::includeScript),
  .incluir_recurso("Scripts/forms.js", shiny::includeScript),
  .incluir_recurso("Scripts/controlbar.js", shiny::includeScript),
  .incluir_recurso("Scripts/interactions.js", shiny::includeScript),
  .incluir_recurso("Scripts/crm-kanban.js", shiny::includeScript),
  .incluir_recurso("Styles/crm-nacional.css", shiny::includeCSS),
  .incluir_recurso("Styles/crm-diferenciados.css", shiny::includeCSS,
    origen = .url_compartido_pedidos, local = .banderas_locales),
  .incluir_recurso("Scripts/crm-diferenciados.js", shiny::includeScript),
  .incluir_recurso("Styles/mercado-pedido.css", shiny::includeCSS,
    origen = paste0("https://raw.githubusercontent.com/HCamiloYateT/Compartido/",
                    "d9b77e42e9754b8555c32e5b14757c152f97d04d"),
    local = {
      css <- file.path(.compartido_local, "Styles/mercado-pedido.css")
      nzchar(.compartido_local) && file.exists(css) &&
        any(grepl(".crm-mercado-dimensiones", readLines(css, warn = FALSE), fixed = TRUE))
    }),
  lapply(c("Styles/composicion-lineas.css", "Scripts/controles-colapsables.js"), function(recurso) {
    incluir <- if (endsWith(recurso, ".css")) shiny::includeCSS else shiny::includeScript
    css_local <- file.path(.compartido_local, "Styles/composicion-lineas.css")
    local <- nzchar(.compartido_local) && file.exists(file.path(.compartido_local, recurso)) &&
      file.exists(css_local) && any(grepl(".crm-lineas-toggle", readLines(css_local, warn = FALSE), fixed = TRUE))
    .incluir_recurso(recurso, incluir, origen = paste0("https://raw.githubusercontent.com/HCamiloYateT/Compartido/",
      "a3abde6c1e36fb3c1c72b5d108b39cc20839b7a0"), local = local)
  })
))

# Interfaz ----

for (.archivo in c("header.R", "sidebar.R", "body.R", "controlbar.R", "footer.R", "preloader.R")) {
  source(file.path(.ruta_app, "misc", "ui", .archivo), local = TRUE)
}
rm(.archivo)
