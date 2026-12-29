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
                          "7ca822ed8c5c3bb7c8c7579e17b88e792e2cbb59")
.compartido_local <- Sys.getenv("CRM_COMPARTIDO_DIR")
.url_imagenes <- paste0(.url_compartido, "/img")
if (nzchar(.compartido_local)) {
  if (!all(file.exists(file.path(.compartido_local, c("img/logo2.png", "img/banderas", "Styles/style.css"))))) {
    stop("CRM_COMPARTIDO_DIR debe señalar un checkout de Compartido.", call. = FALSE)
  }
  shiny::addResourcePath("crm-marca", file.path(.compartido_local, "img"))
  .url_imagenes <- "crm-marca"
}
.url_banderas <- paste0(.url_imagenes, "/banderas")
.logo_crm <- paste0(.url_imagenes, "/logo2.png")

.incluir_recurso <- function(recurso) {
  incluir <- if (endsWith(recurso, ".css")) shiny::includeCSS else shiny::includeScript
  ruta <- paste0(if (nzchar(.compartido_local)) .compartido_local else .url_compartido, "/", recurso)
  tryCatch(shiny::tags$head(incluir(ruta)), error = function(e) {
    message("Recurso de Compartido no disponible: ", recurso)
    NULL
  })
}

# Impresiones ----

.titulo <- "CRM Diferenciados"
badge_estado <- "staging"
url_portal <- "https://analitica.racafe.com/PortalAnalitica/"

# Datos ----

source(file.path(.raiz_crm, "DataPrep.R"), local = TRUE)

# Sources ----

for (.archivo in c("config/vistas.R", "compartido/componentes.R", "datos/publicacion_ui.R",
                   "modules/vista.R", "modules/generalidades/resumen_ejecutivo/01_modulo.R",
                   "modules/gestion/datos.R", "modules/gestion/asesores.R",
                   "modules/gestion/correo.R",
                   "modules/gestion/modulo.R",
                   "modules/operacion/funciones.R",
                   "modules/operacion/facturacion.R", "modules/operacion/cartera.R",
                   "modules/operacion/cierre_financiero.R",
                   "modules/operacion/trazabilidad.R",
                   "modules/orientacion.R", "modules/consultas/individuales.R",
                   "modules/consultas/segmentos.R", "modules/consultas/historicas.R",
                   "modules/gestion_comercial/presupuesto/00_datos.R",
                   "modules/gestion_comercial/presupuesto/01_modulo.R",
                   "modules/gestion_comercial/presupuesto/02_graficas.R",
                   "modules/gestion_comercial/oportunidades/01_modulo.R", "modules/prospeccion/00_datos.R",
                   "modules/prospeccion/01_simulacion.R", "modules/prospeccion/02_acciones.R",
                   "modules/prospeccion/03_vistas.R", "modules/prospeccion/04_etapas.R",
                   "modules/prospeccion/05_edicion.R", "modules/prospeccion/06_conversion.R",
                   "modules/prospeccion/07_relacionamiento.R", "modules/analitica/comun.R",
                   "modules/analitica/ayudas.R",
                   "modules/analitica/cohortes_estados.R",
                   "modules/analitica/cohortes.R", "modules/analitica/rfmv.R",
                   "modules/analitica/canasta_datos.R", "modules/analitica/canasta.R",
                   "modules/analitica/canales.R", "modules/analitica/recompra.R",
                   "modules/analitica/valor.R", "modules/analitica/estacionalidad_datos.R",
                   "modules/analitica/estacionalidad.R",
                   "modules/indicadores_mercado/constantes.R",
                   "modules/indicadores_mercado/datos.R", "modules/indicadores_mercado/modulos.R",
                   "modules/encabezado/00_header.R", "modules/encabezado/01_tabla_indicadores.R",
                   "modules/encabezado/02_notificaciones_tareas.R",
                   "modules/controlbar/01_filtros.R", "modules/controlbar/02_oportunidad.R",
                   "modules/controlbar/03_crear_nota.R",
                   "modules/gestion_comercial/notas_tareas/01_modulo.R", "modules/controlbar/03_editar_nota.R")) {
  source(file.path(.ruta_app, "misc", .archivo), local = TRUE)
}

.recursos_compartidos <- shiny::singleton(shiny::tagList(
  tags$span(hidden = NA, `data-rf-interactions` = "true"),
  if (.disponible_api("racafeForms", "racafeFormsDependencies")) racafeForms::racafeFormsDependencies(),
  if (.disponible_api("racafeModulos", "MenuAccionesDependencies")) racafeModulos::MenuAccionesDependencies(),
  lapply(c("Styles/style.css", "Scripts/clipboard.js", "Scripts/forms.js", "Scripts/controlbar.js",
           "Scripts/interactions.js", "Scripts/crm-kanban.js", "Styles/crm-nacional.css",
           "Styles/crm-diferenciados.css", "Scripts/crm-diferenciados.js", "Styles/mercado-pedido.css",
           "Styles/composicion-lineas.css", "Scripts/controles-colapsables.js",
           "Styles/plantilla.css"), .incluir_recurso)
))

# Interfaz ----

for (.archivo in c("header.R", "sidebar.R", "body.R", "controlbar.R", "footer.R", "preloader.R")) {
  source(file.path(.ruta_app, "misc", "ui", .archivo), local = TRUE)
}
rm(.archivo)
