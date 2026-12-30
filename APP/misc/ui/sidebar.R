# Navegación ----

.sidebar_crm <- function() {
  iconos_vista <- c(
    resumen = "gauge-high", oportunidades = "bullseye", notas = "list-check",
    consulta_cliente = "user", consulta_pedido = "receipt", historico_producto = "mug-hot",
    historico_pais = "location-dot", historico_cliente = "user-clock", historico_creador = "user-pen",
    kanban = "table-columns", contactos = "address-book", prospectos = "handshake",
    leads = "user-plus", clientes = "users",
    clientes_recuperar = "user-clock", descartados = "ban", conversiones = "right-left",
    cohortes = "people-arrows", analitica_rfm = "users-viewfinder", analitica_canasta = "basket-shopping",
    analitica_canales = "bullhorn", analitica_recompra = "rotate", analitica_valor = "gem",
    analitica_estacionalidad = "calendar-days", muestras = "vial", catalogos = "book",
    usuarios = "user-tie", tipologias = "tags", catalogo_paises = "earth-americas", productos = "mug-saucer",
    parametros = "sliders", tier_admin = "ranking-star", estado = "database", auditoria = "clock-rotate-left"
  )
  grupos <- lapply(match(.grupos_navegacion, names(.grupos)), function(i) {
    grupo <- .grupos[[i]]
    nombre <- names(.grupos)[i]
    hijos <- lapply(intersect(names(grupo), .vistas_navegacion), function(id) {
      bs4SidebarMenuSubItem(grupo[[id]]$titulo, tabName = id, icon = icon(iconos_vista[[id]]))
    })
    if (nombre == "Generalidades") {
      hijos <- c(hijos, list(bs4SidebarMenuSubItem("Comparación de indicadores", tabName = "comparacion_indicadores",
                                                   icon = icon("chart-bar"))))
    }
    if (nombre == "Gestión comercial") {
      hijos <- c(list(bs4SidebarMenuSubItem("Presupuesto", tabName = "presupuesto_cero",
                                            icon = icon("money-bill-trend-up"))), hijos)
    }
    do.call(bs4SidebarMenuItem, c(list(text = nombre, icon = icon(.iconos[i]), selected = FALSE), hijos))
  })
  inicio <- bs4SidebarMenuItem("Inicio", tabName = "inicio", icon = icon("house"), selected = TRUE)
  # Sin salto de línea: con el sidebar colapsado, un nombre partido en dos agranda su fila.
  menu <- do.call(bs4SidebarMenu, c(list(id = "navegacion"), list(inicio), grupos))
  menu <- htmltools::tagQuery(menu)$find("p")$addClass("text-nowrap")$resetSelected()$
    find(".nav-treeview i")$addClass("fa-fw")$allTags()
  bs4DashSidebar(status = "danger", expandOnHover = FALSE,
                 # Con el sidebar colapsado, el nombre de la opción aparece a la derecha del icono, sin taparlo.
                 tags$script(HTML(
                   '$(function() { $(".main-sidebar").tooltip({selector: "[title]", placement: "right",
                     container: "body", boundary: "window", trigger: "hover"}); });')),
                 # Una ayuda que no cabe a la derecha se abre hacia la izquierda.
                 tags$script(HTML(
                   'document.addEventListener("toggle", function(e) {
                      if (!e.target.matches(".rf-methodology")) return;
                      const panel = e.target.querySelector(".rf-help-panel");
                      panel.classList.remove("rf-help-panel--left");
                      panel.classList.toggle("rf-help-panel--left",
                                             panel.getBoundingClientRect().right > window.innerWidth);
                    }, true);')),
                 menu)
}
