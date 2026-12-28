# Catálogo de navegación y dependencias ----

.vista <- function(titulo, fuente, nota = NULL, grafico = NULL, filtros = NULL) {
  list(titulo = titulo, fuente = fuente, nota = nota, grafico = grafico, filtros = filtros)
}

.grupos <- list(
  "Generalidades" = list(resumen = .vista("Resumen ejecutivo", "pedidos")),
  "Gestión comercial" = list(
    oportunidades = .vista("Oportunidades", "oportunidades",
                           "Adquisición, cross-selling y up-selling. Las sugerencias requieren aceptación autorizada."),
    negociaciones = .vista("Negociaciones y ofertas", "ofertas"),
    notas = .vista("Notas y tareas", "tareas")
  ),
  "Consultas individuales" = list(
    consulta_cliente = .vista("Clientes", "clientes"),
    consulta_pedido = .vista("Pedido", "pedidos"),
    consulta_producto = .vista("Producto", "lineas_pedido"),
    consulta_pais = .vista("País", "lineas_pedido")
  ),
  "Prospección" = list(
    kanban = .vista("Kanban", "empresas"), contactos = .vista("Contactos", "contactos"),
    prospectos = .vista("Prospectos", "empresas"), leads = .vista("Leads", "empresas"),
    prospectos_clientes = .vista("Clientes", "clientes_comerciales"),
    descartados = .vista("Descartados", "descartados"),
    conversiones = .vista("Conversión", "primer_pedido_cliente",
                          "Primera creación observada de un pedido 20000.", "cohortes"),
    embudo = .vista("Embudo comercial", "empresas")
  ),
  "Cohortes de clientes" = list(
    cohortes = .vista("Clientes nuevos por período", "primer_pedido_cliente",
      "Cada cliente cuenta en el período de su primer pedido observado. La cobertura histórica limita la cohorte.",
      "cohortes")
  ),
  "Muestras" = list(muestras = .vista("Muestras", "muestras")),
  "Clientes" = list(
    directorio = .vista("Directorio comercial", "clientes_comerciales"),
    individual = .vista("Consulta individual", "clientes_comerciales"),
    segmentacion = .vista("Segmentación", "tiers", "La consulta se realiza por cuenta individual.")
  ),
  "Pedidos y embarques" = list(
    pedidos = .vista("Pedidos", "pedidos", "Volumen y valor derivados de líneas elegibles.", "pedidos"),
    detalle = .vista("Detalle de pedidos", "lineas_pedido"),
    compromisos = .vista("Compromisos de embarque", "referencias_embarque",
      "Referencias candidatas de cabecera y línea. Su precedencia y cantidades comprometidas requieren validación."),
    ejecucion = .vista("Ejecución y cumplimiento", "embarques",
                       "El cumplimiento se calcula a partir del embarque efectivo conciliado con el compromiso.")
  ),
  "Rentabilidad" = list(
    margenes = .vista("Márgenes", "margenes", "Margen anticipado y MNFCC se presentan en sus unidades respectivas."),
    margen_cliente = .vista("Rentabilidad por cliente", "margenes"),
    margen_pais = .vista("Rentabilidad por país", "margenes"),
    atributos = .vista("Atributos comerciales", "lineas_pedido",
                       "Productos identificados por código, marca y nombre comercial.")
  ),
  "Potencial" = list(potencial = .vista("Potencial y penetración", "potencial")),
  "Mercados internacionales" = list(
    panorama = .vista("Panorama geográfico", "paises", "El mapa requiere equivalencias ISO verificadas."),
    paises = .vista("Países", "lineas_pedido", "País de destino y de origen según sus códigos fuente.", "destino"),
    evolucion = .vista("Evolución por mercado", "lineas_pedido",
                       "Pedidos distintos por mes de creación y código de destino.", "evolucion")
  ),
  "Administración" = list(
    catalogos = .vista("Catálogos", "unidades"), usuarios = .vista("Usuarios y comerciales", "responsables"),
    tipologias = .vista("Tipologías", "tipologias"), catalogo_paises = .vista("Catálogo de países", "paises_syscafe"),
    productos = .vista("Homologación de productos", "productos"),
    parametros = .vista("Parámetros comerciales", "parametros"),
    tier_admin = .vista("Administración de segmentación", "tiers"),
    estado = .vista("Estado de datos", "registro"), auditoria = .vista("Auditoría", "auditoria")
  )
)
.vistas <- do.call(c, unname(.grupos))
.grupos_navegacion <- setdiff(names(.grupos), c("Rentabilidad", "Potencial"))
.consultas_comerciales <- names(.grupos[["Consultas individuales"]])
.vistas_navegacion <- setdiff(names(do.call(c, unname(.grupos[.grupos_navegacion]))),
                              c("detalle", "compromisos", "ejecucion"))
.iconos <- c("clipboard-list", "briefcase", "magnifying-glass", "filter", "chart-gantt", "flask", "users", "ship",
             "chart-line", "calculator", "globe", "gear")

.fuente <- function(dominio, clave, campos = clave, pendiente = "Pendiente de fuente") {
  list(dominio = dominio, clave = clave, campos = campos, pendiente = pendiente)
}

.fuentes <- list(
  clientes = .fuente("operacional", "PerCod", c("PerCod", "PerRazSoc", "codigo_pais")),
  clientes_comerciales = .fuente("operacional", "PerCod",
                                 c("PerCod", "PerRazSoc", "codigo_pais", "fecha_creacion", "tiene_pedidos")),
  pedidos = .fuente("operacional", "pedido_id",
    c("pedido_id", "PdcCod", "PerCod", "fecha_creacion", "estado_original", "sacos", "valor", "moneda", "CiaCod")),
  lineas_pedido = .fuente("operacional", c("pedido_id", "PdcLin"),
    c("pedido_id", "PdcLin", "LinNegCod", "cantidad", "UMeCod", "sacos", "valor", "moneda", "PaiCodDtn", "PaiCodOri")),
  referencias_embarque = .fuente("operacional", c("pedido_id", "referencia"),
                                 c("pedido_id", "referencia", "origen", "periodo", "fecha")),
  primer_pedido_cliente = .fuente("operacional", "PerCod", c("PerCod", "pedido_id", "fecha_creacion", "cohorte")),
  cohortes_clientes = .fuente("operacional", "PerCod", c("PerCod", "cohorte")),
  volumen_cliente = .fuente("operacional", "PerCod", c("PerCod", "pedidos", "sacos")),
  offer_list = .fuente("operacional", c("CiaCod", "fecha", "secuencia"),
                       c("CiaCod", "fecha", "secuencia", "sacos", "calidad", "embarque", "precio", "notas")),
  unidades = .fuente("operacional", "UMeCod"), calidad = .fuente("operacional", "incidencia"),
  productos = .fuente("crm", "producto_id", pendiente = "Pendiente de homologación"),
  tiers = .fuente("crm", "evaluacion_id", pendiente = "Pendiente de homologación"),
  paises = .fuente("operacional", "iso2", pendiente = "Pendiente de homologación"),
  paises_syscafe = .fuente("operacional", "PaiCod"),
  embarques = .fuente("operacional", "registro_id"), lotes = .fuente("operacional", "registro_id"),
  facturas_exterior = .fuente("operacional", "registro_id"),
  facturas_exterior_lotes = .fuente("operacional", "registro_id"),
  facturas_nacionales_lotes = .fuente("operacional", "registro_id"),
  cartera_pedidos = .fuente("operacional", "registro_id"),
  cierres_financieros_ref = .fuente("operacional", "registro_id"),
  ciclo_pedido_eventos = .fuente("operacional", "evento_id",
                                 c("evento_id", "pedido_id", "PdcLin", "fecha", "etapa", "tipo")),
  margenes = .fuente("operacional", "margen_id"), presupuesto = .fuente("operacional", "meta_id"),
  potencial = .fuente("operacional", "potencial_id"), cartera = .fuente("operacional", "obligacion_id"),
  empresas = .fuente("crm", "empresa_id"), contactos = .fuente("crm", "contacto_id"),
  descartados = .fuente("crm", "evento_id"), oportunidades = .fuente("crm", "oportunidad_id"),
  ofertas = .fuente("crm", "oferta_id"), hechos_productos = .fuente("operacional", c("pedido_id", "PdcLin")),
  gestiones = .fuente("crm", "gestion_id"), tareas = .fuente("crm", "tarea_id"), notas = .fuente("crm", "nota_id"),
  muestras = .fuente("crm", "muestra_id"), remisiones = .fuente("crm", "remision_id"),
  evaluaciones = .fuente("crm", "evaluacion_id"), responsables = .fuente("crm", "actor_id"),
  tipologias = .fuente("crm", "codigo"), parametros = .fuente("crm", "version"),
  auditoria = .fuente("crm", "evento_id")
)

.ficha <- c("Identificación" = "clientes_comerciales", "Contactos" = "contactos",
            "Historial comercial" = "primer_pedido_cliente", "Pedidos" = "pedidos", "Embarques" = "embarques",
            "Productos" = "hechos_productos", "Volumen histórico" = "volumen_cliente",
            "Muestras" = "muestras", "Oportunidades" = "oportunidades", "Ofertas" = "ofertas",
            "Actividades" = "tareas",
            "Rentabilidad" = "margenes", "Presupuesto" = "presupuesto", "Potencial" = "potencial",
            "Cartera" = "cartera", "Notas" = "notas", "Tareas" = "tareas")

.dependencias_vista <- list(
  resumen = c("Clientes por cohorte" = "cohortes_clientes", "Distribución por comercial" = "responsables",
              "Embudo de conversión" = "empresas", "Compromisos" = "referencias_embarque"),
  embudo = c("Condición histórica de cliente" = "primer_pedido_cliente", "Descartes" = "descartados"),
  conversiones = c("Duración desde captación y origen" = "empresas", "Conversión por comercial" = "responsables"),
  muestras = c("Envíos" = "remisiones", "Evaluaciones" = "evaluaciones"),
  seguimiento = c("Historial de envío" = "remisiones", "Resultados" = "evaluaciones"),
  directorio = c("Responsable" = "responsables", "Tier" = "tiers", "Presupuesto" = "presupuesto"),
  cohortes = c("Parámetros de retención y reactivación" = "parametros"),
  detalle = c("Trazabilidad por lote" = "lotes"),
  ejecucion = c("Compromisos conciliables" = "referencias_embarque"),
  margen_cliente = c("Identidad comercial" = "clientes"),
  margen_pais = c("Homologación ISO" = "paises"),
  atributos = c("Homologación de productos" = "productos"),
  cumplimiento = c("Embarques efectivos" = "embarques"),
  potencial = c("Producto homologado" = "productos"),
  panorama = c("Clientes por país" = "clientes", "Destinos operacionales" = "lineas_pedido",
               "Margen por país" = "margenes"),
  paises = c("Equivalencias ISO" = "paises")
)

.acciones_pendientes <- list(
  kanban = c("Cambiar etapa", "Abrir detalle de empresa"),
  oportunidades = c("Editar", "Asignar responsable", "Registrar acción", "Aceptar sugerencia",
                    "Descartar sugerencia", "Cerrar oportunidad", "Consultar historial"),
  tareas = c("Asignar tarea", "Marcar finalizada"),
  envios = c("Registrar envío"), evaluaciones = c("Registrar evaluación")
)

# Colores de etapa y prioridad ----

.colores_etapa_crm <- c(CONTACTO = "#6C757D", PROSPECTO = "#E69F00", LEAD = "#0072B2",
                        CLIENTE = "#009E73", DESCARTADO = "#CC79A7")
.colores_prioridad_crm <- c(URGENTE = "#D55E00", IMPORTANTE = "#E69F00", MEDIA = "#0072B2", BAJA = "#009E73")

# Acciones de captura ----

.acciones <- list(contacto = list(titulo = "Crear contacto"), gestion = list(titulo = "Nueva gestión"),
                  oportunidad = list(titulo = "Nueva oportunidad"), muestra = list(titulo = "Nueva muestra"),
                  tarea = list(titulo = "Tareas y notas"))
