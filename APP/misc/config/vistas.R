# Catálogo de navegación y dependencias ----

.vista <- function(titulo, fuente, nota = NULL, filtros = NULL) {
  list(titulo = titulo, fuente = fuente, nota = nota, filtros = filtros)
}

.grupos <- list(
  "Generalidades" = list(resumen = .vista("Resumen ejecutivo", "pedidos")),
  "Gestión comercial" = list(
    oportunidades = .vista("Oportunidades", "oportunidades",
                           "Negocios esperados por cliente, medidos contra los pedidos registrados."),
    notas = .vista("Notas y tareas", "tareas")
  ),
  "Prospección" = list(
    kanban = .vista("Kanban", "empresas"), contactos = .vista("Contactos", "empresas"),
    prospectos = .vista("Prospectos", "empresas"), leads = .vista("Leads", "empresas"),
    clientes = .vista("Clientes", "empresas"),
    clientes_recuperar = .vista("Por recuperar", "empresas"), descartados = .vista("Descartados", "empresas"),
    conversiones = .vista("Conversión", "empresas")
  ),
  # En las vistas por construir, la nota describe el alcance propuesto.
  "Analítica comercial" = list(
    cohortes = .vista("Cohortes de clientes", "pedidos"),
    analitica_rfm = .vista("Segmentación RFMV de clientes", "margenes"),
    analitica_canasta = .vista("Canasta de productos", "lineas_pedido"),
    analitica_canales = .vista("Eficiencia por canal", "empresas"),
    analitica_recompra = .vista("Recompra y abandono", "pedidos"),
    analitica_valor = .vista("Valor del cliente", "margenes"),
    analitica_concentracion = .vista("Concentración de ventas", "pedidos", c(
      "Pregunta" = "¿Cuánto depende el negocio de pocos clientes, países o productos?",
      "Alcance propuesto" = "Curva de Pareto, participación de los principales y evolución de la dependencia.",
      "Datos" = "Disponibles.")),
    analitica_precio = .vista("Precio, volumen y mezcla", "margenes", c(
      "Pregunta" = "¿El margen cambió por precio, por volumen o por la mezcla de productos?",
      "Alcance propuesto" = "Descomposición de la variación entre dos períodos por cliente, país y producto.",
      "Datos" = "Márgenes disponibles por pedido. La mezcla necesita productos homologados.")),
    analitica_estacionalidad = .vista("Estacionalidad y pronóstico", "pedidos")
  ),
  "Muestras" = list(muestras = .vista("Muestras", "muestras")),
  "Rentabilidad" = list(
    margenes = .vista("Márgenes", "margenes", "Margen anticipado y MNFCC se presentan en sus unidades respectivas."),
    margen_cliente = .vista("Rentabilidad por cliente", "margenes"),
    margen_pais = .vista("Rentabilidad por país", "margenes"),
    atributos = .vista("Atributos comerciales", "lineas_pedido",
                       "Líneas identificadas por marca y nombre comercial.")
  ),
  "Potencial" = list(potencial = .vista("Potencial y penetración", "potencial")),
  "Consultas individuales" = list(
    consulta_pedido = .vista("Consulta por pedido", "pedidos"),
    consulta_cliente = .vista("Consulta por cliente", "clientes_comerciales")
  ),
  "Consultas históricas" = list(
    historico_producto = .vista("Producto", "lineas_pedido"),
    historico_pais = .vista("País de destino", "lineas_pedido"),
    historico_cliente = .vista("Cliente", "lineas_pedido"),
    historico_creador = .vista("Usuario creador", "lineas_pedido")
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
.consultas_historicas <- names(.grupos[["Consultas históricas"]])
.vistas_navegacion <- names(do.call(c, unname(.grupos[.grupos_navegacion])))
.iconos <- c("clipboard-list", "briefcase", "filter", "magnifying-glass-chart", "flask", "chart-line",
             "calculator", "magnifying-glass", "clock-rotate-left", "gear")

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
  empresa_eventos = .fuente("crm", "evento_id"), oportunidades = .fuente("crm", "oportunidad_id"),
  ofertas = .fuente("crm", "oferta_id"), hechos_productos = .fuente("operacional", c("pedido_id", "PdcLin")),
  gestiones = .fuente("crm", "gestion_id"), tareas = .fuente("crm", "tarea_id"), notas = .fuente("crm", "nota_id"),
  muestras = .fuente("crm", "muestra_id"), remisiones = .fuente("crm", "remision_id"),
  evaluaciones = .fuente("crm", "evaluacion_id"), responsables = .fuente("crm", "actor_id"),
  tipologias = .fuente("crm", "codigo"), parametros = .fuente("crm", "version"),
  auditoria = .fuente("crm", "evento_id")
)

.ficha <- c("Contactos" = "contactos",
            "Historial comercial" = "primer_pedido_cliente", "Pedidos" = "pedidos", "Embarques" = "embarques",
            "Productos" = "hechos_productos", "Volumen histórico" = "volumen_cliente",
            "Muestras" = "muestras", "Oportunidades" = "oportunidades", "Ofertas" = "ofertas",
            "Actividades" = "tareas",
            "Rentabilidad" = "margenes", "Presupuesto" = "presupuesto", "Potencial" = "potencial",
            "Cartera" = "cartera", "Notas" = "notas", "Tareas" = "tareas")

.dependencias_vista <- list(
  resumen = c("Clientes por cohorte" = "cohortes_clientes", "Distribución por comercial" = "responsables",
              "Etapas de prospección" = "empresas", "Compromisos" = "referencias_embarque"),
  kanban = c("Historial de etapas y gestiones" = "empresa_eventos", "Pedidos del cliente" = "pedidos"),
  conversiones = c("Historial de etapas" = "empresa_eventos", "Primer pedido" = "pedidos",
                   "Países" = "paises_syscafe"),
  muestras = c("Envíos" = "remisiones", "Evaluaciones" = "evaluaciones"),
  seguimiento = c("Historial de envío" = "remisiones", "Resultados" = "evaluaciones"),
  cohortes = c("Historial de etapas" = "empresa_eventos"),
  margen_cliente = c("Identidad comercial" = "clientes"),
  margen_pais = c("Homologación ISO" = "paises"),
  atributos = c("Homologación de productos" = "productos"),
  cumplimiento = c("Embarques efectivos" = "embarques"),
  potencial = c("Producto homologado" = "productos")
)

.acciones_pendientes <- list(
  oportunidades = c("Editar", "Asignar responsable", "Registrar acción", "Aceptar sugerencia",
                    "Descartar sugerencia", "Cerrar oportunidad", "Consultar historial"),
  tareas = c("Asignar tarea", "Marcar finalizada"),
  envios = c("Registrar envío"), evaluaciones = c("Registrar evaluación")
)

# Colores de etapa y prioridad ----

.etapas_crm <- c(CONTACTO = "Contacto", PROSPECTO = "Prospecto", LEAD = "Lead", CLIENTE_NUEVO = "Cliente nuevo",
                 CLIENTE_ACTIVO = "Cliente activo", A_RECUPERAR = "Por recuperar", DESCARTADO = "Descartado")
.colores_etapa_crm <- c(CONTACTO = "#6C757D", PROSPECTO = "#E69F00", LEAD = "#0072B2", CLIENTE_NUEVO = "#56B4E9",
                        CLIENTE_ACTIVO = "#009E73", A_RECUPERAR = "#D55E00", DESCARTADO = "#CC79A7")
.colores_prioridad_crm <- c(URGENTE = "#D55E00", IMPORTANTE = "#E69F00", MEDIA = "#0072B2", BAJA = "#009E73")

# Acciones de captura ----

.acciones <- list(contacto = list(titulo = "Crear contacto"), gestion = list(titulo = "Nueva gestión"),
                  oportunidad = list(titulo = "Nueva oportunidad"), muestra = list(titulo = "Nueva muestra"),
                  tarea = list(titulo = "Tareas y notas"))
