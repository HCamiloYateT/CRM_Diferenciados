# Ayudas de los controles de Analítica ----

# Qué significa cada control de una vista y qué cambia al moverlo. «comunes» vale para todas las vistas.
.ana_ayudas <- list(
  comunes = c(
    filtro_Responsable = "Comercial a cargo del cliente. Deja solo a los clientes de quienes elija.",
    filtro_pais = "País del cliente, no el destino de la carga.",
    filtro_region = "Región donde está el cliente, no el destino de la carga. Sale de su país.",
    filtro_comprador = paste("Qué hace el cliente con el café: importador, tostador, distribuidor, cadena o casa",
                             "comercializadora. Se asigna en Segmentación, en la ficha del cliente."),
    filtro_foco = paste("Prioridad comercial del cliente: estratégico, liquidez, valor agregado, bajo foco o",
                        "potencial. Se asigna en Segmentación, en la ficha del cliente."),
    filtro_Segmento = "Grupo del cliente en la Segmentación RFMV: qué tan reciente, seguido y rentable compra.",
    filtro_origen = "Canal por el que llegó el cliente. «Carga inicial»: ya compraba antes de este registro.",
    filtro_Estado = "Etapa actual en Prospección: cliente nuevo, activo, por recuperar o descartado."),
  cohortes = c(
    periodo = paste("La población inicial son los clientes del día anterior a la primera fecha. Los nuevos son los que",
                    "hacen su primer pedido entre las dos fechas."),
    cohorte = "Limita la tabla a la población inicial, a los clientes nuevos o a los reactivados del período.",
    estado = paste("Estado en la fecha final. Activo: dentro de su ventana de compra. Por recuperar: la superó, pero",
                   "sigue siendo cliente. Descartado: se cerró a mano."),
    medida = paste("Qué muestra cada celda del mapa: clientes activos, clientes sin descartar, clientes que compraron,",
                   "sacos, margen o pedidos por cliente."),
    `estados-valores` = paste("Cómo leer la tabla: en clientes, o en porcentaje sobre el estado inicial (fila), el",
                              "estado final (columna) o todos los clientes."),
    `estados-parte` = "Encendido, cada barra suma 100% y muestra la mezcla de estados. Apagado, muestra clientes."),
  analitica_rfm = c(
    corte = "La segmentación se calcula como si hoy fuera este día: no usa compras posteriores.",
    ventana = "Tiempo hacia atrás en el que se suman la frecuencia, el margen y los sacos de cada cliente.",
    desde = "Primer día de la ventana personalizada. Termina en la fecha de corte.",
    meses = "Cuánto tiempo atrás se mira el segmento anterior, para saber quién mejoró y quién empeoró.",
    poblacion = paste("Clientes que entran en todas las cifras. Inactivos: llevan sin comprar más que la ventana y al",
                      "menos 12 meses, o vienen en deterioro sin haber tenido valor alto. Descartados: se cerraron a",
                      "mano en Prospección."),
    medida = "Valor que comparan las barras entre un segmento y otro.",
    celda = "Lo que suma cada celda de las dos matrices: clientes, sacos o margen.",
    matriz_1 = "Las dos dimensiones que se cruzan, con puntajes de 1 (bajo) a 5 (alto).",
    matriz_2 = "Las dos dimensiones que se cruzan, con puntajes de 1 (bajo) a 5 (alto).",
    migracion = "Lo que suma cada celda: clientes que pasaron de un segmento a otro, sus sacos o su margen.",
    evolucion_medida = "Lo que suman las barras y el mapa en cada cierre de mes: clientes, sacos o margen.",
    evolucion_parte = "Encendido, cada barra suma 100% y muestra la mezcla. Apagado, muestra los valores."),
  analitica_canasta = c(
    periodo = "Solo entran las compras hechas entre estas dos fechas.",
    unidad = "Qué se considera una sola compra: los productos que coinciden en ella forman una canasta.",
    nivel = "Cómo se nombra el producto: por su nombre comercial o por su marca. No se homologan.",
    soporte = "Parte de las canastas que debe tener la combinación. Más alto: menos reglas, más comunes.",
    confianza = "De cada 100 canastas con el primer producto, cuántas deben tener también el segundo.",
    lift = paste("Cuántas veces más se compran juntos de lo que se esperaría por casualidad. Con 1 no hay relación;",
                 "con 2, es el doble."),
    canastas = "Canastas que deben tener los dos productos. Evita reglas basadas en pocos casos.",
    clientes = "Clientes distintos que deben comprar los dos productos. Evita reglas de un solo cliente.",
    adopcion = paste("Supuesto: qué parte del volumen potencial compraría el cliente. Solo cambia los sacos y el",
                     "margen de referencia."),
    antecedente = "Muestra solo las reglas que parten de estos productos: lo que el cliente ya compra.",
    consecuente = "Muestra solo las reglas que llevan a estos productos: lo que se le podría ofrecer.",
    medida = "Valor con el que se ordenan y se comparan los productos.",
    matriz = "Lo que muestra cada celda al cruzar dos productos.",
    burbuja = "Medida que define el tamaño de cada regla en la gráfica.",
    nodo = "Medida que define el tamaño de cada producto en la red.",
    regla = "Regla cuya evolución se muestra. También cambia al hacer clic en una regla de Asociaciones.",
    grano = "Tamaño de cada período de la evolución. Por mes hay más detalle y menos canastas en cada punto."),
  analitica_canales = c(
    adquisicion = "Entran los contactos que se registraron entre estas dos fechas.",
    corte = "Hasta qué día se miran sus pedidos, compras y descartes.",
    horizonte = paste("Días que se le dan a cada contacto desde su registro. Con un plazo fijo se comparan en igualdad",
                      "de condiciones los antiguos y los recientes."),
    filtro_origen = "Canal por el que llegó el contacto: feria, referencia, visita, correo, redes u otro.",
    medida = "Valor que comparan las barras entre un canal y otro.",
    hito = "Hasta qué momento se cuentan los días: primer pedido, primera compra o segunda compra.",
    salida = "Lo que se acumula en las curvas: contactos que hicieron su primer pedido o que se descartaron.",
    canal = "Canal de los contactos del mapa y de las barras de esta pestaña.",
    medida_cohorte = "Valor de cada celda, medido a los mismos días del registro de cada contacto."),
  analitica_recompra = c(
    corte = "Las alertas se calculan como si hoy fuera este día: no usan pedidos posteriores.",
    ventana = "Historia de pedidos con la que se mide el ciclo de cada cliente. Más corta: refleja su ritmo reciente.",
    horizonte = "Plazo en el que se calcula la probabilidad de un nuevo pedido.",
    poblacion = "Incluye o deja por fuera a los clientes descartados en Prospección.",
    medida = "Lo que suma cada celda: clientes, o sus sacos o margen de los últimos 12 meses.",
    desglose = "Dibuja una curva por grupo, para ver cuál vuelve a comprar más rápido.",
    parte = "Encendido, cada barra suma 100% y muestra la mezcla de alertas. Apagado, muestra clientes.",
    meses = "Cuánto tiempo atrás se mira la alerta anterior.",
    alerta = "Deja en la tabla solo a los clientes con estas alertas."),
  analitica_valor = c(
    corte = "El valor se calcula como si hoy fuera este día: no usa compras posteriores.",
    ventana = "Tiempo hacia atrás en el que se suman el margen y los sacos históricos.",
    horizonte = "Meses hacia adelante en los que se suma el margen esperado del cliente.",
    tasa = "Cuánto menos vale el dinero que llega dentro de un año. Más alta: el CLV baja.",
    dimension = "Característica con la que se forman los grupos de la gráfica y de la tabla.",
    medida = "Valor que comparan las barras entre un grupo y otro.",
    efecto = "Supuesto: cuánto aumentaría el CLV de los clientes con la inversión.",
    retorno = "Ganancia mínima exigida sobre lo invertido. Más alta: menor la inversión máxima."),
  analitica_estacionalidad = c(
    fuente = "De dónde salen los sacos: facturados, según el PyG, o pedidos vigentes por fecha de creación.",
    corte = "El pronóstico se calcula como si hoy fuera este día: no usa datos posteriores.",
    historia = "Cuántos meses hacia atrás se usan. Con menos de 36 no se mide la fuerza estacional.",
    horizonte = "Cuántos meses se pronostican. Entre más lejos, mayor la incertidumbre.",
    filtro_Cliente = "Muestra solo a los clientes elegidos.",
    filas = "Qué representa cada fila del mapa.",
    matriz = "Lo que muestra cada celda: sacos, la parte del año que cae en ese mes o su índice frente al promedio."))

# Pone la ayuda junto a la etiqueta de cada control; en los que no tienen etiqueta visible, a su lado. El icono es más
# pequeño que el de las secciones y el panel ocupa el ancho del control, para que no se corte en los bordes.
.ana_ayudar <- function(ui, id) {
  textos <- c(.ana_ayudas[[id]], .ana_ayudas$comunes)
  textos <- textos[!duplicated(names(textos))]
  q <- htmltools::tagQuery(ui)
  for (campo in names(textos)) {
    control <- paste0("#", id, "-", campo)
    etiqueta <- q$find(paste0(control, "-label"))
    interruptor <- !etiqueta$length()
    ayuda <- htmltools::tagQuery(.ayuda_crm(textos[[campo]], label = "Qué significa este control"))
    ayuda$addAttrs(style = "position:static!important;")
    ayuda$find("button")$addAttrs(
      style = "width:16px!important;height:16px!important;min-width:0!important;font-size:8px!important;")
    ayuda$find(".rf-help-panel")$addAttrs(style = paste0("right:0!important;max-width:none!important;",
      if (interruptor) "left:auto!important;width:170px!important;" else "left:0!important;width:auto!important;"))
    ayuda <- ayuda$allTags()
    if (interruptor) q$find(control)$parent()$addClass("position-relative")$append(ayuda) else
      if (etiqueta$hasClass("shiny-label-null")) etiqueta$parent()$before(ayuda) else
        etiqueta$after(ayuda)$parent()$addClass("position-relative")
  }
  # Shiny trae en inglés el formato que aparece sobre los rangos de fechas.
  q$find(".input-daterange")$find("input")$removeAttrs("title")$addAttrs(title = "Formato: dd/mm/aaaa")
  q$allTags()
}
