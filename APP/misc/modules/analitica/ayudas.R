# Ayudas de los controles de Analítica ----

# Qué significa cada control y qué cambia al moverlo. Solo lo llevan los que no se explican con su nombre.
.ana_ayudas <- list(
  analitica_rfm = c(
    corte = "La segmentación se calcula como si hoy fuera este día: no usa compras posteriores.",
    ventana = "Tiempo hacia atrás en el que se suman la frecuencia, el margen y los sacos de cada cliente.",
    meses = "Cuánto tiempo atrás se mira el segmento anterior, para saber quién mejoró y quién empeoró.",
    poblacion = paste("Clientes que entran en todas las cifras. Inactivos: llevan sin comprar más que la ventana y al",
                      "menos 12 meses, o vienen en deterioro sin haber tenido valor alto. Descartados: se cerraron a",
                      "mano en Prospección.")),
  analitica_canasta = c(
    unidad = "Qué se considera una sola compra: los productos que coinciden en ella forman una canasta.",
    nivel = "Cómo se nombra el producto: por su nombre comercial o por su marca. No se homologan.",
    filtro_Segmento = paste("Grupo del cliente en la Segmentación RFMV: qué tan reciente, seguido y rentable compra.",
                            "Las reglas se calculan solo con los segmentos elegidos."),
    soporte = "Parte de las canastas que debe tener la combinación. Más alto: menos reglas, más comunes.",
    confianza = "De cada 100 canastas con el primer producto, cuántas deben tener también el segundo.",
    lift = paste("Cuántas veces más se compran juntos de lo que se esperaría por casualidad. Con 1 no hay relación;",
                 "con 2, es el doble."),
    canastas = "Canastas que deben tener los dos productos. Evita reglas basadas en pocos casos.",
    clientes = "Clientes distintos que deben comprar los dos productos. Evita reglas de un solo cliente.",
    adopcion = paste("Supuesto: qué parte del volumen potencial compraría el cliente. Solo cambia los sacos y el",
                     "margen de referencia."),
    antecedente = "Muestra solo las reglas que parten de estos productos: lo que el cliente ya compra.",
    consecuente = "Muestra solo las reglas que llevan a estos productos: lo que se le podría ofrecer."))

# Pone la ayuda junto a la etiqueta de cada control. El icono es más pequeño que el de las secciones y el panel ocupa el
# ancho del control, para que no se corte en los bordes.
.ana_ayudar <- function(ui, id) {
  textos <- .ana_ayudas[[id]]
  q <- htmltools::tagQuery(ui)
  for (campo in names(textos)) {
    ayuda <- htmltools::tagQuery(.ayuda_crm(textos[[campo]], label = "Qué significa este control"))
    ayuda$addAttrs(style = "position:static!important;")
    ayuda$find("button")$addAttrs(
      style = "width:16px!important;height:16px!important;min-width:0!important;font-size:8px!important;")
    ayuda$find(".rf-help-panel")$addAttrs(
      style = "right:0!important;max-width:none!important;left:0!important;width:auto!important;")
    q$find(paste0("#", id, "-", campo, "-label"))$after(ayuda$allTags())$parent()$addClass("position-relative")
  }
  # Shiny trae en inglés el formato que aparece sobre los rangos de fechas.
  q$find(".input-daterange")$find("input")$removeAttrs("title")$addAttrs(title = "Formato: dd/mm/aaaa")
  q$allTags()
}
