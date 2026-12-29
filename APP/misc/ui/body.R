# Cuerpo de Diferenciados ----

.body_crm <- function() {
  .contenido_tab <- function(contenido) tags$main(class = "template-main", .formulario_crm(contenido))
  analitica <- list(cohortes = CohortesUI, analitica_rfm = RfmvUI, analitica_canasta = CanastaUI,
                    analitica_canales = CanalesUI, analitica_recompra = RecompraUI, analitica_valor = ValorUI,
                    analitica_estacionalidad = EstacionalidadUI)
  tabs <- lapply(.vistas_navegacion, function(id) {
    vista <- .vistas[[id]]
    contenido <- if (id == "resumen") .ResumenEjecutivoUI(id) else
      if (id %in% .consultas_comerciales) .ConsultasComercialesUI("consultas_individuales", id) else
      if (id %in% .consultas_historicas) HistoricasUI(id) else
      if (id == "muestras") div(class = "crm-vista", h1("Muestras"), .nota("En construcción")) else
      if (id == "notas") TableroTareasUI(id) else
      if (id == "oportunidades") OportunidadesUI(id) else
      if (id %in% names(analitica)) analitica[[id]](id) else
      if (id %in% names(.grupos[["Analítica comercial"]])) .AnaliticaUI(vista) else
      if (id == "kanban") ProspeccionKanbanUI(id) else
      if (id == "conversiones") ConversionUI(id) else
      if (id %in% names(.prosp_vistas)) ProspeccionEtapaUI(id) else
      if (id %in% names(.gestion_vistas)) GestionUI(id, vista$titulo) else VistaUI(id, vista)
    bs4TabItem(tabName = id, .contenido_tab(contenido))
  })
  tabs <- c(tabs, list(bs4TabItem(tabName = "comparacion_indicadores",
                                  .contenido_tab(ComparacionIndicadoresUI("comparacion_indicadores")))))
  tabs <- c(list(bs4TabItem(tabName = "inicio", tags$main(class = "template-main", .InicioDiferenciadosUI()))),
            tabs, list(bs4TabItem(tabName = "presupuesto_cero",
                                  .contenido_tab(.PresupuestoCeroUI("presupuesto_cero")))))
  bs4DashBody(.recursos_compartidos, .overlay_crm, do.call(bs4TabItems, tabs))
}
