# ============================================================
# MÓDULO: Planificación (UI) — contenedor
# Contiene:
#   3.1 Objetivos y Meta
#   3.2 Cronograma
#   3.3 Registro de Gastos
#   3.4 Riesgos
#   3.5 Registro de Indicadores
# ============================================================
mod_planificacion_ui <- function(id) {
  ns <- NS(id)
  
  tabsetPanel(
    id = ns("pestanas_planificacion"),
    
    tabPanel(
      title = "Objetivos y Meta",
      value = "tab_plan_objetivos",
      icon = icon("bullseye"),
      br(),
      mod_objetivos_meta_ui(ns("objetivos_meta"))
    ),
    
    tabPanel(
      title = "Cronograma",
      value = "tab_plan_cronograma",
      icon = icon("calendar"),
      br(),
      mod_cronograma_ui(ns("cronograma"))
    ),
    
    tabPanel(
      title = "Registro de Gastos",
      value = "tab_plan_gastos",
      icon = icon("receipt"),
      br(),
      mod_gastos_ui(ns("gastos"))
    ),
    
    tabPanel(
      title = "Riesgos",
      value = "tab_plan_riesgos",
      icon = icon("exclamation-triangle"),
      br(),
      mod_riesgos_ui(ns("riesgos"))
    ),
    
    tabPanel(
      title = "Registro de Indicadores",
      value = "tab_plan_indicadores",
      icon = icon("chart-line"),
      br(),
      mod_indicadores_ui(ns("indicadores"))
    )
  )
}