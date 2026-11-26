# ============================================================
# MÓDULO: Coordinación (UI) — contenedor
# Contiene:
#   4.1 Detalle Presupuesto Interno
#   4.2 Detalle Presupuesto Externo
#   4.3 Matriz de Coordinación de Recursos
# ============================================================
mod_coordinacion_ui <- function(id) {
  ns <- NS(id)
  
  tabsetPanel(
    id = ns("pestanas_coordinacion"),
    
    tabPanel(
      title = "Detalle Presupuesto Interno",
      value = "tab_ppto_interno",
      icon = icon("file-invoice-dollar"),
      br(),
      mod_ppto_interno_ui(ns("ppto_interno"))
    ),
    
    tabPanel(
      title = "Detalle Presupuesto Externo",
      value = "tab_ppto_externo",
      icon = icon("hand-holding-usd"),
      br(),
      mod_ppto_externo_ui(ns("ppto_externo"))
    ),
    
    tabPanel(
      title = "Matriz de Coordinación de Recursos",
      value = "tab_matriz_coordinacion",
      icon = icon("table"),
      br(),
      mod_matriz_coordinacion_ui(ns("matriz_coordinacion"))
    )
  )
}