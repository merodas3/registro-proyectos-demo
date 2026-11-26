# ============================================================
# MÓDULO: Detalle Presupuesto Externo (UI) — sub-pestaña 4.2
# ============================================================
mod_ppto_externo_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    h3("Detalle Presupuesto Externo (Aportes de Instituciones Colaboradoras)"),
    helpText("Registre los aportes de instituciones externas, tanto en efectivo como valorados (recursos económicos, equipos e insumos o trabajo técnico, debidamente valorados y respaldados)."),
    tags$div(class = "alert alert-info",
             tags$strong("Bases v6, secciones 3, 7.1 y 8: "),
             "los fondos externos son una FUENTE de financiamiento, no un rubro. Indique en qué rubro se usa cada aporte, ",
             "conforme a la carta de compromiso o al convenio. En las Categorías A y C la contraparte debe ser, como mínimo, ",
             "el 50 % del monto solicitado a la UCACUE (relación 1 a 0,5). La Categoría B no exige contraparte."),
    
    # Contenedor dinámico de instituciones
    div(id = ns("instituciones_container"), style = "margin-bottom: 15px;"),
    
    fluidRow(
      column(width = 12,
             actionButton(ns("agregar_institucion"), "Agregar Institución",
                          class = "btn-primary", icon = icon("plus")),
             br(), br())
    ),
    
    fluidRow(
      column(width = 4, actionButton(ns("limpiar_coordinaciones"), "Limpiar Coordinaciones",
                                     class = "btn-warning", icon = icon("eraser"))),
      column(width = 4, actionButton(ns("calcular_total"), "Calcular Total Aportes",
                                     class = "btn-success", icon = icon("dollar-sign"))),
      column(width = 4, actionButton(ns("guardar_coordinaciones"), "Guardar Coordinaciones",
                                     class = "btn-info", icon = icon("save")))
    )
  )
}