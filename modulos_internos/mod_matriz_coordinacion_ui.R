# ============================================================
# MÓDULO: Matriz de Coordinación de Recursos (UI) — sub-pestaña 4.3
# ============================================================
mod_matriz_coordinacion_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    h3("Presupuesto por Fuente de Financiamiento"),
    helpText("Consolida los rubros del presupuesto interno (Aporte UCACUE) y externo (Aporte Externo / Contrapartes)."),
    
    # ---- Botones de acción ----
    fluidRow(
      column(4, actionButton(ns("actualizar_matriz"), "Actualizar Matriz",
                             class = "btn-primary btn-margin",
                             icon = icon("sync"), width = "100%")),
      column(4, downloadButton(ns("descargar_matriz"), "Descargar Matriz (Excel)",
                               class = "btn-success btn-margin",
                               style = "width:100%;"))
    ),
    br(),
    
    # ---- Tabla principal estilo Excel ----
    box(
      title = "MATRIZ DE COORDINACIÓN DE RECURSOS",
      width = 12, status = "danger", solidHeader = TRUE,
      collapsible = TRUE, collapsed = FALSE,
      DTOutput(ns("tabla_matriz_excel")) %>% withSpinner()
    ),
    
    # ---- Firmas de responsabilidad ----
    box(
      title = "Firmas de Responsabilidad",
      width = 12, status = "danger", solidHeader = TRUE,
      fluidRow(
        column(4, textInput(ns("matriz_cedula_director"), "CÉDULA DIRECTOR:",
                            placeholder = "Ej: 0102030405", width = "100%")),
        column(4, textInput(ns("matriz_nombre_director"), "NOMBRE DIRECTOR:",
                            placeholder = "Nombres y apellidos", width = "100%")),
        column(4, tags$div(
          style = "padding-top:25px;",
          tags$strong("FIRMA DIRECTOR:"),
          tags$div(style = "border-bottom:1px solid #333; height:30px; margin-top:10px;")
        ))
      ),
      br(),
      fluidRow(
        column(4, actionButton(ns("guardar_matriz_firmas"), "Guardar Datos de Firma",
                               class = "btn-info btn-margin", icon = icon("save")))
      )
    ),
    
    # ---- Value Boxes de totales generales ----
    fluidRow(
      valueBoxOutput(ns("vb_aporte_externo"), width = 3),
      valueBoxOutput(ns("vb_aporte_uc"), width = 3),
      valueBoxOutput(ns("vb_total_efectivo"), width = 3),
      valueBoxOutput(ns("vb_total_general_matriz"), width = 3)
    )
  )
}