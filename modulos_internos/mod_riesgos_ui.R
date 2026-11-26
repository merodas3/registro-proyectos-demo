# ============================================================
# MÓDULO: Riesgos (UI) — sub-pestaña 3.4
# ============================================================
mod_riesgos_ui <- function(id) {
  ns <- NS(id)
  
  fluidRow(
    box(
      title = con_ayuda("Matriz de Riesgos", "riesgos"),
      width = 12,
      status = "danger",
      solidHeader = TRUE,
      
      fluidRow(
        column(8, uiOutput(ns("proyecto_activo_riesgos_ui"))),
        column(2, actionButton(ns("crear_nuevos_riesgos"), "Nuevo Registro",
                               class = "btn-success btn-margin", icon = icon("plus"))),
        column(2, actionButton(ns("cancelar_edicion_riesgo"), "Cancelar Edición",
                               class = "btn-secondary btn-margin", icon = icon("times")))
      ),
      
      uiOutput(ns("modo_edicion_riesgo_indicador")),
      
      h4("Registro de Riesgos"),
      fluidRow(
        column(12, uiOutput(ns("riesgo_output_ui")))
      ),
      
      fluidRow(
        column(3, selectInput(ns("factor"), "Factor:",
                              choices = c("Interno", "Externo"))),
        column(3, textInput(ns("descripcion_riesgo"), "Descripción del Riesgo:*")),
        column(2, selectInput(ns("probabilidad"), "Probabilidad:",
                              choices = c("Baja", "Media", "Alta"))),
        column(2, selectInput(ns("impacto"), "Impacto:",
                              choices = c("Bajo", "Medio", "Alto"))),
        column(2, h5("Severidad Calculada:"), uiOutput(ns("severidad_calc")))
      ),
      fluidRow(
        column(6, textAreaInput(ns("acciones_mitigacion"), "Acciones de Mitigación:",
                                rows = 3)),
        column(3, selectInput(ns("estado_riesgo"), "Estado:",
                              choices = c("No Iniciado", "Iniciado", "En espera",
                                          "Mitigado", "Finalizado"))),
        column(3, textInput(ns("responsable_riesgo"), "Responsable:"))
      ),
      
      br(),
      fluidRow(
        column(2, actionButton(ns("agregar_riesgo"), "Agregar Riesgo",
                               class = "btn-primary btn-margin", icon = icon("plus"))),
        column(2, actionButton(ns("modo_edicion_riesgo"), "Editar Seleccionado",
                               class = "btn-warning btn-margin", icon = icon("edit"))),
        column(2, actionButton(ns("actualizar_riesgo"), "Actualizar Riesgo",
                               class = "btn-warning btn-margin", icon = icon("refresh"))),
        column(2, actionButton(ns("eliminar_riesgo"), "Eliminar Riesgo",
                               class = "btn-danger btn-margin", icon = icon("trash"))),
        column(2, actionButton(ns("guardar_riesgo"), "Guardar Matriz",
                               class = "btn-info btn-margin", icon = icon("save"))),
        column(2, actionButton(ns("limpiar_riesgo"), "Limpiar Formulario",
                               class = "btn-danger btn-margin", icon = icon("eraser")))
      ),
      
      hr(),
      fluidRow(
        box(
          title = "Riesgos Registrados",
          width = 12,
          status = "danger",
          solidHeader = TRUE,
          DTOutput(ns("tabla_riesgos")) %>% withSpinner()
        )
      )
    )
  )
}