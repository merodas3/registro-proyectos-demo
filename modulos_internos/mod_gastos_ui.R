# ============================================================
# MÓDULO: Registro de Gastos (UI) — sub-pestaña 3.3
# ============================================================
mod_gastos_ui <- function(id) {
  ns <- NS(id)
  
  fluidRow(
    box(
      title = "Registro de Gastos por Actividad",
      width = 12,
      status = "danger",
      solidHeader = TRUE,
      collapsible = TRUE,
      collapsed = FALSE,
      
      fluidRow(
        column(8, uiOutput(ns("proyecto_activo_gasto_ui"))),
        column(2, actionButton(ns("modo_edicion_gasto"), "Editar Seleccionado",
                               class = "btn-warning btn-margin", icon = icon("edit"))),
        column(2, actionButton(ns("cancelar_edicion_gasto"), "Cancelar Edición",
                               class = "btn-secondary btn-margin", icon = icon("times")))
      ),
      
      uiOutput(ns("modo_edicion_gasto_indicador")),
      
      fluidRow(
        column(12, selectInput(ns("actividad_gasto"),
                               "Actividad a la que se liga el gasto:",
                               choices = NULL, width = "100%"))
      ),
      fluidRow(
        column(12, uiOutput(ns("info_output_gasto")))
      ),
      fluidRow(
        column(12, uiOutput(ns("info_actividad_gasto")))
      ),
      
      fluidRow(
        column(4, textInput(ns("descripcion_gasto"), "Descripción del Gasto:",
                            placeholder = "Ej: Licencia software HL7, Servidor, Movilización...")),
        column(2, selectInput(ns("anio_gasto"), "Año:",
                              choices = seq(as.integer(format(Sys.Date(), "%Y")) - 2, as.integer(format(Sys.Date(), "%Y")) + 5),
                              selected = as.integer(format(Sys.Date(), "%Y")))),
        column(3, textInput(ns("partida_presupuestaria"), "N° Partida Presupuestaria:",
                            placeholder = "Ej: 242014")),
        column(3, selectInput(ns("tipos_gasto"), "Rubro (igual que el Presupuesto Interno):", choices = TIPOS_APORTE))
      ),
      
      box(
        title = "Distribución Presupuesto",
        width = 12,
        status = "danger",
        solidHeader = TRUE,
        collapsible = TRUE,
        collapsed = FALSE,
        fluidRow(
          column(12,
                 h5("Distribución Mensual del Presupuesto ($)"),
                 fluidRow(
                   column(2, numericInput(ns("ene_gasto"), "Ene:", value = 0, min = 0, step = 0.01)),
                   column(2, numericInput(ns("feb_gasto"), "Feb:", value = 0, min = 0, step = 0.01)),
                   column(2, numericInput(ns("mar_gasto"), "Mar:", value = 0, min = 0, step = 0.01)),
                   column(2, numericInput(ns("abr_gasto"), "Abr:", value = 0, min = 0, step = 0.01)),
                   column(2, numericInput(ns("may_gasto"), "May:", value = 0, min = 0, step = 0.01)),
                   column(2, numericInput(ns("jun_gasto"), "Jun:", value = 0, min = 0, step = 0.01))
                 ),
                 fluidRow(
                   column(2, numericInput(ns("jul_gasto"), "Jul:", value = 0, min = 0, step = 0.01)),
                   column(2, numericInput(ns("ago_gasto"), "Ago:", value = 0, min = 0, step = 0.01)),
                   column(2, numericInput(ns("sep_gasto"), "Sep:", value = 0, min = 0, step = 0.01)),
                   column(2, numericInput(ns("oct_gasto"), "Oct:", value = 0, min = 0, step = 0.01)),
                   column(2, numericInput(ns("nov_gasto"), "Nov:", value = 0, min = 0, step = 0.01)),
                   column(2, numericInput(ns("dic_gasto"), "Dic:", value = 0, min = 0, step = 0.01))
                 ),
                 fluidRow(
                   column(6,
                          h5("Total Presupuesto calculado:"),
                          uiOutput(ns("indicador_total_gasto"))
                   )
                 )
          )
        )
      ),
      
      fluidRow(
        column(12,
               actionButton(ns("agregar_gasto"), "Registrar Gasto",
                            class = "btn-primary btn-margin", icon = icon("plus")),
               actionButton(ns("actualizar_gasto"), "Guardar Cambios",
                            class = "btn-warning btn-margin", icon = icon("refresh")),
               actionButton(ns("eliminar_gasto"), "Eliminar Gasto",
                            class = "btn-danger btn-margin", icon = icon("trash")),
               actionButton(ns("limpiar_gasto"), "Limpiar Formulario",
                            class = "btn-info btn-margin", icon = icon("eraser"))
        )
      ),
      
      hr(),
      fluidRow(
        box(
          title = "Gastos Registrados por Actividad (detalle)",
          width = 12, status = "danger", solidHeader = TRUE,
          collapsible = TRUE, collapsed = FALSE,
          DTOutput(ns("tabla_gastos")) %>% withSpinner()
        )
      ),
      
      hr(),
      fluidRow(
        box(
          title = "Distribución Mensual de Gastos por Actividad ($)",
          width = 12,
          status = "danger",
          solidHeader = TRUE,
          collapsible = TRUE,
          collapsed = FALSE,
          DTOutput(ns("tabla_distribucion_mensual_gastos")) %>% withSpinner()
        )
      ),
      
      fluidRow(
        box(
          title = "Resumen de Presupuesto",
          width = 12,
          status = "success",
          solidHeader = TRUE,
          collapsible = TRUE,
          collapsed = FALSE,
          fluidRow(
            column(4, valueBoxOutput(ns("vb_total_presupuesto_actividades"), width = 12)),
            column(4, valueBoxOutput(ns("vb_total_gastos_registrados"), width = 12)),
            column(4, valueBoxOutput(ns("vb_diferencia_presupuesto"), width = 12))
          )
        )
      )
    )
  )
}