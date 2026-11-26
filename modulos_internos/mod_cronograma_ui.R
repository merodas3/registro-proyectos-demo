# ============================================================
# MÓDULO: Cronograma (UI) — sub-pestaña 3.2
# ============================================================
mod_cronograma_ui <- function(id) {
  ns <- NS(id)
  
  fluidRow(
    box(
      title = con_ayuda("Cronograma de Planificación de Actividades y Presupuesto", "cronograma"),
      width = 12,
      status = "danger",
      solidHeader = TRUE,
      collapsible = TRUE,
      collapsed = FALSE,
      
      fluidRow(
        column(8, uiOutput(ns("proyecto_activo_cronograma_ui"))),
        column(2, actionButton(ns("crear_nuevo_cronograma"), "Nuevo Cronograma",
                               class = "btn-success btn-margin", icon = icon("plus"))),
        column(2, actionButton(ns("cancelar_edicion_cronograma"), "Cancelar Edición",
                               class = "btn-secondary btn-margin", icon = icon("times")))
      ),
      
      uiOutput(ns("modo_edicion_cronograma_indicador")),

      tags$div(class = "alert alert-info",
               tags$strong("Bases v6, sección 6: "),
               "organice las actividades en dos fases (meses 1 a 12, investigación; meses 13 a 24, redacción y gestión editorial) ",
               "e incluya actividades para los hitos de control: ",
               paste(vapply(cfg("duracion", "hitos", default = list()),
                            function(h) paste0("mes ", h$mes, " (", h$descripcion, ")"), ""), collapse = "; "),
               "."),
      
      h4("Agregar/Editar Actividad"),
      fluidRow(
        column(12, uiOutput(ns("resultado_ui")))
      ),
      fluidRow(
        column(2, numericInput(ns("numero_actividad"), "N° Actividad:",
                               value = 1, min = 1)),
        column(4, textAreaInput(ns("actividades_output"), "Actividades:*",
                                placeholder = "Lista de actividades", rows = 3)),
        column(3, numericInput(ns("peso_actividad"), "Peso de la actividad (%):",
                               value = 2.5, min = 0, max = 100, step = 0.1)),
        column(3,
               tags$div(
                 tags$strong("Sumatoria de pesos:"),
                 tags$br(),
                 uiOutput(ns("indicador_suma_pesos"))
               )
        )
      ),
      fluidRow(
        column(3, textAreaInput(ns("requisitos_mverificacion"), "Medios de Verificación:",
                                placeholder = "Ej: Documento/Convenio/Software/Factura/Base de Datos/Dashboard",
                                rows = 3)),
        column(3, textAreaInput(ns("responsables_actividad"), "Responsables:",
                                placeholder = "Nombres de los responsables de las actividades",
                                rows = 3)),
        column(2, dateInput(ns("fecha_inicio_act"), "Fecha de Inicio:*",
                            value = as.Date(cfg("duracion", "fecha_inicio_sugerida", default = as.character(Sys.Date()))))),
        column(2, dateInput(ns("fecha_fin_act"), "Fecha de Fin:*",
                            value = as.Date(cfg("duracion", "fecha_inicio_sugerida", default = as.character(Sys.Date()))) + 364)),
        column(2, numericInput(ns("presupuesto_planificado_actividad"),
                               "Presupuesto Planificado ($):",
                               value = 0, min = 0, step = 0.01))
      ),
      
      box(
        title = "Distribución de Gestión (Avance)",
        width = 12,
        status = "danger",
        solidHeader = TRUE,
        collapsible = TRUE,
        collapsed = FALSE,
        fluidRow(
          column(12,
                 h5("Distribución Mensual del Avance (%)"),
                 fluidRow(
                   column(2, numericInput(ns("ene_act"), "Ene:", value = 0, min = 0, max = 100, step = 0.1)),
                   column(2, numericInput(ns("feb_act"), "Feb:", value = 0, min = 0, max = 100, step = 0.1)),
                   column(2, numericInput(ns("mar_act"), "Mar:", value = 0, min = 0, max = 100, step = 0.1)),
                   column(2, numericInput(ns("abr_act"), "Abr:", value = 0, min = 0, max = 100, step = 0.1)),
                   column(2, numericInput(ns("may_act"), "May:", value = 0, min = 0, max = 100, step = 0.1)),
                   column(2, numericInput(ns("jun_act"), "Jun:", value = 0, min = 0, max = 100, step = 0.1))
                 ),
                 fluidRow(
                   column(2, numericInput(ns("jul_act"), "Jul:", value = 0, min = 0, max = 100, step = 0.1)),
                   column(2, numericInput(ns("ago_act"), "Ago:", value = 0, min = 0, max = 100, step = 0.1)),
                   column(2, numericInput(ns("sep_act"), "Sep:", value = 0, min = 0, max = 100, step = 0.1)),
                   column(2, numericInput(ns("oct_act"), "Oct:", value = 0, min = 0, max = 100, step = 0.1)),
                   column(2, numericInput(ns("nov_act"), "Nov:", value = 0, min = 0, max = 100, step = 0.1)),
                   column(2, numericInput(ns("dic_act"), "Dic:", value = 0, min = 0, max = 100, step = 0.1))
                 ),
                 fluidRow(
                   column(6,
                          h5("Total Gestión calculado:"),
                          uiOutput(ns("indicador_total_gestion"))
                   )
                 )
          )
        )
      ),
      
      fluidRow(
        column(12,
               actionButton(ns("agregar_actividad_cronograma"), "Agregar Actividad",
                            class = "btn-primary btn-margin", icon = icon("plus")),
               actionButton(ns("actualizar_actividad_cronograma"), "Guardar Cambios",
                            class = "btn-warning btn-margin", icon = icon("refresh")),
               actionButton(ns("eliminar_actividad"), "Eliminar Actividad",
                            class = "btn-danger btn-margin", icon = icon("times")),
               actionButton(ns("guardar_cronograma"), "Guardar Cronograma",
                            class = "btn-info btn-margin", icon = icon("save")),
               actionButton(ns("limpiar_cronograma"), "Limpiar Formulario",
                            class = "btn-warning btn-margin", icon = icon("eraser")),
               actionButton(ns("calcular_totales_cronograma"), "Calcular Total Gestión",
                            class = "btn-primary btn-margin", icon = icon("calculator"))
        )
      ),
      
      hr(),
      fluidRow(
        box(
          title = "Actividades Registradas",
          width = 12,
          status = "danger",
          solidHeader = TRUE,
          collapsible = TRUE,
          collapsed = FALSE,
          DTOutput(ns("tabla_cronograma")) %>% withSpinner()
        )
      ),
      
      hr(),
      fluidRow(
        box(
          title = "Distribución Mensual de Gestión por Actividad (%)",
          width = 12,
          status = "danger",
          solidHeader = TRUE,
          collapsible = TRUE,
          collapsed = FALSE,
          DTOutput(ns("tabla_distribucion_mensual")) %>% withSpinner()
        )
      ),
      
      fluidRow(
        box(
          title = "Resumen de Sumatorias",
          width = 12,
          status = "success",
          solidHeader = TRUE,
          collapsible = TRUE,
          collapsed = FALSE,
          fluidRow(
            column(4, valueBoxOutput(ns("vb_suma_peso_actividades"), width = 12)),
            column(4, valueBoxOutput(ns("vb_suma_total_gestion"), width = 12)),
            column(4, valueBoxOutput(ns("vb_suma_peso_x_gestion"), width = 12))
          )
        )
      )
    )
  )
}