# ============================================================
# MÓDULO: Registro de Indicadores (UI) — sub-pestaña 3.5
# ============================================================
mod_indicadores_ui <- function(id) {
  ns <- NS(id)
  
  fluidRow(
    box(
      title = con_ayuda("MATRIZ DE INDICADORES", "indicadores"),
      width = 12,
      status = "danger",
      solidHeader = TRUE,
      collapsible = TRUE,
      collapsed = FALSE,
      
      uiOutput(ns("modo_edicion_indicador_reg")),
      
      fluidRow(
        column(6, uiOutput(ns("proyecto_activo_indicador_ui"))),
        column(6, uiOutput(ns("facultad_reg_indicador_ui")))
      ),
      
      fluidRow(
        column(6, uiOutput(ns("output_indicador_sel_ui"))),
        column(6, textInput(ns("nombre_indicador_reg"),
                            "Nombre del indicador (medio de verificación del producto):*",
                            placeholder = "Se autocompleta al elegir un producto/entregable, o escríbalo manualmente",
                            width = "100%"))
      ),
      
      fluidRow(
        column(6, textInput(ns("periodo_indicador_reg"), "Período:",
                            placeholder = "Ej: 2026")),
        column(6, textInput(ns("responsable_indicador_reg"), "Responsable:",
                            placeholder = "Nombre del responsable"))
      ),
      
      fluidRow(
        column(6, selectInput(ns("unidad_medida_reg"), "Unidad de Medida:",
                              choices = c("Porcentaje (%)", "Número", "Tasa",
                                          "Índice", "Razón", "Otro"))),
        column(6, selectInput(ns("frecuencia_medicion_reg"), "Frecuencia de Medición:",
                              choices = unique(c(toupper(ADJ_PERIODO), "MENSUAL", "TRIMESTRAL", "SEMESTRAL", "ANUAL")),
                              selected = toupper(ADJ_PERIODO)))
      ),
      
      fluidRow(
        column(4, numericInput(ns("meta_anual_reg"), "Meta Anual:",
                               value = 0, min = 0, step = 0.01)),
        column(4, numericInput(ns("limite_superior_reg"), "Límite Superior:",
                               value = 0, min = 0, step = 0.01)),
        column(4, numericInput(ns("limite_inferior_reg"), "Límite Inferior:",
                               value = 0, min = 0, step = 0.01))
      ),
      
      fluidRow(
        column(6, textAreaInput(ns("forma_calculo_reg"), "Forma de Cálculo del Indicador:",
                                placeholder = "Ej: (Valor ejecutado / Meta anual) * 100",
                                rows = 3, width = "100%")),
        column(6, textAreaInput(ns("medio_verificacion_reg"), "Medio de Verificación:",
                                placeholder = "Ej: Informes cuatrimestrales, actas, base de datos...",
                                rows = 3, width = "100%"))
      ),
      
      hr(),
      h4(paste("Valores planificados por", tolower(NOMBRE_PERIODO), "(por año)"), ayuda_icono("periodo_monitoreo")),
      fluidRow(lapply(seq_len(N_PERIODOS_ANIO), function(k) column(12 %/% N_PERIODOS_ANIO,
                numericInput(ns(paste0("t", k, "_plan_reg")), paste0(abrev_periodo(k), " - Valor planificado:"), value = 0, min = 0, step = 0.01)))),
      h4(paste("Observaciones por", tolower(NOMBRE_PERIODO))),
      fluidRow(lapply(seq_len(N_PERIODOS_ANIO), function(k) column(12 %/% N_PERIODOS_ANIO,
                textAreaInput(ns(paste0("t", k, "_obs_reg")), paste0(abrev_periodo(k), " - Observaciones:"), rows = 2)))),
      
      br(),
      fluidRow(
        column(12,
               actionButton(ns("guardar_indicador_reg"), "Guardar Indicador",
                            class = "btn-primary btn-margin", icon = icon("save")),
               actionButton(ns("actualizar_indicador_reg"), "Actualizar Indicador",
                            class = "btn-warning btn-margin", icon = icon("refresh")),
               actionButton(ns("eliminar_indicador_reg"), "Eliminar Indicador",
                            class = "btn-danger btn-margin", icon = icon("trash")),
               actionButton(ns("limpiar_indicador_reg"), "Limpiar Formulario",
                            class = "btn-info btn-margin", icon = icon("eraser"))
        )
      ),
      
      hr(),
      h3("Indicadores Registrados"),
      DTOutput(ns("tabla_indicadores_registro")) %>% withSpinner()
    )
  )
}