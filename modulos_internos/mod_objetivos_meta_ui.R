# ============================================================
# MÓDULO: Objetivos y Meta (UI)
# Contiene la sub-pestaña 3.1
# ============================================================
mod_objetivos_meta_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    h3("Objetivos y Meta"),
    
    # ---- Resumen de OE y OG de la propuesta (solo lectura) ----
    uiOutput(ns("objetivos_propuesta_resumen")),
    
    h3("Fin del Proyecto"),
    fluidRow(
      column(12, textAreaInput(ns("meta_total"), "Fin (meta global del proyecto):",
                               placeholder = "Registrar el resultado global que se espera alcanzar al finalizar el proyecto de investigación, expresado de forma cuantificable y verificable.",
                               rows = 2, width = "100%"))
    ),
    
    hr(),
    h3("Efectos/beneficios y productos/entregables por objetivo específico"),
    helpText("Para cada objetivo específico de la Propuesta, defina el efecto/beneficio esperado y uno o varios productos/entregables, cada uno con su medio de verificación. El medio de verificación se reportará en el Reporte de Indicadores (periodicidad cuatrimestral, según las bases)."),
    
    # ---- Formulario para agregar Output ----
    box(
      title = "Agregar / editar producto/entregable",
      width = 12,
      status = "primary",
      solidHeader = TRUE,
      collapsible = TRUE,
      collapsed = FALSE,
      uiOutput(ns("modo_edicion_output_indicador")),
      fluidRow(
        column(4, uiOutput(ns("oe_select_ui"))),
        column(8, textInput(ns("outcome_meta"), "Efecto/beneficio esperado para este objetivo:*",
                            placeholder = "Efecto o cambio esperado en beneficiarios",
                            width = "100%"))
      ),
      fluidRow(
        column(2, numericInput(ns("numero_output_meta"), "N° producto:", value = 1, min = 1, step = 1)),
        column(5, textAreaInput(ns("output_meta"), "Producto/entregable:*",
                                placeholder = "Ej: Programa de capacitación diseñado e implementado",
                                rows = 3, width = "100%")),
        column(5, textAreaInput(ns("mv_output_meta"), "Medio de verificación del producto:",
                                placeholder = "Ej: Acta de aprobación, documento del programa",
                                rows = 3, width = "100%"))
      ),
      fluidRow(
        column(12,
               actionButton(ns("agregar_output_meta"), "Agregar producto",
                            class = "btn-primary btn-margin", icon = icon("plus")),
               actionButton(ns("actualizar_output_meta"), "Guardar Cambios",
                            class = "btn-warning btn-margin", icon = icon("refresh")),
               actionButton(ns("eliminar_output_meta"), "Eliminar producto",
                            class = "btn-danger btn-margin", icon = icon("trash")),
               actionButton(ns("limpiar_output_meta"), "Limpiar Formulario",
                            class = "btn-info btn-margin", icon = icon("eraser"))
        )
      )
    ),
    
    # ---- Tabla de Outputs registrados ----
    box(
      title = "Efectos/beneficios y productos registrados",
      width = 12,
      status = "success",
      solidHeader = TRUE,
      collapsible = TRUE,
      collapsed = FALSE,
      DTOutput(ns("tabla_outputs_meta")) %>% withSpinner()
    ),
    
    br(),
    fluidRow(
      column(6, actionButton(ns("guardar_seccion1"), "Revisar Sección 1",
                             class = "btn-success btn-margin", icon = icon("save"))),
      column(6, actionButton(ns("limpiar_seccion1"), "Limpiar Sección 1",
                             class = "btn-info btn-margin", icon = icon("eraser")))
    ),
    uiOutput(ns("resumen_proyecto_box"))
  )
}