# ============================================================
# MÓDULO: Registro (UI) — contenedor principal
# ============================================================
mod_registro_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    fluidRow(
      box(
        title = uiOutput(ns("titulo_registro")),
        width = 12,
        status = "danger",
        solidHeader = TRUE,
        collapsible = TRUE,
        collapsed = FALSE,
        uiOutput(ns("convocatoria_banner")),
        uiOutput(ns("modo_edicion_indicador")),
        
        # ─── SELECTOR GLOBAL DE PROYECTO ───
        fluidRow(
          column(12,
                 box(
                   title = tagList(icon("folder-open"), " Proyecto Activo"),
                   width = 12,
                   status = "danger",
                   solidHeader = TRUE,
                   collapsible = TRUE,
                   collapsed = FALSE,
                   fluidRow(
                     column(8,
                            selectInput(ns("proyecto_global"),
                                        "Seleccione el proyecto con el que desea trabajar:",
                                        choices = c("➕ Crear nuevo proyecto" = ""),
                                        width = "100%")
                     ),
                     column(4,
                            tags$div(style = "margin-top: 25px;",
                                     uiOutput(ns("proyecto_global_info"))
                            )
                     )
                   )
                 )
          )
        ),
        br(),
        
        # ====================================================
        # PESTAÑAS HORIZONTALES PRINCIPALES
        # ====================================================
        tabsetPanel(
          id = ns("pestanas_proyecto"),
          
          # ---- 1. DATOS GENERALES ----
          tabPanel(
            title = "1. Datos Generales del Proyecto",
            value = "tab_datos",
            icon = icon("info-circle"),
            br(),
            mod_datos_generales_ui(ns("datos_generales"))
          ),
          
          # ---- 2. PROPUESTA ----
          tabPanel(
            title = "2. Propuesta de Investigación",
            value = "tab_propuesta",
            icon = icon("file-alt"),
            br(),
            mod_propuesta_ui(ns("propuesta"))
          ),
          
          # ---- 3. PLANIFICACIÓN ----
          tabPanel(
            title = "3. Planificación",
            value = "tab_planificacion",
            icon = icon("bullseye"),
            br(),
            mod_planificacion_ui(ns("planificacion"))
          ),
          
          # ---- 4. COORDINACIÓN ----
          tabPanel(
            title = "4. Presupuestación/Coordinación de Recursos",
            value = "tab_coordinacion",
            icon = icon("handshake"),
            br(),
            mod_coordinacion_ui(ns("coordinacion"))
          ),

          # ---- 5. DOCUMENTOS ----
          tabPanel(
            title = "5. Documentos de la Postulación",
            value = "tab_documentos",
            icon = icon("paperclip"),
            br(),
            mod_documentos_ui(ns("documentos"))
          )
        )
      )
    ),
    
    br(),
    fluidRow(
      column(4, actionButton(ns("guardar"), "Guardar Proyecto",
                             class = "btn-success btn-margin",
                             icon = icon("save"))),
      column(4, actionButton(ns("limpiar"), "Nuevo / Limpiar Formulario",
                             class = "btn-info btn-margin",
                             icon = icon("eraser"))),
      column(4, actionButton(ns("cancelar_edicion"), "Descartar cambios no guardados",
                             class = "btn-secondary btn-margin",
                             icon = icon("times")))
    )
  )
}