# ============================================================
# MÓDULO: Monitoreo (UI)
# Sub-pestañas:
#   4.1 Avance de Gestión y Presupuesto
#   4.2 Reporte de Indicadores
#   4.3 Medios de Verificación
#   4.4 Alertas y Vencimientos
# ============================================================
mod_monitoreo_ui <- function(id) {
  ns <- NS(id)
  
  fluidRow(
    box(
      title = "Monitoreo del Proyecto",
      width = 12,
      status = "danger",
      solidHeader = TRUE,
      collapsible = TRUE,
      collapsed = FALSE,
      
      tabsetPanel(
        id = ns("pestanas_monitoreo"),
        
        # ============================================
        # SUB-PESTAÑA 4.1: AVANCE DE GESTIÓN Y PRESUPUESTO
        # ============================================
        tabPanel(
          title = "Avance de Gestión y Presupuesto",
          value = "tab_mon_avance",
          icon = icon("chart-line"),
          br(),
          
          h4("Registro de Avance Real"),
          fluidRow(
            column(3, selectInput(ns("proyecto_seguimiento"), "Seleccionar Proyecto:",
                                  choices = NULL)),
            column(3, selectInput(ns("mes_seguimiento"), "Mes de Seguimiento:",
                                  choices = c("Enero", "Febrero", "Marzo", "Abril",
                                              "Mayo", "Junio", "Julio", "Agosto",
                                              "Septiembre", "Octubre", "Noviembre", "Diciembre"))),
            column(3, numericInput(ns("anio_seguimiento"), "Año:",
                                   value = as.numeric(format(Sys.Date(), "%Y")),
                                   min = 2020, max = 2030)),
            column(3, actionButton(ns("cargar_actividad"), "Cargar Actividad",
                                   class = "btn-info btn-margin",
                                   icon = icon("search")))
          ),
          fluidRow(
            column(12, selectInput(ns("actividad_seguimiento"), "Seleccionar Actividad:",
                                   choices = NULL))
          ),
          
          fluidRow(
            column(6,
                   h4("Gestión - Avance (%)"),
                   fluidRow(
                     column(6, numericInput(ns("gestion_planificado"),
                                            "Planificado (%):",
                                            value = 0, min = 0, max = 100, step = 0.1)),
                     column(6, numericInput(ns("gestion_ejecutado"),
                                            "Ejecutado (%):",
                                            value = 0, min = 0, max = 100, step = 0.1))
                   ),
                   fluidRow(
                     column(12, h5("Cumplimiento Gestión:"),
                            uiOutput(ns("indicador_gestion")))
                   )
            ),
            column(6,
                   h4("Presupuesto - Mes"),
                   fluidRow(
                     column(6, numericInput(ns("presupuesto_planificado_mes"),
                                            "Presupuesto Planificado ($):",
                                            value = 0, min = 0, step = 0.01)),
                     column(6, numericInput(ns("presupuesto_ejecutado_mes"),
                                            "Presupuesto Ejecutado ($):",
                                            value = 0, min = 0, step = 0.01))
                   ),
                   fluidRow(
                     column(12, h5("Cumplimiento Presupuesto:"),
                            uiOutput(ns("indicador_presupuesto")))
                   ),
                   fluidRow(
                     column(12, h5("Detalle:"),
                            uiOutput(ns("detalle_gastos_mes")))
                   )
            )
          ),
          
          fluidRow(
            column(12,
                   actionButton(ns("guardar_seguimiento"), "Guardar Seguimiento",
                                class = "btn-primary btn-margin", icon = icon("save")),
                   actionButton(ns("actualizar_seguimiento_btn"), "Actualizar Seguimiento",
                                class = "btn-warning btn-margin", icon = icon("refresh")),
                   actionButton(ns("eliminar_seguimiento_btn"), "Eliminar Seguimiento",
                                class = "btn-danger btn-margin", icon = icon("trash")),
                   actionButton(ns("limpiar_seguimiento"), "Limpiar Formulario",
                                class = "btn-info btn-margin", icon = icon("eraser")),
                   actionButton(ns("ver_reportes"), "Ver Reportes Consolidados",
                                class = "btn-success btn-margin", icon = icon("chart-bar"))
            )
          ),
          
          hr(),
          fluidRow(
            box(
              title = "Historial de Evaluación Mensual (ponderado por peso)",
              width = 12, status = "danger", solidHeader = TRUE,
              collapsible = TRUE, collapsed = FALSE,
              DTOutput(ns("tabla_seguimiento")) %>% withSpinner()
            )
          ),
          
          hr(),
          fluidRow(
            box(
              title = "Resumen de Cumplimiento Mensual",
              width = 12, status = "danger", solidHeader = TRUE,
              collapsible = TRUE, collapsed = FALSE,
              column(6, plotOutput(ns("grafico_cumplimiento"), height = "300px") %>% withSpinner()),
              column(6, plotOutput(ns("grafico_gastos"), height = "300px") %>% withSpinner())
            )
          ),
          
          hr(),
          fluidRow(
            box(
              title = "Porcentajes de Cumplimiento (Planificado vs Ejecutado)",
              width = 12, status = "danger", solidHeader = TRUE,
              collapsible = TRUE, collapsed = FALSE,
              fluidRow(
                column(6, selectInput(ns("filtro_proyecto_porcentajes"),
                                      "Filtrar por proyecto:",
                                      choices = c("TODOS LOS PROYECTOS" = "TODOS"),
                                      selected = "TODOS", width = "100%")),
                column(6, uiOutput(ns("info_filtro_porcentajes")))
              ),
              DTOutput(ns("tabla_porcentajes_cumplimiento")) %>% withSpinner()
            )
          ),
          
          fluidRow(
            valueBoxOutput(ns("vb_total_plan"), width = 4),
            valueBoxOutput(ns("vb_total_ejec"), width = 4),
            valueBoxOutput(ns("vb_pe_anual"), width = 4)
          ),
          
          hr(),
          fluidRow(
            box(
              title = "Presupuesto: % Planificado vs % Ejecutado",
              width = 12, status = "danger", solidHeader = TRUE,
              collapsible = TRUE, collapsed = FALSE,
              fluidRow(
                column(6, selectInput(ns("filtro_proyecto_ppto"),
                                      "Filtrar por proyecto:",
                                      choices = c("TODOS LOS PROYECTOS" = "TODOS"),
                                      selected = "TODOS", width = "100%")),
                column(6, uiOutput(ns("info_filtro_ppto")))
              ),
              DTOutput(ns("tabla_ppto_plan_vs_ejec")) %>% withSpinner()
            )
          ),
          
          fluidRow(
            valueBoxOutput(ns("vb_ppto_plan_anual"), width = 4),
            valueBoxOutput(ns("vb_ppto_ejec_anual"), width = 4),
            valueBoxOutput(ns("vb_ppto_pe_anual"), width = 4)
          )
        ),
        
        # ============================================
        # SUB-PESTAÑA 4.2: REPORTE DE INDICADORES
        # ============================================
        tabPanel(
          title = "Reporte de Indicadores",
          value = "tab_mon_indicadores",
          icon = icon("chart-line"),
          br(),
          fluidRow(
            box(
              title = "Reporte de Indicadores (Ejecutado y Cumplimiento)",
              width = 12, status = "danger", solidHeader = TRUE,
              collapsible = TRUE, collapsed = FALSE,
              fluidRow(
                column(6, uiOutput(ns("proyecto_indicadores_ui"))),
                column(6, uiOutput(ns("indicador_reporte_sel_ui")))
              ),
              uiOutput(ns("valores_plan_indicador_ui")),
              br(),
              hr(),
              h4(paste("Reporte de valores ejecutados por", tolower(NOMBRE_PERIODO)), ayuda_icono("periodo_monitoreo")),
              fluidRow(lapply(seq_len(N_PERIODOS_ANIO), function(k) column(12 %/% N_PERIODOS_ANIO,
                numericInput(ns(paste0("t", k, "_ejec_rep")), paste0(abrev_periodo(k), " - Valor ejecutado:"), value = 0, min = 0, step = 0.01)))),
              h4(paste("Observaciones del reporte por", tolower(NOMBRE_PERIODO))),
              fluidRow(lapply(seq_len(N_PERIODOS_ANIO), function(k) column(12 %/% N_PERIODOS_ANIO,
                textAreaInput(ns(paste0("t", k, "_obs_rep")), paste0(abrev_periodo(k), " - Observaciones:"), rows = 2)))),
              br(),
              fluidRow(
                column(12,
                       actionButton(ns("guardar_reporte_indicador"), "Guardar Reporte",
                                    class = "btn-primary btn-margin", icon = icon("save")),
                       actionButton(ns("limpiar_reporte_indicador"), "Limpiar",
                                    class = "btn-info btn-margin", icon = icon("eraser")))
              ),
              hr(),
              h3("Reporte de Indicadores Registrados"),
              DTOutput(ns("tabla_indicadores_resumen")) %>% withSpinner(),
              br(),
              uiOutput(ns("reporte_indicadores_ui"))
            )
          )
        ),
        
        # ============================================
        # SUB-PESTAÑA 4.3: MEDIOS DE VERIFICACIÓN
        # ============================================
        tabPanel(
          title = "Medios de Verificación",
          value = "tab_mon_medios",
          icon = icon("file-upload"),
          br(),
          fluidRow(
            box(
              title = "Medios de Verificación",
              width = 12, status = "danger", solidHeader = TRUE,
              collapsible = TRUE, collapsed = FALSE,
              h4("Cargar Medios de Verificación"),
              fluidRow(
                column(3, selectInput(ns("proyecto_verificacion"),
                                      "Seleccionar Proyecto:", choices = NULL)),
                column(3, selectInput(ns("actividad_verificacion"),
                                      "Seleccionar Actividad:", choices = NULL)),
                column(3, selectInput(ns("mes_verificacion"), "Mes:",
                                      choices = c("Enero", "Febrero", "Marzo", "Abril",
                                                  "Mayo", "Junio", "Julio", "Agosto",
                                                  "Septiembre", "Octubre", "Noviembre", "Diciembre"))),
                column(3, numericInput(ns("anio_verificacion"), "Año:",
                                       value = as.numeric(format(Sys.Date(), "%Y")),
                                       min = 2020, max = 2030))
              ),
              fluidRow(
                column(4, selectInput(ns("tipo_documento"), "Tipo de Documento:",
                                      choices = c("PDF", "Excel", "Imagen", "Word", "Otro"))),
                column(4, textInput(ns("nombre_documento"), "Nombre del Documento:",
                                    placeholder = "Ej: Informe de avance, Factura...")),
                column(4, textAreaInput(ns("descripcion_documento"), "Descripción:",
                                        placeholder = "Descripción detallada del documento...",
                                        rows = 2))
              ),
              fluidRow(
                column(6, fileInput(ns("cargar_documento"), "Cargar Documento:",
                                    multiple = FALSE,
                                    accept = c(".pdf", ".xlsx", ".xls", ".jpg",
                                               ".jpeg", ".png", ".doc", ".docx"))),
                column(6, textInput(ns("enlace_externo"), "Enlace Externo (opcional):",
                                    placeholder = "https://..."))
              ),
              fluidRow(
                column(12,
                       actionButton(ns("guardar_verificacion"), "Guardar Medio de Verificación",
                                    class = "btn-primary btn-margin", icon = icon("save")),
                       actionButton(ns("actualizar_verificacion"), "Actualizar Medio",
                                    class = "btn-warning btn-margin", icon = icon("refresh")),
                       actionButton(ns("eliminar_verificacion"), "Eliminar Medio",
                                    class = "btn-danger btn-margin", icon = icon("trash")),
                       actionButton(ns("limpiar_verificacion"), "Limpiar Formulario",
                                    class = "btn-info btn-margin", icon = icon("eraser")),
                       actionButton(ns("ver_documento"), "Ver Documento Seleccionado",
                                    class = "btn-success btn-margin", icon = icon("eye")))
              ),
              hr(),
              fluidRow(
                box(
                  title = "Medios de Verificación Registrados",
                  width = 12, status = "danger", solidHeader = TRUE,
                  collapsible = TRUE, collapsed = FALSE,
                  DTOutput(ns("tabla_verificacion")) %>% withSpinner()
                )
              ),
              hr(),
              h4("Vista Previa de Documentos"),
              uiOutput(ns("vista_previa_documento"))
            )
          )
        ),
        
        # ============================================
        # SUB-PESTAÑA 4.4: ALERTAS Y VENCIMIENTOS
        # ============================================
        tabPanel(
          title = "Alertas y Vencimientos",
          value = "tab_mon_alertas",
          icon = icon("exclamation-triangle"),
          br(),
          fluidRow(
            infoBoxOutput(ns("alertas_criticas"), width = 4),
            infoBoxOutput(ns("vencimientos_proximos"), width = 4),
            infoBoxOutput(ns("tareas_atrasadas"), width = 4)
          ),
          fluidRow(
            box(title = "Próximas Fechas Límite (15 días)",
                status = "danger", solidHeader = TRUE, width = 6,
                DTOutput(ns("tabla_fechas_limite"))),
            box(title = "Tareas Atrasadas",
                status = "danger", solidHeader = TRUE, width = 6,
                DTOutput(ns("tabla_tareas_atrasadas")))
          ),
          fluidRow(
            box(title = "Alertas del Sistema",
                status = "danger", solidHeader = TRUE, width = 12,
                uiOutput(ns("panel_alertas")))
          )
        )
      )
    )
  )
}