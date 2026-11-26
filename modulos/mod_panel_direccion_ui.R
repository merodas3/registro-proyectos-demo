# ============================================================
# MÓDULO: Panel consolidado de la Dirección (UI) — versión 4
# Uso exclusivo de la Dirección de Investigación y Desarrollo.
# ============================================================
mod_panel_direccion_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(box(
      title = con_ayuda("Panel consolidado de proyectos", "panel_direccion"), width = 12,
      status = "primary", solidHeader = TRUE,
      fluidRow(
        column(4, selectInput(ns("f_convocatoria"), "Convocatoria:", choices = "Todas", width = "100%")),
        column(3, selectInput(ns("f_facultad"), "Facultad:", choices = c("Todas", FACULTADES), width = "100%")),
        column(2, selectInput(ns("f_anio"), "Año:", choices = "Todos", width = "100%")),
        column(3, radioButtons(ns("f_tipo_anio"), "El año corresponde a:",
                               c("Postulación" = "postulacion", "Inicio de ejecución" = "inicio"),
                               inline = TRUE))
      )
    )),
    fluidRow(
      valueBoxOutput(ns("vb_total"), width = 2), valueBoxOutput(ns("vb_aprobados"), width = 2),
      valueBoxOutput(ns("vb_pendientes"), width = 2), valueBoxOutput(ns("vb_rechazados"), width = 2),
      valueBoxOutput(ns("vb_avance"), width = 2), valueBoxOutput(ns("vb_ppto"), width = 2)
    ),
    fluidRow(
      box(title = "Proyectos por facultad y estado", width = 6, status = "info",
          plotlyOutput(ns("graf_facultad"), height = "320px")),
      box(title = "Avance de gestión y ejecución presupuestaria (aprobados)", width = 6, status = "info",
          plotlyOutput(ns("graf_avance"), height = "320px"))
    ),
    fluidRow(box(
      title = con_ayuda("Prelación por puntaje de la evaluación por pares", "prelacion"), width = 12,
      status = "warning", uiOutput(ns("resumen_prelacion")), DTOutput(ns("tabla_prelacion"))
    )),
    fluidRow(box(
      title = "Detalle consolidado", width = 12, status = "primary",
      downloadButton(ns("descargar_panel"), "Descargar Excel del panel", class = "btn-success btn-margin"),
      br(), br(), DTOutput(ns("tabla_panel"))
    ))
  )
}
