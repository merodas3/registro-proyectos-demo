# ============================================================
# MÓDULO: Gestionar Proyectos (UI) — versión 4
# Los botones dependen del rol (se arman en el servidor).
# ============================================================
mod_proyectos_ui <- function(id) {
  ns <- NS(id)

  fluidRow(
    box(
      title = con_ayuda("Proyectos Registrados", "gestionar_proyectos"),
      width = 12,
      status = "danger",
      solidHeader = TRUE,

      # ---- Filtros ----
      fluidRow(
        column(3, textInput(ns("buscar_proyectos"), "Buscar proyectos:",
                            placeholder = "Código, título, responsable...")),
        column(3, selectInput(ns("filtro_area"), "Filtrar por Facultad:",
                              choices = c("Todas", FACULTADES),
                              selected = "Todas")),
        column(3, selectInput(ns("filtro_estado"), "Filtrar por Estado:",
                              choices = c("Todos", "Pendiente", "Aprobado", "Rechazado"),
                              selected = "Todos")),
        column(3, actionButton(ns("refrescar_proyectos"), "Refrescar Lista",
                               class = "btn-info btn-margin",
                               icon = icon("sync"), width = "100%"))
      ),
      helpText("La tabla se ordena por el puntaje final de la evaluación por pares, de mayor a menor."),

      br(),
      DTOutput(ns("tabla_proyectos")) %>% withSpinner(),
      br(),

      # ---- Botones de acción (según el rol) ----
      uiOutput(ns("botones_accion")),

      # ---- Reporte y perfil ----
      fluidRow(
        column(6, selectInput(ns("proyecto_pdf"),
                              "Seleccionar proyecto para el reporte o el perfil:",
                              choices = NULL, width = "100%")),
        column(6, tags$label(HTML("&nbsp;")), tags$div(
               uiOutput(ns("boton_generar_pdf"), inline = TRUE),
               uiOutput(ns("boton_descargar_pdf"), inline = TRUE),
               downloadButton(ns("descargar_perfil_word"), "Descargar perfil (Word, con firmas)",
                              class = "btn-primary btn-margin"),
               ayuda_icono("perfil_word")))
      ),

      br(),
      uiOutput(ns("info_aprobacion_proyectos")),
      br(),

      # ---- Descargas ----
      fluidRow(
        column(12,
               downloadButton(ns("descargar_csv"), "Descargar CSV (Completo)",
                              class = "btn-success btn-margin"),
               downloadButton(ns("descargar_excel"), "Descargar Excel (Completo)",
                              class = "btn-success btn-margin"))
      )
    )
  )
}
