# ============================================================
# MÓDULO: Protección de datos (UI) — versión 4
# Dirección y Protección de Datos.
# ============================================================
mod_proteccion_datos_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(box(
      title = con_ayuda("Registro de titulares y datos tratados", "titulares"), width = 12,
      status = "primary", solidHeader = TRUE,
      tags$p("Insumo para el registro de la actividad de tratamiento que levanta Protección de Datos (acta del 26-11-2026). Todos los datos son de categoría ordinaria; la herramienta no pide datos sensibles."),
      DTOutput(ns("tabla_titulares")),
      br(),
      tags$h4("Registros actuales por tipo de titular"),
      DTOutput(ns("tabla_conteo")),
      br(),
      downloadButton(ns("descargar_registro"), "Descargar registro (Excel)", class = "btn-success")
    )),
    fluidRow(box(
      title = con_ayuda("Seudonimización", "seudonimizacion"), width = 6, status = "warning", solidHeader = TRUE,
      tags$p("Genera una copia de los datos en la que nombres, cédulas, correos y teléfonos se reemplazan por códigos alfanuméricos (por ejemplo INV-3F9A0C12B4). La misma persona recibe siempre el mismo código. Los datos guardados no cambian."),
      downloadButton(ns("descargar_seudonimizado"), "Descargar datos seudonimizados (Excel)", class = "btn-warning")
    ),
    box(
      title = con_ayuda("Depuración por plazo de conservación", "depuracion"), width = 6, status = "danger", solidHeader = TRUE,
      uiOutput(ns("texto_plazos")),
      DTOutput(ns("tabla_depurar")),
      br(),
      uiOutput(ns("boton_depurar"))
    )),
    fluidRow(box(
      title = "Bitácora de acciones", width = 12, status = "info", collapsible = TRUE, collapsed = TRUE,
      DTOutput(ns("tabla_bitacora"))
    ))
  )
}
