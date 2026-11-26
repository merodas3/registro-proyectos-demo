# ============================================================
# MÓDULO: Documentos de la postulación (UI)
# La lista de anexos se define en config/convocatoria.yml (anexos).
# ============================================================
mod_documentos_ui <- function(id) {
  ns <- NS(id)
  anexos <- cfg("anexos", default = list())
  tagList(
    h3("Documentos de la postulación"),
    helpText("Guarde el proyecto antes de cargar documentos. Tamaño máximo por archivo: ",
             cfg("max_mb_archivo", default = 10), " MB. Formatos: PDF, Word, Excel, imágenes."),
    tags$div(class = "alert alert-info",
             "Anexos según la sección 10 de las bases. Los Anexos 3 y 5 dependen de la categoría elegida en Información General, ",
             "y el aval ético se pide si marcó que el proyecto requiere CEISH. Las propuestas incompletas o sin correspondencia entre lo declarado ",
             "y los anexos quedan excluidas de la evaluación."),
    uiOutput(ns("aviso_proyecto")),
    lapply(anexos, function(a) {
      wellPanel(
        fluidRow(
          column(5, tags$strong(a$nombre), tags$br(), uiOutput(ns(paste0("req_", a$id)), inline = TRUE)),
          column(4, fileInput(ns(paste0("archivo_", a$id)), NULL, multiple = TRUE,
                              buttonLabel = "Cargar...", placeholder = "Sin archivo",
                              accept = c(".pdf", ".doc", ".docx", ".xls", ".xlsx", ".png", ".jpg", ".jpeg"))),
          column(3, uiOutput(ns(paste0("lista_", a$id))))
        )
      )
    })
  )
}
