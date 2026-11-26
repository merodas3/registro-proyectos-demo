# ============================================================
# R/opcionales.R (versión para Posit Connect Cloud)
# En Connect Cloud no hay Chrome: no se usan shinybusy ni chromote.
# El indicador de carga es una notificación y el reporte se entrega
# en HTML (se imprime a PDF desde el navegador con Ctrl+P).
# ============================================================
TIENE_SHINYBUSY <- FALSE
TIENE_CHROMOTE  <- FALSE

spinner_mostrar <- function(texto) showNotification(texto, id = "spinner_carga", duration = NULL, type = "message")
spinner_quitar  <- function() removeNotification("spinner_carga")

html_a_pdf <- function(html_file, ruta_pdf) {
  stop("en esta publicación no hay Chrome; el reporte se entrega en HTML")
}
