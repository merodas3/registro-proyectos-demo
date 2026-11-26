# ============================================================
# R/periodos.R
# Periodo de monitoreo (versión 4). Las bases v6 (sección 14) piden
# informes CUATRIMESTRALES: meses_por_periodo = 4 -> 3 periodos por año.
# Se cambia en config/convocatoria.yml (monitoreo: meses_por_periodo).
# ============================================================

MESES_POR_PERIODO <- as.integer(cfg("monitoreo", "meses_por_periodo", default = 4))
if (!MESES_POR_PERIODO %in% c(3L, 4L, 6L)) MESES_POR_PERIODO <- 4L
N_PERIODOS_ANIO <- 12L %/% MESES_POR_PERIODO
ADJ_PERIODO <- switch(as.character(MESES_POR_PERIODO), "3" = "Trimestral", "4" = "Cuatrimestral",
                      "6" = "Semestral")
NOMBRE_PERIODO <- switch(as.character(MESES_POR_PERIODO), "3" = "Trimestre", "4" = "Cuatrimestre",
                         "6" = "Semestre")
ORDINALES <- c("PRIMER", "SEGUNDO", "TERCER", "CUARTO")
etiquetas_periodos <- function() paste(ORDINALES[seq_len(N_PERIODOS_ANIO)], toupper(NOMBRE_PERIODO))
abrev_periodo <- function(k) paste0(substr(NOMBRE_PERIODO, 1, 1), k)   # C1, C2, C3

# Fecha de inicio del proyecto seleccionado en un filtro (NULL si son todos)
inicio_proyecto <- function(proyectos, codigo) {
  if (is.null(codigo) || !nzchar(codigo) || identical(codigo, "TODOS") ||
      is.null(proyectos) || nrow(proyectos) == 0) return(NULL)
  p <- proyectos[trimws(as.character(proyectos$Codigo)) == trimws(codigo), , drop = FALSE]
  if (nrow(p) == 0) return(NULL)
  d <- suppressWarnings(as.Date(as.character(p$FechaInicio[1])))
  if (is.na(d)) NULL else d
}

# Índice de periodo de cada mes. Con fecha de inicio: periodos del proyecto
# (meses 1-4 = periodo 1, 5-8 = periodo 2, ...). Sin ella: año calendario
# (ene-abr, may-ago, sep-dic), sin mezclar años distintos.
periodo_monitoreo <- function(anio, mes, inicio = NULL, meses = MESES_POR_PERIODO) {
  anio <- suppressWarnings(as.integer(anio)); mes <- suppressWarnings(as.integer(mes))
  if (!is.null(inicio)) {
    a0 <- as.integer(format(inicio, "%Y")); m0 <- as.integer(format(inicio, "%m"))
    idx <- (anio - a0) * 12L + (mes - m0)            # 0 = primer mes del proyecto
    out <- idx %/% meses + 1L
    out[!is.na(idx) & idx < 0] <- 0L                  # meses previos al inicio
    return(out)
  }
  anio * 10L + ((mes - 1L) %/% meses + 1L)
}
