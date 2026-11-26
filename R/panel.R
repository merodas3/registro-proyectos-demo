# ============================================================
# R/panel.R
# Cálculos del panel consolidado de la Dirección (versión 4).
# ============================================================

anio_de <- function(x) suppressWarnings(as.integer(substr(as.character(x), 1, 4)))

# Una fila por proyecto con su avance de gestión y su ejecución presupuestaria
consolidar_proyectos <- function(proyectos, seguimiento = data.frame(), cronograma = data.frame()) {
  # Sin proyectos: tabla vacía con las mismas columnas (el panel no falla)
  if (is.null(proyectos) || nrow(proyectos) == 0 || !"Codigo" %in% names(proyectos))
    proyectos <- data.frame(Codigo = character(0), stringsAsFactors = FALSE)
  num <- function(x) { v <- suppressWarnings(as.numeric(x)); v[is.na(v)] <- 0; v }
  col <- function(df, c, def = NA) if (c %in% names(df)) df[[c]] else rep(def, nrow(df))
  out <- data.frame(
    Codigo = as.character(proyectos$Codigo),
    Titulo = as.character(col(proyectos, "Titulo", "")),
    Convocatoria = ifelse(is.na(col(proyectos, "Convocatoria")) | !nzchar(col(proyectos, "Convocatoria", "")),
                          "(sin convocatoria)", as.character(col(proyectos, "Convocatoria"))),
    Facultad = as.character(col(proyectos, "Area", "")),
    Categoria = as.character(col(proyectos, "Categoria", "")),
    Director = as.character(col(proyectos, "Director", "")),
    Estado = as.character(col(proyectos, "Estado", "")),
    PuntajeFinal = suppressWarnings(as.numeric(col(proyectos, "PuntajeFinal"))),
    AnioPostulacion = anio_de(col(proyectos, "FechaRegistro")),
    AnioInicio = anio_de(col(proyectos, "FechaInicio")),
    MontoUC = num(col(proyectos, "MontoFinanciamientoUC", 0)),
    stringsAsFactors = FALSE)
  n <- nrow(out)
  out$AvanceGestion <- rep(NA_real_, n); out$PptoPlanificado <- rep(0, n); out$PptoEjecutado <- rep(0, n)
  if (!is.null(seguimiento) && nrow(seguimiento) > 0) {
    k <- claves_proyecto("seguimiento", seguimiento)
    peso <- rep(1, nrow(seguimiento))
    if (!is.null(cronograma) && nrow(cronograma) > 0 && all(c("NumeroActividad", "PesoActividad") %in% names(cronograma))) {
      kc <- claves_proyecto("cronograma", cronograma)
      na <- suppressWarnings(as.numeric(gsub("^([0-9]+).*", "\\1", as.character(col(seguimiento, "Actividad", "")))))
      w <- num(cronograma$PesoActividad)[match(paste(k, na), paste(kc, suppressWarnings(as.numeric(cronograma$NumeroActividad))))]
      peso <- ifelse(is.na(w) | w == 0, 1, w)
    }
    for (i in seq_len(nrow(out))) {
      s <- k == out$Codigo[i]
      if (!any(s)) next
      pl <- sum(num(seguimiento$Planificado[s]) * peso[s]); ej <- sum(num(seguimiento$Ejecutado[s]) * peso[s])
      out$AvanceGestion[i] <- if (pl > 0) round(ej / pl * 100, 1) else NA
      out$PptoPlanificado[i] <- sum(num(col(seguimiento, "Devengado", 0)[s]))
      out$PptoEjecutado[i] <- sum(num(col(seguimiento, "PresupuestoEjecutado", 0)[s]))
    }
  }
  out$EjecucionPpto <- ifelse(out$PptoPlanificado > 0, round(out$PptoEjecutado / out$PptoPlanificado * 100, 1), NA)
  out$EjecucionSobreMonto <- ifelse(out$MontoUC > 0, round(out$PptoEjecutado / out$MontoUC * 100, 1), NA)
  out$Semaforo <- if (n == 0) character(0) else
    ifelse(is.na(out$AvanceGestion), "Sin seguimiento", calcular_semaforizacion(out$AvanceGestion))
  out
}

filtrar_panel <- function(df, convocatoria = "Todas", facultad = "Todas", anio = "Todos",
                          tipo_anio = "postulacion") {
  if (nrow(df) == 0) return(df)
  if (!is.null(convocatoria) && convocatoria != "Todas") df <- df[df$Convocatoria == convocatoria, , drop = FALSE]
  if (!is.null(facultad) && facultad != "Todas") df <- df[df$Facultad == facultad, , drop = FALSE]
  if (!is.null(anio) && anio != "Todos") {
    a <- if (identical(tipo_anio, "inicio")) df$AnioInicio else df$AnioPostulacion
    df <- df[!is.na(a) & a == as.integer(anio), , drop = FALSE]
  }
  df
}
