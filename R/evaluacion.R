# ============================================================
# R/evaluacion.R
# Resultado de la evaluación por pares (bases v6, sección 13).
#
# - Dos evaluadores ciegos (externos, vía CEDIA). Si la diferencia entre
#   sus puntajes es >= 40, se pide un tercer evaluador.
# - Umbral de financiamiento: >= 80 sobre 100.
# - Prelación: de mayor a menor puntaje hasta agotar el presupuesto.
# La revisión se hace fuera de la herramienta; aquí solo se registra.
# ============================================================

umbral_aprobacion   <- function() cfg("evaluacion", "umbral_aprobacion", default = 80)
diferencia_tercer   <- function() cfg("evaluacion", "diferencia_tercer_evaluador", default = 40)
puntaje_maximo      <- function() cfg("evaluacion", "puntaje_maximo", default = 100)

num_o_na <- function(x) {
  v <- suppressWarnings(as.numeric(x))
  if (length(v) == 0) NA_real_ else v[1]
}

# Requiere tercer evaluador
requiere_tercero <- function(p1, p2) {
  p1 <- num_o_na(p1); p2 <- num_o_na(p2)
  !is.na(p1) && !is.na(p2) && abs(p1 - p2) >= diferencia_tercer()
}

# Puntaje final. Regla configurable (evaluacion: regla_puntaje_final):
#   "promedio"                -> promedio de los puntajes registrados
#   "promedio_dos_cercanos"   -> con tres evaluadores, promedio de los dos más cercanos
puntaje_final <- function(p1, p2, p3 = NA, regla = cfg("evaluacion", "regla_puntaje_final",
                                                        default = "promedio")) {
  v <- c(num_o_na(p1), num_o_na(p2), num_o_na(p3))
  v <- v[!is.na(v)]
  if (length(v) == 0) return(NA_real_)
  if (length(v) == 3 && identical(regla, "promedio_dos_cercanos")) {
    pares <- combn(v, 2)
    d <- abs(pares[1, ] - pares[2, ])
    return(round(mean(pares[, which.min(d)]), 2))
  }
  round(mean(v), 2)
}

# Errores al registrar una evaluación (vector vacío = válida)
validar_evaluacion <- function(p1, p2, p3 = NA) {
  e <- character(0); mx <- puntaje_maximo()
  for (x in list(list(p1, "evaluador 1"), list(p2, "evaluador 2"), list(p3, "evaluador 3"))) {
    v <- num_o_na(x[[1]])
    if (!is.na(v) && (v < 0 || v > mx)) e <- c(e, sprintf("El puntaje del %s debe estar entre 0 y %s.", x[[2]], mx))
  }
  if (is.na(num_o_na(p1)) || is.na(num_o_na(p2))) e <- c(e, "Registre el puntaje de los dos evaluadores.")
  if (requiere_tercero(p1, p2) && is.na(num_o_na(p3)))
    e <- c(e, sprintf("La diferencia entre evaluadores es de %s puntos (>= %s): registre el puntaje del tercer evaluador.",
                      abs(num_o_na(p1) - num_o_na(p2)), diferencia_tercer()))
  e
}

# ¿Se puede aprobar? Devuelve "" si sí, o el motivo si no
motivo_no_aprobable <- function(puntaje) {
  v <- num_o_na(puntaje)
  if (is.na(v)) return("Registre primero el resultado de la evaluación por pares (puntaje).")
  if (v < umbral_aprobacion())
    return(sprintf("El puntaje final (%s) es menor al umbral de %s/100 de las bases.", v, umbral_aprobacion()))
  ""
}

# Prelación: ordena de mayor a menor y marca hasta dónde alcanza el presupuesto
prelacion <- function(df, presupuesto = cfg("evaluacion", "presupuesto_disponible_usd")) {
  if (is.null(df) || nrow(df) == 0) return(data.frame())
  if (!"PuntajeFinal" %in% names(df)) df$PuntajeFinal <- NA
  df$PuntajeFinal <- suppressWarnings(as.numeric(df$PuntajeFinal))
  monto <- suppressWarnings(as.numeric(df$MontoFinanciamientoUC %||% NA)); monto[is.na(monto)] <- 0
  df$Monto <- monto
  df <- df[order(-df$PuntajeFinal, na.last = TRUE), , drop = FALSE]
  df$SuperaUmbral <- ifelse(is.na(df$PuntajeFinal), NA, df$PuntajeFinal >= umbral_aprobacion())
  acum <- cumsum(ifelse(isTRUE_v(df$SuperaUmbral), df$Monto, 0))
  df$MontoAcumulado <- ifelse(isTRUE_v(df$SuperaUmbral), acum, NA)
  df$DentroPresupuesto <- if (is.null(presupuesto)) NA else
    ifelse(isTRUE_v(df$SuperaUmbral), df$MontoAcumulado <= presupuesto, FALSE)
  df$Orden <- seq_len(nrow(df))
  rownames(df) <- NULL
  df
}
isTRUE_v <- function(x) !is.na(x) & x
