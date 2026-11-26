# ============================================================
# R/utilidades.R
# Funciones puras reutilizables (sin reactivos)
# ============================================================

# Operador null-coalesce
`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0) return(y)
  if (length(x) == 1 && is.na(x)) return(y)
  x
}

# Generador de IDs únicos
generar_id <- function(prefix) {
  paste0(prefix, format(Sys.time(), "%Y%m%d%H%M%S"), sample(1000:9999, 1))
}

# Cargar RDS con fallback
cargar_rds <- function(archivo, default = data.frame()) {
  if (file.exists(archivo)) {
    tryCatch({
      datos <- readRDS(archivo)
      if (is.data.frame(datos)) return(datos)
      return(default)
    }, error = function(e) {
      message("Error al cargar ", archivo, ": ", e$message)
      return(default)
    })
  } else {
    return(default)
  }
}

# Serialización segura a JSON
safe_to_json <- function(df) {
  if (is.null(df)) return("[]")
  if (is.data.frame(df)) {
    if (nrow(df) == 0) return("[]")
    return(jsonlite::toJSON(df, auto_unbox = TRUE, force = TRUE))
  }
  if (is.character(df) && length(df) == 1 && nzchar(df)) return(df)
  return("[]")
}

# Normalización de texto (para matching de carreras)
normalizar <- function(x) {
  x <- tolower(x)
  x <- iconv(x, to = "ASCII//TRANSLIT")
  x <- gsub("[[:punct:]]", "", x)
  x <- gsub("\\s+", " ", x)
  trimws(x)
}

# Extrae el código "PROY-XXXX" de un string "PROY-XXXX - Título"
extraer_codigo <- function(texto) {
  if (length(texto) == 0) return(character(0))
  sapply(texto, function(t) {
    if (is.null(t) || is.na(t) || t == "" ||
        t == "No hay proyectos" || t == "No hay proyectos aprobados") {
      return("")
    }
    if (grepl(" - ", t, fixed = TRUE)) {
      partes <- strsplit(t, " - ", fixed = TRUE)[[1]]
      primera <- trimws(partes[1])
      if (grepl("^PROY-", primera)) return(primera)
    }
    return("")
  }, USE.NAMES = FALSE)
}

# Extrae el título de un string "PROY-XXXX - Título"
extraer_titulo <- function(texto) {
  if (is.null(texto) || length(texto) == 0 || is.na(texto)) return("")
  partes <- strsplit(texto, " - ", fixed = TRUE)[[1]]
  if (length(partes) >= 2) return(trimws(paste(partes[-1], collapse = " - ")))
  return(trimws(texto))
}

# Extrae el título de un selector (más robusto)
extraer_titulo_selector <- function(texto) {
  if (is.null(texto) || length(texto) == 0 || is.na(texto)) return("")
  texto <- trimws(as.character(texto))
  if (!nzchar(texto)) return("")
  
  if (grepl(" - ", texto, fixed = TRUE)) {
    return(trimws(sub("^.*? - ", "", texto)))
  }
  if (startsWith(texto, "-")) {
    return(trimws(sub("^-\\s*", "", texto)))
  }
  return(texto)
}

# Compara dos proyectos (por código o por título)
match_proyecto <- function(proyecto_guardado, proyecto_seleccionado) {
  if (is.null(proyecto_guardado) || length(proyecto_guardado) == 0 ||
      is.na(proyecto_guardado) ||
      is.null(proyecto_seleccionado) || length(proyecto_seleccionado) == 0 ||
      is.na(proyecto_seleccionado)) {
    return(FALSE)
  }
  g <- trimws(as.character(proyecto_guardado))
  s <- trimws(as.character(proyecto_seleccionado))
  if (g == "" || s == "") return(FALSE)
  if (g == s) return(TRUE)
  
  cg <- trimws(as.character(extraer_codigo(g)[1]))
  cs <- trimws(as.character(extraer_codigo(s)[1]))
  if (nzchar(cg) && nzchar(cs) && cg == cs) return(TRUE)
  
  tg <- trimws(extraer_titulo(g))
  ts <- trimws(extraer_titulo(s))
  if (nzchar(tg) && nzchar(ts) && tg == ts) return(TRUE)
  
  return(FALSE)
}

# Cálculo de cumplimiento planificado vs ejecutado
calcular_cumplimiento <- function(planificado, ejecutado) {
  if (is.na(planificado) || is.na(ejecutado)) return(NA_real_)
  if (planificado == 0) {
    if (ejecutado == 0) return(100)
    return(0)
  }
  return((ejecutado / planificado) * 100)
}

# Texto según porcentaje
umbral_verde    <- function() as.numeric(if (exists("cfg")) cfg("monitoreo", "umbral_verde", default = 75) else 75)
umbral_amarillo <- function() as.numeric(if (exists("cfg")) cfg("monitoreo", "umbral_amarillo", default = 50) else 50)

determinar_texto <- function(porcentaje) {
  if (is.na(porcentaje)) return("No Aplica")
  if (porcentaje >= umbral_verde()) return("Cumplido")
  else if (porcentaje >= umbral_amarillo()) return("Parcialmente Cumplido")
  else return("Incumplido")
}

# Color según porcentaje
determinar_color <- function(porcentaje) {
  if (is.na(porcentaje)) return("#6c757d")
  if (porcentaje >= umbral_verde()) return("#28a745")
  else if (porcentaje >= umbral_amarillo()) return("#ffc107")
  else return("#dc3545")
}

# Semaforización simple
calcular_semaforizacion <- function(porcentaje) {
  ifelse(porcentaje >= umbral_verde(), "Verde", ifelse(porcentaje >= umbral_amarillo(), "Amarillo", "Rojo"))
}
# Cuenta palabras de un texto
contar_palabras <- function(x) {
  if (is.null(x) || length(x) == 0 || is.na(x) || !nzchar(trimws(x))) return(0L)
  length(strsplit(trimws(x), "\\s+")[[1]])
}

# ¿El texto contiene enlaces?
PATRON_ENLACE <- "(https?://|www\\.|\\b[a-z0-9-]+\\.(com|org|net|edu|gob|gov|ec|io|ly|info|me|co)(\\.[a-z]{2})?/)"
tiene_enlaces <- function(x) {
  !is.null(x) && length(x) > 0 && !is.na(x[1]) && grepl(PATRON_ENLACE, x[1], ignore.case = TRUE, perl = TRUE)
}

# Columnas donde SÍ se admite un enlace (referencias, registros y anexos)
COLUMNAS_CON_ENLACE <- c("Prop_Referencias", "Dir_AnexoRegistro", "Dir_AnexoProduccion",
                         "RedNacionalAnexo", "RedInternacionalAnexo", "ContraparteLegalizadaAnexo")

# Devuelve los nombres de los campos de texto que contienen enlaces
campos_con_enlaces <- function(registro) {
  cols <- setdiff(names(registro), COLUMNAS_CON_ENLACE)
  cols <- cols[vapply(cols, function(k) is.character(registro[[k]]) && tiene_enlaces(registro[[k]]), FALSE)]
  # En los JSON de equipo y resultados solo se admiten enlaces en campos de anexo
  cols[!vapply(cols, function(k) {
    x <- registro[[k]]
    if (!grepl("^\\s*\\[", x)) return(FALSE)
    df <- tryCatch(jsonlite::fromJSON(x), error = function(e) NULL)
    if (!is.data.frame(df)) return(FALSE)
    otras <- df[, !grepl("anexo", names(df)), drop = FALSE]
    !any(vapply(unlist(otras), tiene_enlaces, FALSE))
  }, FALSE)]
}

# Meses completos entre dos fechas (redondeado hacia arriba)
meses_entre <- function(inicio, fin) {
  if (is.null(inicio) || is.null(fin) || is.na(inicio) || is.na(fin)) return(NA_integer_)
  inicio <- as.Date(inicio); fin <- as.Date(fin)
  if (fin < inicio) return(NA_integer_)
  m <- (as.integer(format(fin, "%Y")) - as.integer(format(inicio, "%Y"))) * 12 +
    (as.integer(format(fin, "%m")) - as.integer(format(inicio, "%m")))
  if (as.integer(format(fin, "%d")) >= as.integer(format(inicio, "%d")) - 1) m <- m + 1
  as.integer(max(m, 1))
}

# Valida una cédula ecuatoriana (10 dígitos, dígito verificador módulo 10)
cedula_valida <- function(x) {
  if (is.null(x) || is.na(x) || !grepl("^[0-9]{10}$", x)) return(FALSE)
  d <- as.integer(strsplit(x, "")[[1]])
  prov <- d[1] * 10 + d[2]
  if (prov < 1 || (prov > 24 && prov != 30)) return(FALSE)
  if (d[3] > 5) return(FALSE)
  coef <- c(2, 1, 2, 1, 2, 1, 2, 1, 2)
  s <- d[1:9] * coef
  s[s > 9] <- s[s > 9] - 9
  ver <- (10 - (sum(s) %% 10)) %% 10
  ver == d[10]
}

# Escapa caracteres especiales para usar un texto del usuario en grepl()
escapar_regex <- function(x) gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", x %||% "")
