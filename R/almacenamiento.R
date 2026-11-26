# ============================================================
# R/almacenamiento.R
# Capa de almacenamiento aislada (versión 4).
#
# TODA lectura y escritura de datos pasa por estas funciones. Los
# módulos ya no llaman a readRDS()/saveRDS() sobre proinv/.
#
#   almacen_leer(tabla)            -> data.frame
#   almacen_escribir(tabla, df)    -> escribe la tabla completa
#   guardar_tabla(tabla, df)       -> guarda lo que cambió en la sesión
#                                     (por proyecto) sin pisar lo que
#                                     otros usuarios guardaron
#
# Motores (config/convocatoria.yml, sección "almacenamiento"):
#   - "rds" (predeterminado): un archivo .rds por tabla en proinv/.
#   - "dbi": cualquier base relacional con conector DBI (MySQL/MariaDB,
#     SQL Server por ODBC, PostgreSQL, SQLite). Se dejó preparado para
#     la migración que hará TI; NO es el motor en uso. Ver
#     docs/ESQUEMA_BASE_DATOS.md.
# ============================================================

# Tablas de proyectos y columna(s) que identifican al proyecto de cada fila
TABLAS_PROYECTO <- c("proyectos", "cronograma", "gastos", "riesgos", "seguimiento",
                     "medios_verificacion", "indicadores", "ppto_interno",
                     "outputs_proyecto")
COLUMNA_CLAVE <- c(proyectos = "Codigo", cronograma = "DescripcionProyecto",
                   gastos = "Proyecto", riesgos = "Proyecto", seguimiento = "Proyecto",
                   medios_verificacion = "Proyecto", indicadores = "Proyecto",
                   ppto_interno = "Proyecto", outputs_proyecto = "Proyecto")
# Tablas del sistema (no dependen de un proyecto)
TABLAS_SISTEMA <- c("usuarios", "bitacora")

# Columnas de "proyectos" que solo la Dirección puede cambiar. Si guarda
# otro rol, se conserva el valor almacenado.
COLUMNAS_PROTEGIDAS <- c("Codigo", "CodigoProvisional", "Estado", "FechaAprobacion",
                         "Usuario", "Eval_Puntaje1", "Eval_Puntaje2", "Eval_Puntaje3",
                         "PuntajeFinal", "Eval_Fecha", "Eval_Observaciones",
                         "Eval_RegistradoPor", "Depurado")

motor_almacen <- function() cfg("almacenamiento", "motor", default = "rds")
# La variable de entorno PROINV_CARPETA_DATOS tiene prioridad (útil para pruebas y servidores).
dir_almacen   <- function() {
  d <- Sys.getenv("PROINV_CARPETA_DATOS")
  if (nzchar(d)) d else cfg("almacenamiento", "carpeta", default = "proinv")
}

# ─── Motor RDS ───
.rds_ruta <- function(tabla) file.path(dir_almacen(), paste0(tabla, ".rds"))
.rds_leer <- function(tabla) {
  ruta <- .rds_ruta(tabla)
  if (!file.exists(ruta)) return(data.frame())
  tryCatch({
    d <- readRDS(ruta)
    if (is.data.frame(d)) d else data.frame()
  }, error = function(e) { message("Error al leer ", ruta, ": ", e$message); data.frame() })
}
.rds_escribir <- function(tabla, df) {
  if (!dir.exists(dir_almacen())) dir.create(dir_almacen(), recursive = TRUE)
  ruta <- .rds_ruta(tabla)
  tmp <- paste0(ruta, ".tmp")
  saveRDS(df, tmp)
  file.rename(tmp, ruta)   # reemplazo atómico: no queda un archivo a medio escribir
  invisible(TRUE)
}

# ─── Motor DBI (preparado para la migración; no se usa por defecto) ───
# config:
#   almacenamiento:
#     motor: dbi
#     dbi:
#       paquete: RMariaDB      # o odbc, RPostgres, RSQLite
#       funcion: MariaDB       # o odbc, Postgres, SQLite
#       parametros: {host: ..., dbname: ..., user: ...}
#       variable_clave: PROINV_DB_CLAVE   # la contraseña se lee de una variable de entorno
.dbi_conexion <- local({
  con <- NULL
  function() {
    if (!is.null(con) && isTRUE(tryCatch(DBI::dbIsValid(con), error = function(e) FALSE))) return(con)
    p <- cfg("almacenamiento", "dbi", default = list())
    if (is.null(p$paquete) || is.null(p$funcion))
      stop("Configure almacenamiento: dbi: paquete y funcion en convocatoria.yml")
    drv <- getExportedValue(p$paquete, p$funcion)()
    args <- c(list(drv), p$parametros %||% list())
    if (!is.null(p$variable_clave) && nzchar(Sys.getenv(p$variable_clave)))
      args$password <- Sys.getenv(p$variable_clave)
    con <<- do.call(DBI::dbConnect, args)
    con
  }
})
.dbi_leer <- function(tabla) {
  con <- .dbi_conexion()
  if (!DBI::dbExistsTable(con, tabla)) return(data.frame())
  as.data.frame(DBI::dbReadTable(con, tabla), stringsAsFactors = FALSE)
}
.dbi_escribir <- function(tabla, df) {
  con <- .dbi_conexion()
  DBI::dbWithTransaction(con, {
    DBI::dbWriteTable(con, tabla, df, overwrite = TRUE)
  })
  invisible(TRUE)
}

# ─── Interfaz pública ───
almacen_leer <- function(tabla) {
  switch(motor_almacen(),
         rds = .rds_leer(tabla),
         dbi = .dbi_leer(tabla),
         stop("Motor de almacenamiento desconocido: ", motor_almacen()))
}
almacen_escribir <- function(tabla, df) {
  if (is.null(df) || !is.data.frame(df)) df <- data.frame()
  switch(motor_almacen(),
         rds = .rds_escribir(tabla, df),
         dbi = .dbi_escribir(tabla, df),
         stop("Motor de almacenamiento desconocido: ", motor_almacen()))
}

# Código del proyecto de cada fila ("PROY-0001 - Título" -> "PROY-0001").
# Algunas tablas heredadas guardan el TÍTULO del proyecto (p. ej. indicadores);
# en ese caso se traduce con 'titulos' (título normalizado -> código).
claves_proyecto <- function(tabla, df, titulos = NULL) {
  col <- COLUMNA_CLAVE[[tabla]]
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) return(character(0))
  if (is.null(col) || !col %in% names(df)) return(rep("", nrow(df)))
  x <- trimws(as.character(df[[col]]))
  x[is.na(x)] <- ""
  k <- ifelse(grepl("^PROY-", x), trimws(sub("\\s+-\\s+.*$", "", x)), x)
  if (length(titulos)) {
    sin_codigo <- !grepl("^PROY-", k) & nzchar(k)
    hit <- titulos[normalizar(k[sin_codigo])]
    k[sin_codigo] <- ifelse(is.na(hit), k[sin_codigo], hit)
  }
  k
}
mapa_titulos <- function(...) {
  ps <- list(...)
  out <- character(0)
  for (p in ps) if (!is.null(p) && nrow(p) > 0 && all(c("Codigo", "Titulo") %in% names(p)))
    out <- c(out, setNames(as.character(p$Codigo), normalizar(as.character(p$Titulo))))
  out[!duplicated(names(out))]
}

# Une filas agregando columnas faltantes en ambos lados
unir_tablas <- function(a, b) {
  if (is.null(a) || nrow(a) == 0) return(if (is.null(b)) data.frame() else b)
  if (is.null(b) || nrow(b) == 0) return(a)
  for (col in setdiff(names(b), names(a))) a[[col]] <- rep(NA, nrow(a))
  for (col in setdiff(names(a), names(b))) b[[col]] <- rep(NA, nrow(b))
  rbind(a, b[, names(a), drop = FALSE])
}

# Mapa código provisional -> definitivo (para sesiones abiertas antes de una aprobación)
mapa_codigos <- function(proyectos = almacen_leer("proyectos")) {
  if (!all(c("Codigo", "CodigoProvisional") %in% names(proyectos))) return(character(0))
  ok <- !is.na(proyectos$CodigoProvisional) & nzchar(proyectos$CodigoProvisional)
  setNames(as.character(proyectos$Codigo[ok]), as.character(proyectos$CodigoProvisional[ok]))
}
traducir_codigos <- function(tabla, df, mapa) {
  if (length(mapa) == 0 || is.null(df) || nrow(df) == 0) return(df)
  cols <- intersect(names(df), unique(c(COLUMNA_CLAVE[[tabla]], "Proyecto",
                                         "DescripcionProyecto", "CodigoProyecto")))
  for (cc in cols) {
    x <- as.character(df[[cc]])
    for (viejo in names(mapa)) {
      patron <- paste0("^", escapar_regex(viejo), "(?![0-9])")
      x <- ifelse(is.na(x), x, sub(patron, mapa[[viejo]], x, perl = TRUE))
    }
    df[[cc]] <- x
  }
  df
}

# ─── Estado del almacén por sesión ───
# Cada sesión guarda una "foto" de lo que cargó. Al guardar, solo se
# escriben los proyectos que cambiaron en la sesión; los demás se toman
# del almacén. Así dos personas pueden trabajar a la vez en proyectos
# distintos sin borrarse los cambios.
estado_sesion <- function(session = getDefaultReactiveDomain()) {
  if (is.null(session)) return(NULL)
  if (is.null(session$userData$almacen)) session$userData$almacen <- new.env(parent = emptyenv())
  session$userData$almacen
}

# Carga una tabla para la sesión, filtrada según el usuario, y guarda la foto
cargar_tabla_sesion <- function(tabla, usuario = NULL, codigos_visibles = NULL,
                                session = getDefaultReactiveDomain()) {
  df <- almacen_leer(tabla)
  if (!is.null(codigos_visibles) && nrow(df) > 0) {
    tit <- if (tabla == "proyectos") NULL else mapa_titulos(almacen_leer("proyectos"))
    df <- df[claves_proyecto(tabla, df, tit) %in% codigos_visibles, , drop = FALSE]
    rownames(df) <- NULL
  }
  est <- estado_sesion(session)
  if (!is.null(est)) {
    est$foto[[tabla]] <- df
    est$usuario <- usuario
  }
  df
}

# Guarda los cambios de la sesión en una tabla de proyectos
guardar_tabla <- function(tabla, df, session = getDefaultReactiveDomain()) {
  if (is.null(df) || !is.data.frame(df)) df <- data.frame()
  est <- estado_sesion(session)
  if (is.null(est) || !tabla %in% TABLAS_PROYECTO) {   # fuera de una sesión: escritura directa
    almacen_escribir(tabla, df)
    return(invisible(df))
  }
  if (is.null(est$foto)) est$foto <- list()
  foto <- est$foto[[tabla]] %||% data.frame()
  actual <- almacen_leer(tabla)
  mapa <- mapa_codigos(if (tabla == "proyectos") actual else almacen_leer("proyectos"))
  df_t   <- traducir_codigos(tabla, df, mapa)
  foto_t <- traducir_codigos(tabla, foto, mapa)

  tit <- if (tabla == "proyectos") NULL else
    mapa_titulos(est$foto$proyectos, almacen_leer("proyectos"))
  k_ses  <- claves_proyecto(tabla, df_t, tit)
  k_foto <- claves_proyecto(tabla, foto_t, tit)
  k_act  <- claves_proyecto(tabla, actual, tit)

  # Proyectos que la sesión cambió (agregó, modificó o eliminó)
  todas <- union(k_ses, k_foto)
  cambiadas <- todas[vapply(todas, function(k) {
    a <- df_t[k_ses == k, , drop = FALSE]; b <- foto_t[k_foto == k, , drop = FALSE]
    rownames(a) <- NULL; rownames(b) <- NULL
    !isTRUE(all.equal(a, b, check.attributes = FALSE))
  }, logical(1))]

  if (length(cambiadas) == 0) return(invisible(df))

  nuevas <- df_t[k_ses %in% cambiadas, , drop = FALSE]

  # Rol distinto de Dirección: se conservan las columnas protegidas del almacén
  rol <- est$usuario$Rol %||% "direccion"
  if (tabla == "proyectos" && !identical(rol, "direccion") && nrow(nuevas) > 0 && nrow(actual) > 0) {
    for (i in seq_len(nrow(nuevas))) {
      j <- which(k_act == claves_proyecto(tabla, nuevas[i, , drop = FALSE]))
      if (length(j) == 0) next
      for (col in intersect(COLUMNAS_PROTEGIDAS, names(actual))) {
        if (!col %in% names(nuevas)) nuevas[[col]] <- NA
        nuevas[[col]][i] <- actual[[col]][j[1]]
      }
    }
  }

  resultado <- unir_tablas(actual[!k_act %in% cambiadas, , drop = FALSE], nuevas)
  rownames(resultado) <- NULL
  almacen_escribir(tabla, resultado)
  est$foto[[tabla]] <- df
  invisible(df)
}

# Todos los códigos guardados (para asignar códigos nuevos sin repetir)
codigos_almacenados <- function() {
  p <- almacen_leer("proyectos")
  c(if ("Codigo" %in% names(p)) as.character(p$Codigo),
    if ("CodigoProvisional" %in% names(p)) as.character(p$CodigoProvisional))
}

# ─── Bitácora de acciones (quién hizo qué y cuándo) ───
registrar_bitacora <- function(accion, detalle = "", usuario = NULL) {
  usuario <- usuario %||% tryCatch(estado_sesion()$usuario$Usuario, error = function(e) NULL) %||% "sistema"
  b <- almacen_leer("bitacora")
  fila <- data.frame(Fecha = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), Usuario = usuario,
                     Accion = accion, Detalle = as.character(detalle), stringsAsFactors = FALSE)
  almacen_escribir("bitacora", unir_tablas(b, fila))
  invisible(TRUE)
}
