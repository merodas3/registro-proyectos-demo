# ============================================================
# R/proteccion_datos.R
# Protección de datos personales (LOPDP) — versión 4.
#
# - Registro de titulares cuyos datos recoge la herramienta.
# - Seudonimización: reemplazo de datos identificativos por códigos
#   alfanuméricos estables (HMAC-SHA256 con una clave secreta).
# - Depuración: identifica los proyectos cuyo plazo de conservación
#   venció y les aplica la seudonimización en el almacén.
#
# Todos los datos que recoge el sistema son ordinarios (acta del
# 26-11-2026, sección 3). No se piden datos sensibles.
# ============================================================

# Titulares y datos que se recogen (para el registro de la actividad de tratamiento)
TITULARES <- data.frame(
  Titular = c("Director del proyecto (docente investigador)",
              "Docentes colaboradores de la UCACUE",
              "Investigadores y colaboradores externos",
              "Estudiantes participantes (ayudantes, tesistas y otros)",
              "Personas de contacto y representantes de empresas u organizaciones aliadas",
              "Coordinadores de Departamento y autoridades que firman",
              "Usuarios de la herramienta (cuentas de acceso)"),
  Datos = c("Nombre, cédula o pasaporte, correo, teléfono, sede, facultad, carrera, cargo, dedicación, acreditación SENESCYT, proyectos previos",
            "Nombre, cédula, facultad, carrera, sede, cargo, producción y proyectos de los últimos 5 años",
            "Nombre, cédula o pasaporte, institución, país, tipo de colaboración, producción",
            "Nombre, cédula, nivel, facultad, carrera o programa, sede, tipo de participación",
            "Nombre, cargo, correo y teléfono del contacto; nombre del representante legal",
            "Nombre y cargo",
            "Usuario, nombre, correo, rol, fecha de último acceso; contraseña solo como hash"),
  Columnas = c("Director, Dir_Cedula, Dir_Correo, Dir_Telefono, Dir_* ; Prop_FirmaDirector",
               "ColaboresInternos (JSON: nombre, cedula, ...)",
               "ColaboresExternos (JSON: nombre, cedula, ...)",
               "EstudiantesColaboradores (JSON: nombre, cedula, ...)",
               "Empresa_Representante, Empresa_ContactoNombre, Empresa_ContactoCargo, Empresa_ContactoCorreo, Empresa_ContactoTelefono",
               "Responsable, Prop_FirmaJefeInv",
               "Tabla usuarios"),
  Categoria = "Ordinarios",
  stringsAsFactors = FALSE
)

# Columnas identificativas de la tabla "proyectos" y prefijo del seudónimo
COLUMNAS_IDENTIFICATIVAS <- list(
  DIR = c("Director", "Prop_FirmaDirector"),
  RESP = c("Responsable", "Prop_FirmaJefeInv"),
  EMP = c("Empresa_Representante", "Empresa_ContactoNombre")
)
COLUMNAS_A_BORRAR <- c("Dir_Cedula", "Dir_Correo", "Dir_Telefono", "Empresa_ContactoCorreo",
                       "Empresa_ContactoTelefono", "Empresa_ContactoCargo")
COLUMNAS_EQUIPO <- c(ColaboresInternos = "DOC", ColaboresExternos = "EXT",
                     EstudiantesColaboradores = "EST")
# Columnas de otras tablas con nombres de personas
COLUMNAS_NOMBRES_OTRAS <- list(cronograma = "Responsables", riesgos = "Responsable",
                               indicadores = "Responsable", seguimiento = "Responsable",
                               ppto_interno = "Campo1")

clave_seudonimo <- function() {
  k <- Sys.getenv("PROINV_CLAVE_SEUDONIMO")
  if (nzchar(k)) return(k)
  if (isTRUE(cfg("convocatoria", "demo"))) return("clave-solo-para-la-demo")
  stop("Defina la variable de entorno PROINV_CLAVE_SEUDONIMO (clave secreta de seudonimización). ",
       "Guárdela fuera del código; sin ella los códigos no se pueden reproducir.")
}

# Código estable: el mismo valor siempre da el mismo código
seudonimo <- function(valor, prefijo = "P", clave = clave_seudonimo()) {
  v <- normalizar(as.character(valor))
  out <- paste0(prefijo, "-", toupper(substr(as.character(openssl::sha256(v, key = clave)), 1, 10)))
  out[is.na(valor) | !nzchar(trimws(as.character(valor)))] <- ""
  out
}

# Conteo de titulares registrados (para el registro de actividad de tratamiento)
contar_titulares <- function(proyectos) {
  n_json <- function(col) {
    if (!col %in% names(proyectos)) return(0L)
    sum(vapply(proyectos[[col]], function(x) nrow(json_a_df(x)), 0L))
  }
  n_col <- function(col) if (col %in% names(proyectos)) sum(!is.na(proyectos[[col]]) & nzchar(trimws(proyectos[[col]]))) else 0L
  data.frame(
    Titular = TITULARES$Titular[1:5],
    Registros = c(n_col("Director"), n_json("ColaboresInternos"), n_json("ColaboresExternos"),
                  n_json("EstudiantesColaboradores"),
                  n_col("Empresa_ContactoNombre") + n_col("Empresa_Representante")),
    stringsAsFactors = FALSE)
}

# Seudonimiza una tabla de proyectos. Devuelve list(proyectos, diccionario nombre -> código)
seudonimizar_proyectos <- function(df, clave = clave_seudonimo()) {
  dic <- character(0)
  if (is.null(df) || nrow(df) == 0) return(list(proyectos = df, diccionario = dic))
  for (i in seq_len(nrow(df))) {
    # Director: el código se calcula con la cédula (o el nombre si falta)
    base_dir <- if ("Dir_Cedula" %in% names(df) && !is.na(df$Dir_Cedula[i]) && nzchar(df$Dir_Cedula[i]))
      df$Dir_Cedula[i] else df$Director[i] %||% ""
    cod_dir <- seudonimo(base_dir, "INV", clave)
    if ("Director" %in% names(df) && nzchar(df$Director[i] %||% "")) dic[df$Director[i]] <- cod_dir
    for (pref in names(COLUMNAS_IDENTIFICATIVAS)) for (col in intersect(COLUMNAS_IDENTIFICATIVAS[[pref]], names(df))) {
      x <- df[[col]][i]
      if (is.na(x) || !nzchar(trimws(x))) next
      cod <- if (pref == "DIR") cod_dir else seudonimo(x, pref, clave)
      dic[x] <- cod
      df[[col]][i] <- cod
    }
    for (col in names(COLUMNAS_EQUIPO)) {
      if (!col %in% names(df)) next
      eq <- json_a_df(df[[col]][i])
      if (nrow(eq) == 0) next
      base <- if ("cedula" %in% names(eq)) ifelse(is.na(eq$cedula) | !nzchar(eq$cedula), eq$nombre, eq$cedula) else eq$nombre
      cods <- seudonimo(base, if (identical(COLUMNAS_EQUIPO[[col]], "DOC")) "INV" else COLUMNAS_EQUIPO[[col]], clave)
      if ("nombre" %in% names(eq)) { dic[eq$nombre[nzchar(eq$nombre %||% "")]] <- cods[nzchar(eq$nombre %||% "")]; eq$nombre <- cods }
      for (k in intersect(c("cedula", "correo", "telefono"), names(eq))) eq[[k]] <- ""
      df[[col]][i] <- as.character(jsonlite::toJSON(eq, auto_unbox = TRUE))
    }
  }
  for (col in intersect(COLUMNAS_A_BORRAR, names(df))) df[[col]] <- ifelse(is.na(df[[col]]), NA, "")
  if ("Usuario" %in% names(df)) df$Usuario <- seudonimo(df$Usuario, "USR", clave)
  list(proyectos = df, diccionario = dic[nzchar(names(dic))])
}

# Reemplaza nombres conocidos en columnas de texto de otras tablas
seudonimizar_texto <- function(x, diccionario) {
  if (length(diccionario) == 0) return(x)
  orden <- order(-nchar(names(diccionario)))        # primero los nombres más largos
  for (n in names(diccionario)[orden]) x <- gsub(n, diccionario[[n]], x, fixed = TRUE)
  x
}

# Seudonimiza todas las tablas (para exportar o depurar)
seudonimizar_tablas <- function(tablas, clave = clave_seudonimo()) {
  r <- seudonimizar_proyectos(tablas$proyectos, clave)
  tablas$proyectos <- r$proyectos
  for (t in names(COLUMNAS_NOMBRES_OTRAS)) {
    df <- tablas[[t]]; col <- COLUMNAS_NOMBRES_OTRAS[[t]]
    if (is.null(df) || nrow(df) == 0 || !col %in% names(df)) next
    df[[col]] <- seudonimizar_texto(as.character(df[[col]]), r$diccionario)
    tablas[[t]] <- df
  }
  tablas
}

# Proyectos cuyo plazo de conservación venció.
# - Finalizados (aprobados): FechaFin + anios_tras_cierre.
# - No aprobados (rechazados): FechaRegistro + anios_no_aprobados (si está definido).
proyectos_para_depurar <- function(df, hoy = Sys.Date(),
                                   anios_cierre = cfg("proteccion_datos", "anios_conservacion_tras_cierre", default = 5),
                                   anios_rechazo = cfg("proteccion_datos", "anios_conservacion_no_aprobados")) {
  if (is.null(df) || nrow(df) == 0) return(df[0, , drop = FALSE])
  ya <- if ("Depurado" %in% names(df)) !is.na(df$Depurado) & nzchar(df$Depurado) else rep(FALSE, nrow(df))
  fin <- suppressWarnings(as.Date(as.character(df$FechaFin %||% NA)))
  reg <- suppressWarnings(as.Date(substr(as.character(df$FechaRegistro %||% NA), 1, 10)))
  est <- as.character(df$Estado)
  vence <- rep(as.Date(NA), nrow(df))
  ap <- !is.na(est) & est == "Aprobado" & !is.na(fin)
  vence[ap] <- seq_vencimiento(fin[ap], anios_cierre)
  if (!is.null(anios_rechazo)) {
    re <- !is.na(est) & est == "Rechazado" & !is.na(reg)
    vence[re] <- seq_vencimiento(reg[re], anios_rechazo)
  }
  sel <- !ya & !is.na(vence) & vence <= hoy
  out <- df[sel, , drop = FALSE]
  if (nrow(out)) out$VenceConservacion <- as.character(vence[sel])
  out
}
seq_vencimiento <- function(fechas, anios) {
  if (length(fechas) == 0) return(as.Date(character(0)))
  as.Date(vapply(fechas, function(f) as.character(seq(f, by = paste(anios, "years"), length.out = 2)[2]), ""))
}
