# ============================================================
# R/autenticacion.R
# Usuarios, contraseñas y roles (versión 4).
#
# - Las contraseñas NUNCA se guardan en claro: se guarda un hash
#   bcrypt-pbkdf (paquete openssl) con sal aleatoria por usuario.
# - Roles: postulante, direccion, proteccion_datos.
# - Bloqueo temporal tras varios intentos fallidos.
# - Los usuarios viven en la tabla "usuarios" de la capa de
#   almacenamiento (R/almacenamiento.R).
# ============================================================

ROLES <- c("Postulante (investigador)" = "postulante",
           "Dirección de Investigación y Desarrollo" = "direccion",
           "Protección de Datos" = "proteccion_datos")
nombre_rol <- function(rol) {
  n <- names(ROLES)[match(rol, ROLES)]
  ifelse(is.na(n), rol, n)
}

# Qué puede hacer cada rol
PERMISOS <- list(
  postulante       = c("registrar", "gestionar_propios", "monitoreo_propios", "instrucciones"),
  direccion        = c("registrar", "gestionar_todos", "aprobar", "evaluar", "eliminar",
                       "monitoreo_todos", "panel", "usuarios", "proteccion_datos", "instrucciones"),
  proteccion_datos = c("proteccion_datos", "instrucciones")
)
tiene_permiso <- function(usuario, permiso) {
  !is.null(usuario) && permiso %in% (PERMISOS[[usuario$Rol]] %||% character(0))
}

RONDAS_HASH <- 64L

hash_contrasena <- function(clave) {
  stopifnot(is.character(clave), length(clave) == 1, nzchar(clave))
  sal <- openssl::rand_bytes(16)
  h <- openssl::bcrypt_pbkdf(enc2utf8(clave), sal, rounds = RONDAS_HASH, size = 32L)
  paste("bcrypt_pbkdf", RONDAS_HASH, paste(as.character(sal), collapse = ""),
        paste(as.character(h), collapse = ""), sep = "$")
}

.hex_a_raw <- function(x) as.raw(strtoi(substring(x, seq(1, nchar(x), 2), seq(2, nchar(x), 2)), 16L))

verificar_contrasena <- function(clave, hash_guardado) {
  if (is.null(clave) || is.null(hash_guardado) || is.na(hash_guardado) || !nzchar(clave)) return(FALSE)
  partes <- strsplit(hash_guardado, "$", fixed = TRUE)[[1]]
  if (length(partes) != 4 || partes[1] != "bcrypt_pbkdf") return(FALSE)
  sal <- .hex_a_raw(partes[3]); esperado <- .hex_a_raw(partes[4])
  h <- openssl::bcrypt_pbkdf(enc2utf8(clave), sal, rounds = as.integer(partes[2]),
                             size = length(esperado))
  # comparación en tiempo constante
  length(h) == length(esperado) && sum(as.integer(xor(h, esperado))) == 0
}

# Reglas mínimas de contraseña
problemas_contrasena <- function(clave, usuario = "") {
  p <- character(0)
  if (nchar(clave) < 10) p <- c(p, "Debe tener al menos 10 caracteres.")
  if (!grepl("[A-Za-z]", clave) || !grepl("[0-9]", clave)) p <- c(p, "Debe combinar letras y números.")
  if (nzchar(usuario) && grepl(tolower(usuario), tolower(clave), fixed = TRUE))
    p <- c(p, "No debe contener el nombre de usuario.")
  p
}

# Contraseña temporal aleatoria (se muestra una sola vez al crearla)
contrasena_temporal <- function() {
  simbolos <- c(LETTERS[-c(9, 15)], letters[-c(9, 12, 15)], 2:9)
  b <- as.integer(openssl::rand_bytes(12))
  paste0(paste(simbolos[(b %% length(simbolos)) + 1], collapse = ""), "-", 10 + (b[1] %% 89))
}

COLUMNAS_USUARIO <- c("Usuario", "Nombre", "Correo", "Rol", "Facultad", "Hash", "Activo",
                      "CambiarClave", "Creado", "UltimoAcceso", "IntentosFallidos",
                      "BloqueadoHasta", "AvisoAceptado")

leer_usuarios <- function() {
  u <- almacen_leer("usuarios")
  for (col in setdiff(COLUMNAS_USUARIO, names(u))) u[[col]] <- if (nrow(u)) NA else character(0)
  u
}

normalizar_usuario <- function(x) tolower(trimws(x %||% ""))

crear_usuario <- function(usuario, nombre, correo, rol, clave = NULL, facultad = "",
                          cambiar_clave = TRUE) {
  usuario <- normalizar_usuario(usuario)
  if (!grepl("^[a-z0-9._-]{3,40}$", usuario))
    stop("El usuario debe tener entre 3 y 40 caracteres: letras minúsculas, números, punto, guion.")
  if (!rol %in% ROLES) stop("Rol no válido: ", rol)
  u <- leer_usuarios()
  if (usuario %in% u$Usuario) stop("Ya existe el usuario ", usuario)
  temporal <- is.null(clave)
  if (temporal) clave <- contrasena_temporal()
  fila <- data.frame(Usuario = usuario, Nombre = nombre, Correo = correo, Rol = rol,
                     Facultad = facultad, Hash = hash_contrasena(clave), Activo = TRUE,
                     CambiarClave = cambiar_clave, Creado = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                     UltimoAcceso = NA_character_, IntentosFallidos = 0L,
                     BloqueadoHasta = NA_character_, AvisoAceptado = NA_character_,
                     stringsAsFactors = FALSE)
  almacen_escribir("usuarios", unir_tablas(u, fila))
  invisible(if (temporal) clave else TRUE)
}

actualizar_usuario <- function(usuario, ...) {
  cambios <- list(...)
  u <- leer_usuarios()
  i <- which(u$Usuario == normalizar_usuario(usuario))
  if (length(i) != 1) stop("No existe el usuario ", usuario)
  for (k in names(cambios)) u[[k]][i] <- cambios[[k]]
  almacen_escribir("usuarios", u)
  invisible(u[i, , drop = FALSE])
}

cambiar_contrasena <- function(usuario, clave_nueva, obligar_cambio = FALSE) {
  actualizar_usuario(usuario, Hash = hash_contrasena(clave_nueva), CambiarClave = obligar_cambio,
                     IntentosFallidos = 0L, BloqueadoHasta = NA_character_)
}

MAX_INTENTOS   <- 5L
MINUTOS_BLOQUEO <- 15

# Devuelve list(ok, usuario, mensaje)
autenticar <- function(usuario, clave, ahora = Sys.time()) {
  usuario <- normalizar_usuario(usuario)
  u <- leer_usuarios()
  i <- which(u$Usuario == usuario)
  generico <- "Usuario o contraseña incorrectos."
  if (length(i) != 1) {
    hash_contrasena("relleno-tiempo-constante")   # mismo tiempo que un usuario existente
    return(list(ok = FALSE, mensaje = generico))
  }
  fila <- u[i, , drop = FALSE]
  if (!isTRUE(as.logical(fila$Activo))) return(list(ok = FALSE, mensaje = "La cuenta está desactivada. Contacte a la Dirección de Investigación."))
  bloq <- suppressWarnings(as.POSIXct(fila$BloqueadoHasta))
  if (length(bloq) == 1 && !is.na(bloq) && bloq > ahora)
    return(list(ok = FALSE, mensaje = sprintf("Cuenta bloqueada por intentos fallidos hasta las %s.",
                                             format(bloq, "%H:%M"))))
  if (!verificar_contrasena(clave, fila$Hash)) {
    n <- (suppressWarnings(as.integer(fila$IntentosFallidos)) %||% 0L) + 1L
    if (n >= MAX_INTENTOS) {
      actualizar_usuario(usuario, IntentosFallidos = 0L,
                         BloqueadoHasta = format(ahora + MINUTOS_BLOQUEO * 60, "%Y-%m-%d %H:%M:%S"))
      registrar_bitacora("bloqueo", "Intentos fallidos", usuario = usuario)
    } else actualizar_usuario(usuario, IntentosFallidos = n)
    return(list(ok = FALSE, mensaje = generico))
  }
  actualizar_usuario(usuario, IntentosFallidos = 0L, BloqueadoHasta = NA_character_,
                     UltimoAcceso = format(ahora, "%Y-%m-%d %H:%M:%S"))
  fila <- leer_usuarios()[which(leer_usuarios()$Usuario == usuario), , drop = FALSE]
  fila$Hash <- NULL                          # el hash no sale de esta función
  list(ok = TRUE, usuario = as.list(fila), mensaje = "")
}

# Si no hay usuarios, crea uno de la Dirección con variables de entorno
# PROINV_ADMIN_USUARIO y PROINV_ADMIN_CLAVE (solo en la primera instalación).
iniciar_usuarios <- function() {
  u <- leer_usuarios()
  if (nrow(u) > 0) return(invisible(FALSE))
  us <- Sys.getenv("PROINV_ADMIN_USUARIO"); cl <- Sys.getenv("PROINV_ADMIN_CLAVE")
  if (nzchar(us) && nzchar(cl)) {
    crear_usuario(us, "Administrador Dirección", "", "direccion", clave = cl, cambiar_clave = TRUE)
    message("Usuario inicial de la Dirección creado: ", us)
    return(invisible(TRUE))
  }
  message("No hay usuarios. Cree el primero con herramientas/crear_usuario.R ",
          "o con las variables PROINV_ADMIN_USUARIO y PROINV_ADMIN_CLAVE.")
  invisible(FALSE)
}
