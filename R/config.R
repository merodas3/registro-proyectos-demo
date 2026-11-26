# ============================================================
# R/config.R
# Lectura de config/convocatoria.yml
# ============================================================

cargar_config <- function(ruta = "config/convocatoria.yml") {
  if (!file.exists(ruta)) stop("No se encontró el archivo de configuración: ", ruta)
  yaml::read_yaml(ruta, fileEncoding = "UTF-8")
}

CONFIG <- cargar_config()

# Acceso seguro: cfg("financiamiento", "monto_maximo_usd")
cfg <- function(..., default = NULL) {
  x <- CONFIG
  for (k in c(...)) {
    if (is.null(x) || !is.list(x) || is.null(x[[k]])) return(default)
    x <- x[[k]]
  }
  if (is.null(x)) default else x
}

# Nombre de la convocatoria vigente (o el provisional)
CONVOCATORIA_VIGENTE <- cfg("convocatoria", "nombre",
                            default = cfg("convocatoria", "nombre_provisional",
                                          default = "Convocatoria vigente"))

# Convocatorias anteriores: solo para consultar proyectos ya registrados
CONVOCATORIAS_ANTERIORES <- c(
  "XVII Convocatoria de Proyectos de Investigación, Desarrollo e Innovación IDEIN 2025",
  "XVI Convocatoria de Proyectos I+D para Grupos de Investigación Institucionales: Teams",
  "XV Convocatoria de Proyectos de Investigación sobre cambio global: Future World",
  "XIV Convocatoria de Proyectos de Investigación: Las 5P del Desarrollo"
)

CATEGORIAS  <- unlist(cfg("categorias", default = list()))
MODALIDADES <- unlist(cfg("modalidades", default = list()))

# ─── Reglas por categoría (bases v6, secciones 3 y 7.1) ───
# "Categoría A: ..." -> "A"
letra_categoria <- function(x) {
  if (is.null(x) || length(x) == 0 || is.na(x[1]) || !nzchar(x[1])) return("")
  m <- regmatches(x[1], regexpr("Categor[ií]a\\s+([A-Z])", x[1]))
  if (length(m) == 0) return("")
  sub(".*\\s+([A-Z])$", "\\1", m)
}
regla_categoria <- function(categoria, clave, default = NULL) {
  l <- letra_categoria(categoria)
  if (!nzchar(l)) return(default)
  cfg("reglas_categoria", l, clave, default = default)
}
# Código corto de un tipo de proyecto: "I+D+i (Investigación, ...)" -> "I+D+i"
codigo_modalidad <- function(x) {
  if (is.null(x) || length(x) == 0 || is.na(x[1])) return("")
  trimws(sub("\\s*\\(.*$", "", x[1]))
}

# Tope de financiamiento UCACUE según la duración (sección 7):
# hasta USD 20.000 por año de ejecución y hasta USD 40.000 por proyecto.
tope_financiamiento <- function(meses = NA) {
  anual <- cfg("financiamiento", "monto_maximo_anual_usd")
  total <- cfg("financiamiento", "monto_maximo_proyecto_usd",
               default = cfg("financiamiento", "monto_maximo_usd"))
  if (is.null(anual)) return(total)
  m <- suppressWarnings(as.numeric(meses))
  anios <- if (length(m) == 1 && !is.na(m) && m > 0) ceiling(m / 12) else
    ceiling(cfg("duracion", "maxima_meses", default = 12) / 12)
  t <- anual * anios
  if (!is.null(total)) min(t, total) else t
}

formato_usd <- function(x) paste0("USD ", format(round(as.numeric(x), 2), big.mark = ".",
                                                  decimal.mark = ",", nsmall = 2))

opciones_o_pendiente <- function(x) {
  if (length(x) == 0) c("Pendiente de bases" = "PENDIENTE") else x
}

# Indica si hoy se pueden registrar proyectos nuevos
postulacion_abierta <- function(hoy = Sys.Date()) {
  if (identical(cfg("convocatoria", "aplicar_plazo", default = TRUE), FALSE)) return(TRUE)
  ap <- cfg("convocatoria", "fecha_apertura")
  ci <- cfg("convocatoria", "fecha_cierre")
  if (!is.null(ap) && hoy < as.Date(ap)) return(FALSE)
  if (!is.null(ci) && hoy > as.Date(ci)) return(FALSE)
  TRUE
}

# Ruta de Chrome para PDF
ruta_chrome <- function() {
  r <- cfg("sistema", "ruta_chrome")
  if (!is.null(r) && file.exists(r)) return(r)
  env <- Sys.getenv("CHROMOTE_CHROME")
  if (nzchar(env) && file.exists(env)) return(env)
  candidatas <- c(
    "C:/Program Files/Google/Chrome/Application/chrome.exe",
    "C:/Program Files (x86)/Google/Chrome/Application/chrome.exe",
    "/usr/bin/google-chrome", "/usr/bin/chromium", "/usr/bin/chromium-browser"
  )
  hit <- candidatas[file.exists(candidatas)]
  if (length(hit) > 0) hit[1] else NULL
}
OEI_FIJO <- cfg("pei", "objetivo", default = "")
