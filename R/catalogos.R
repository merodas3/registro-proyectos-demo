# ============================================================
# R/catalogos.R
# Catálogos institucionales leídos de la carpeta catalogos/
# Para actualizar un catálogo, edite el CSV (UTF-8); no el código.
# ============================================================

leer_catalogo <- function(archivo) {
  ruta <- file.path("catalogos", archivo)
  if (!file.exists(ruta)) stop("Falta el catálogo: ", ruta)
  utils::read.csv(ruta, stringsAsFactors = FALSE, encoding = "UTF-8",
                  fileEncoding = "UTF-8", colClasses = "character")
}

# --- Facultades y carreras ---
cat_facultades <- leer_catalogo("facultades_carreras.csv")
FACULTADES <- unique(cat_facultades$facultad)
carreras_por_facultad <- lapply(split(cat_facultades$carrera,
                                      factor(cat_facultades$facultad, levels = FACULTADES)),
                                function(x) c(x, "No Aplica"))

# --- Posgrados (Dirección de Posgrados) ---
cat_posgrados <- leer_catalogo("posgrados.csv")
TIPOS_POSGRADO <- unique(cat_posgrados$tipo)
posgrados_por_tipo <- split(cat_posgrados$programa,
                            factor(cat_posgrados$tipo, levels = TIPOS_POSGRADO))
# Programas de posgrado como lista plana (para estudiantes de posgrado)
PROGRAMAS_POSGRADO <- cat_posgrados$programa

# --- Sedes ---
SEDES <- leer_catalogo("sedes.csv")$sede

# --- Departamentos de Investigación ---
cat_departamentos <- leer_catalogo("departamentos.csv")
DEPARTAMENTOS <- cat_departamentos$departamento
coordinador_de <- function(departamento) {
  x <- cat_departamentos$coordinador[cat_departamentos$departamento == departamento]
  if (length(x) == 0) "" else x[1]
}

# --- Dominios, líneas y sublíneas ---
cat_dominios <- leer_catalogo("dominios.csv")
DOMINIOS <- paste0(cat_dominios$codigo, ". ", cat_dominios$dominio)
cat_lineas <- leer_catalogo("lineas_sublineas.csv")
LINEAS <- unique(cat_lineas$linea)
sublines_por_linea <- split(cat_lineas$sublinea,
                            factor(cat_lineas$codigo_linea,
                                   levels = unique(cat_lineas$codigo_linea)))
codigo_linea <- function(linea) sub("^(LI\\.[0-9]+).*", "\\1", linea)
dominio_de_linea <- function(linea) {
  cod <- cat_lineas$dominio_principal[cat_lineas$linea == linea]
  if (length(cod) == 0) return("")
  DOMINIOS[startsWith(DOMINIOS, paste0(cod[1], "."))][1]
}

# --- CINE (Anexo I 2023, Reglamento CES) ---
cat_cine <- leer_catalogo("cine.csv")
CINE_AMPLIOS <- unique(cat_cine$campo_amplio)
cine_detallados_por_amplio <- split(cat_cine$campo_detallado,
                                    factor(cat_cine$campo_amplio, levels = CINE_AMPLIOS))
codigo_cine <- function(texto) sub("^([0-9]+).*", "\\1", texto)

# --- Grupos y laboratorios ---
GRUPOS_INVESTIGACION <- leer_catalogo("grupos_investigacion.csv")$grupo
LABORATORIOS_CIITT   <- leer_catalogo("laboratorios_ciitt.csv")$laboratorio

# --- Universidades extranjeras ---
UNIV_TOP100   <- leer_catalogo("universidades_top100_norte_global.csv")$universidad
cat_univ_conv <- leer_catalogo("universidades_convenio.csv")
UNIV_CONVENIO <- if (nrow(cat_univ_conv) > 0)
  paste0(cat_univ_conv$universidad, " – ", cat_univ_conv$pais) else character(0)

# --- Problemas por carrera (listado anterior; PENDIENTE actualización) ---
cat_problemas <- leer_catalogo("problemas_carrera.csv")
problemas_por_carrera <- split(cat_problemas$problema, cat_problemas$carrera_normalizada)
