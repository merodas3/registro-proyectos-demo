# global.R — Carga global de la aplicación

# --- Librerías ---
library(shiny)
library(shinydashboard)
library(shinyjs)
library(DT)
library(readr)
library(dplyr)
library(tidyverse)
library(tinytex)
library(ggplot2)
library(shinycssloaders)
library(lubridate)
library(writexl)
library(plotly)
library(openxlsx)
library(tidyr)
library(rmarkdown)
library(kableExtra)
library(knitr)
library(jsonlite)
library(zip)
library(base64enc)
library(yaml)

# --- Opciones ---

# --- Crear directorios ---
if (!dir.exists("proinv")) dir.create("proinv")
# --- DEMO: si no hay datos, se cargan los proyectos y usuarios de ejemplo ---
if (dir.exists("datos_demo") && !file.exists("proinv/usuarios.rds")) {
  file.copy(list.files("datos_demo", pattern = "\\.rds$", full.names = TRUE), "proinv", overwrite = TRUE)
}
if (!dir.exists("documentos_verificacion")) dir.create("documentos_verificacion")
if (!dir.exists("documentos_postulacion")) dir.create("documentos_postulacion")

# --- Utilidades (deben cargarse PRIMERO) ---
source("R/utilidades.R", encoding = "UTF-8")
source("R/opcionales.R", encoding = "UTF-8")   # shinybusy y chromote opcionales

# --- Datos estáticos ---
source("R/constantes.R", encoding = "UTF-8")
source("R/campos.R", encoding = "UTF-8")
source("R/listas_dinamicas.R", encoding = "UTF-8")
source("R/config.R", encoding = "UTF-8")       # config/convocatoria.yml
source("R/periodos.R", encoding = "UTF-8")     # periodo de monitoreo (cuatrimestral)
source("R/almacenamiento.R", encoding = "UTF-8")  # capa de almacenamiento aislada
source("R/autenticacion.R", encoding = "UTF-8")   # usuarios, contraseñas y roles
source("R/evaluacion.R", encoding = "UTF-8")      # puntaje de la evaluación por pares
source("R/proteccion_datos.R", encoding = "UTF-8")# titulares, seudonimización, depuración
source("R/panel.R", encoding = "UTF-8")           # panel consolidado de la Dirección
source("R/ayudas.R", encoding = "UTF-8")          # íconos ⓘ
source("R/catalogos.R", encoding = "UTF-8")    # carpeta catalogos/
source("R/datos_estructuras.R", encoding = "UTF-8")
source("R/datos_metas_ods.R", encoding = "UTF-8")

# --- Navegador para PDF (configurable en config/convocatoria.yml) ---
if (!is.null(ruta_chrome())) Sys.setenv(CHROMOTE_CHROME = ruta_chrome())

# --- Módulos internos (orden importa) ---
modulos_internos_ui <- c(
  "modulos_internos/mod_datos_generales_ui.R",
  "modulos_internos/mod_propuesta_ui.R",
  "modulos_internos/mod_objetivos_meta_ui.R",
  "modulos_internos/mod_cronograma_ui.R",
  "modulos_internos/mod_gastos_ui.R",
  "modulos_internos/mod_riesgos_ui.R",
  "modulos_internos/mod_indicadores_ui.R",
  "modulos_internos/mod_ppto_interno_ui.R",
  "modulos_internos/mod_ppto_externo_ui.R",
  "modulos_internos/mod_matriz_coordinacion_ui.R",
  "modulos_internos/mod_planificacion_ui.R",
  "modulos_internos/mod_coordinacion_ui.R",
  "modulos_internos/mod_documentos_ui.R"
)

modulos_internos_server <- c(
  "modulos_internos/mod_datos_generales_server.R",
  "modulos_internos/mod_propuesta_server.R",
  "modulos_internos/mod_objetivos_meta_server.R",
  "modulos_internos/mod_cronograma_server.R",
  "modulos_internos/mod_gastos_server.R",
  "modulos_internos/mod_riesgos_server.R",
  "modulos_internos/mod_indicadores_server.R",
  "modulos_internos/mod_ppto_interno_server.R",
  "modulos_internos/mod_ppto_externo_server.R",
  "modulos_internos/mod_matriz_coordinacion_server.R",
  "modulos_internos/mod_planificacion_server.R",
  "modulos_internos/mod_coordinacion_server.R",
  "modulos_internos/mod_documentos_server.R"
)

modulos_principales_ui <- c(
  "modulos/mod_instrucciones_ui.R",
  "modulos/mod_monitoreo_ui.R",
  "modulos/mod_proyectos_ui.R",
  "modulos/mod_registro_ui.R",
  "modulos/mod_panel_direccion_ui.R",
  "modulos/mod_usuarios_ui.R",
  "modulos/mod_proteccion_datos_ui.R"
)

modulos_principales_server <- c(
  "modulos/mod_instrucciones_server.R",
  "modulos/mod_monitoreo_server.R",
  "modulos/mod_proyectos_server.R",
  "modulos/mod_registro_server.R",
  "modulos/mod_panel_direccion_server.R",
  "modulos/mod_usuarios_server.R",
  "modulos/mod_proteccion_datos_server.R"
)

for (f in c(modulos_internos_ui, modulos_internos_server,
            modulos_principales_ui, modulos_principales_server)) {
  if (file.exists(f)) {
    source(f, encoding = "UTF-8")
  } else {
    message("⚠️  No existe: ", f)
  }
}

# --- Usuarios: crea el primero si hay variables de entorno (ver LEEME) ---
iniciar_usuarios()
