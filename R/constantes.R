# ============================================================
# R/constantes.R
# Constantes globales de la aplicación
# ============================================================

# Rubros de gasto (bases v6, sección 8). Los mismos 10 en presupuesto interno,
# presupuesto externo y registro de gastos. Los "Fondos externos" son una FUENTE
# de financiamiento (pestaña Presupuesto Externo), no un rubro.
TIPOS_APORTE <- c(
  "Talento Humano - Contrataciones",
  "Subcontratos y Servicios",
  "Pasajes y Subsistencias",
  "Capacitaciones",
  "Equipos",
  "Recursos Bibliográficos - Software",
  "Materiales y Suministros",
  "Publicaciones",
  "Otro Tipo de Gastos",
  "Propiedad Intelectual"
)

# Nombres de rubros usados en versiones anteriores -> nombre vigente
RUBROS_ANTERIORES <- c(
  "Publicaciones y Participación en Eventos Académicos" = "Publicaciones",
  "Publicaciones y Eventos" = "Publicaciones"
)
normalizar_rubro <- function(x) {
  x <- as.character(x)
  i <- !is.na(x) & x %in% names(RUBROS_ANTERIORES)
  x[i] <- unname(RUBROS_ANTERIORES[x[i]])
  x
}

# Meses en minúsculas (usado en inputs dinámicos)
meses <- c("ene","feb","mar","abr","may","jun","jul","ago","sep","oct","nov","dic")

# Columnas esperadas de los data.frames del cronograma
columnas_cronograma <- c(
  "ID", "DescripcionProyecto", "OutputID", "NumeroOutput", "Output",
  "NumeroActividad", "ActividadesOutput", "PesoActividad", "Requisitos",
  "Responsables", "FechaInicio", "FechaFin",
  "Ene_Gestion","Feb_Gestion","Mar_Gestion","Abr_Gestion","May_Gestion","Jun_Gestion",
  "Jul_Gestion","Ago_Gestion","Sep_Gestion","Oct_Gestion","Nov_Gestion","Dic_Gestion",
  "Total_Gestion", "OrigenFondos", "PartidaPresupuestaria",
  "Total_Presupuesto", "FechaRegistro"
)

# Columnas esperadas de los gastos
columnas_gastos <- c(
  "ID", "Proyecto", "ActividadCronogramaID", "NumeroActividad",
  "DescripcionGasto", "PresupuestoPlanificado", "Fecha",
  "PartidaPresupuestaria", "TiposGasto", "FechaRegistro"
)

# Columnas esperadas de los outputs del proyecto
columnas_outputs <- c(
  "ID", "Proyecto", "NumeroOE", "Outcome",
  "NumeroOutput", "Output", "MV_Output", "FechaRegistro"
)

# Las categorías, líneas, sublíneas y el objetivo del PEI ya no se definen aquí:
#   - categorías y textos de la convocatoria: config/convocatoria.yml (R/config.R)
#   - catálogos institucionales: carpeta catalogos/ (R/catalogos.R)
OEI_FIJO <- NULL  # se asigna en R/config.R desde config/convocatoria.yml

# Provincias del Ecuador (para la localización del proyecto)
PROVINCIAS_ECUADOR <- c("Azuay", "Bolívar", "Cañar", "Carchi", "Chimborazo", "Cotopaxi", "El Oro",
  "Esmeraldas", "Galápagos", "Guayas", "Imbabura", "Loja", "Los Ríos", "Manabí", "Morona Santiago",
  "Napo", "Orellana", "Pastaza", "Pichincha", "Santa Elena", "Santo Domingo de los Tsáchilas",
  "Sucumbíos", "Tungurahua", "Zamora Chinchipe")
