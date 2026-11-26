# ============================================================
# MÓDULO: Planificación (Server) — contenedor
# ============================================================
mod_planificacion_server <- function(id, valores) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    objetivos_meta <- mod_objetivos_meta_server("objetivos_meta", valores)
    cronograma     <- mod_cronograma_server("cronograma", valores)
    gastos         <- mod_gastos_server("gastos", valores)
    riesgos        <- mod_riesgos_server("riesgos", valores)
    indicadores    <- mod_indicadores_server("indicadores", valores)
    
    return(list(
      objetivos_meta = objetivos_meta,
      cronograma     = cronograma,
      gastos         = gastos,
      riesgos        = riesgos,
      indicadores    = indicadores
    ))
  })
}