# ============================================================
# MÓDULO: Coordinación (Server) — contenedor
# ============================================================
mod_coordinacion_server <- function(id, valores) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    ppto_interno <- mod_ppto_interno_server("ppto_interno", valores)
    ppto_externo <- mod_ppto_externo_server("ppto_externo", valores)
    
    matriz <- mod_matriz_coordinacion_server(
      "matriz_coordinacion",
      valores,
      ppto_interno_handles = ppto_interno,
      ppto_externo_handles = ppto_externo
    )
    
    return(list(
      ppto_interno = ppto_interno,
      ppto_externo = ppto_externo,
      matriz       = matriz
    ))
  })
}