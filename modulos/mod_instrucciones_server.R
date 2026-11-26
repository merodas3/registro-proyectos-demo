# ============================================================
# MÓDULO: Instrucciones (Server)
# ============================================================
mod_instrucciones_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    # Este módulo no necesita lógica: solo muestra la UI estática.
    # Se deja vacío intencionalmente.
  })
}