# ============================================================
# MÓDULO: Usuarios y roles (UI) — versión 4. Solo Dirección.
# ============================================================
mod_usuarios_ui <- function(id) {
  ns <- NS(id)
  fluidRow(
    box(title = con_ayuda("Crear usuario", "usuarios"), width = 4, status = "primary", solidHeader = TRUE,
        textInput(ns("nu_usuario"), "Usuario (minúsculas, sin espacios):", placeholder = "p. ej. jperez"),
        textInput(ns("nu_nombre"), "Nombre completo:"),
        textInput(ns("nu_correo"), "Correo institucional:"),
        selectInput(ns("nu_rol"), "Rol:", choices = ROLES),
        selectInput(ns("nu_facultad"), "Facultad (opcional):", choices = c("", FACULTADES)),
        helpText("Se genera una contraseña temporal que se muestra una sola vez. La persona debe cambiarla en su primer ingreso."),
        actionButton(ns("crear"), "Crear usuario", class = "btn-primary", icon = icon("user-plus"))),
    box(title = "Usuarios registrados", width = 8, status = "primary", solidHeader = TRUE,
        DTOutput(ns("tabla")),
        br(),
        actionButton(ns("restablecer"), "Restablecer contraseña", class = "btn-warning btn-margin", icon = icon("key")),
        actionButton(ns("activar"), "Activar / desactivar", class = "btn-default btn-margin", icon = icon("user-slash")),
        actionButton(ns("cambiar_rol"), "Cambiar rol", class = "btn-default btn-margin", icon = icon("user-tag")),
        helpText("Las contraseñas se guardan solo como hash (bcrypt-pbkdf con sal); nadie puede verlas. Tras 5 intentos fallidos la cuenta se bloquea 15 minutos."))
  )
}
