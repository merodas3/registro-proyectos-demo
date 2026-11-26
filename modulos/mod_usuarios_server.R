# ============================================================
# MÓDULO: Usuarios y roles (Server) — versión 4. Solo Dirección.
# ============================================================
mod_usuarios_server <- function(id, usuario) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    if (!tiene_permiso(usuario, "usuarios")) return(invisible(NULL))
    refrescar <- reactiveVal(0)
    lista <- reactive({ refrescar(); u <- leer_usuarios(); u$Hash <- NULL; u })

    output$tabla <- renderDT({
      u <- lista(); req(nrow(u) > 0)
      d <- data.frame(Usuario = u$Usuario, Nombre = u$Nombre, Correo = u$Correo,
                      Rol = nombre_rol(u$Rol), Activo = ifelse(isTRUE_v(as.logical(u$Activo)), "Sí", "No"),
                      `Último acceso` = u$UltimoAcceso, `Aviso aceptado` = u$AvisoAceptado,
                      check.names = FALSE, stringsAsFactors = FALSE)
      datatable(d, selection = "single", rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE))
    })
    sel <- function() { i <- input$tabla_rows_selected; if (length(i) == 0) NULL else lista()[i, , drop = FALSE] }
    mostrar_clave <- function(titulo, us, clave) showModal(modalDialog(title = titulo,
      tags$p("Entregue estos datos a la persona por un canal seguro. La contraseña no se volverá a mostrar."),
      tags$p(tags$strong("Usuario: "), tags$code(us)),
      tags$p(tags$strong("Contraseña temporal: "), tags$code(clave)),
      easyClose = FALSE, footer = modalButton("Listo")))

    observeEvent(input$crear, {
      r <- tryCatch(crear_usuario(input$nu_usuario, trimws(input$nu_nombre), trimws(input$nu_correo),
                                  input$nu_rol, facultad = input$nu_facultad),
                    error = function(e) e)
      if (inherits(r, "error")) { showNotification(conditionMessage(r), type = "error", duration = 8); return() }
      registrar_bitacora("crear_usuario", paste(normalizar_usuario(input$nu_usuario), input$nu_rol))
      refrescar(refrescar() + 1)
      mostrar_clave("Usuario creado", normalizar_usuario(input$nu_usuario), r)
      for (x in c("nu_usuario", "nu_nombre", "nu_correo")) updateTextInput(session, x, value = "")
    })
    # En la demo, los usuarios de ejemplo (*.demo) no se modifican, para que sigan sirviendo a todos
    es_usuario_demo <- function(u) {
      if (isTRUE(cfg("convocatoria", "demo")) && grepl("\\.demo$", u$Usuario)) {
        showNotification("En la demo no se modifican los usuarios de ejemplo.", type = "warning"); return(TRUE) }
      FALSE
    }
    observeEvent(input$restablecer, {
      u <- sel(); if (is.null(u)) { showNotification("Seleccione un usuario.", type = "warning"); return() }
      if (es_usuario_demo(u)) return()
      clave <- contrasena_temporal()
      cambiar_contrasena(u$Usuario, clave, obligar_cambio = TRUE)
      registrar_bitacora("restablecer_clave", u$Usuario)
      mostrar_clave("Contraseña restablecida", u$Usuario, clave)
    })
    observeEvent(input$activar, {
      u <- sel(); if (is.null(u)) { showNotification("Seleccione un usuario.", type = "warning"); return() }
      if (es_usuario_demo(u)) return()
      if (identical(u$Usuario, usuario$Usuario)) { showNotification("No puede desactivar su propia cuenta.", type = "warning"); return() }
      nuevo <- !isTRUE(as.logical(u$Activo))
      actualizar_usuario(u$Usuario, Activo = nuevo)
      registrar_bitacora(if (nuevo) "activar_usuario" else "desactivar_usuario", u$Usuario)
      refrescar(refrescar() + 1)
    })
    observeEvent(input$cambiar_rol, {
      u <- sel(); if (is.null(u)) { showNotification("Seleccione un usuario.", type = "warning"); return() }
      if (es_usuario_demo(u)) return()
      showModal(modalDialog(title = paste("Cambiar rol de", u$Usuario),
        selectInput(ns("rol_nuevo"), "Rol:", choices = ROLES, selected = u$Rol),
        footer = tagList(actionButton(ns("ok_rol"), "Guardar", class = "btn-primary"), modalButton("Cancelar"))))
    })
    observeEvent(input$ok_rol, {
      u <- sel(); req(u)
      if (identical(u$Usuario, usuario$Usuario) && input$rol_nuevo != "direccion") {
        showNotification("No puede quitarse a sí mismo el rol de Dirección.", type = "warning"); removeModal(); return() }
      actualizar_usuario(u$Usuario, Rol = input$rol_nuevo)
      registrar_bitacora("cambiar_rol", paste(u$Usuario, input$rol_nuevo))
      removeModal(); refrescar(refrescar() + 1)
    })
  })
}
