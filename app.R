# app.R — UI y Server principales (versión 4: acceso con usuario y contraseña)

source("global.R")

es_demo <- isTRUE(cfg("convocatoria", "demo"))
texto_aviso <- function() {
  ruta <- cfg("proteccion_datos", "aviso_archivo", default = "config/aviso_privacidad.md")
  if (!file.exists(ruta)) return("Aviso de privacidad pendiente.")
  paste(readLines(ruta, encoding = "UTF-8", warn = FALSE), collapse = "\n")
}

CSS_APP <- "
.btn-margin { margin-right: 5px; margin-bottom: 5px; }
.severidad-box { width: 60px; height: 35px; line-height: 35px; text-align: center;
  font-weight: bold; border-radius: 5px; margin: 0 auto; }
.edit-mode { background-color: #fff3cd !important; border-left: 5px solid #ffc107 !important; }
.capa-login { position: fixed; inset: 0; z-index: 3000; background: #ecf0f5; overflow-y: auto;
  display: flex; align-items: flex-start; justify-content: center; padding: 40px 16px; }
.tarjeta-login { background: #fff; width: 100%; max-width: 460px; border-radius: 8px;
  box-shadow: 0 6px 24px rgba(0,0,0,.12); padding: 28px 28px 20px; border-top: 5px solid #8b0000; }
.tarjeta-login h3 { margin-top: 0; }
.aviso-corto { font-size: 12.5px; color: #444; background: #f7f7f9; border-radius: 6px;
  padding: 10px 12px; margin-top: 14px; }
.modal { z-index: 3100 !important; } .modal-backdrop { z-index: 3050 !important; }
.usuario-cabecera { color: #fff; padding: 15px 12px; display: inline-block; }
"

# ============================================================
# UI
# ============================================================
ui <- dashboardPage(
  skin = "black",
  dashboardHeader(
    title = if (es_demo) "Registro de Proyectos de Investigación (DEMO)" else "Registro de Proyectos de Investigación",
    titleWidth = 520,
    tags$li(class = "dropdown", uiOutput("usuario_cabecera", inline = TRUE))
  ),
  dashboardSidebar(sidebarMenuOutput("menu")),
  dashboardBody(
    useShinyjs(),
    tags$head(
      tags$style(HTML(CSS_APP)), tags$style(HTML(CSS_AYUDAS)),
      tags$script(HTML("$(document).on('keyup', '#login_clave', function(e){ if (e.which === 13) $('#login_btn').click(); });"))
    ),

    # ---- Pantalla de ingreso: cubre la aplicación hasta autenticarse ----
    tags$div(
      id = "capa_login", class = "capa-login",
      tags$div(
        class = "tarjeta-login",
        tags$h3(icon("lock"), " Ingreso"),
        tags$p(class = "text-muted", CONVOCATORIA_VIGENTE),
        if (es_demo) tags$div(class = "alert alert-warning", style = "padding:8px;",
                              tags$b("Demo: "), "use los usuarios de ejemplo del archivo LEEME_DEMO.md."),
        textInput("login_usuario", "Usuario:", width = "100%"),
        passwordInput("login_clave", "Contraseña:", width = "100%"),
        actionButton("login_btn", "Ingresar", class = "btn-primary btn-block", icon = icon("sign-in-alt")),
        uiOutput("login_mensaje"),
        tags$div(class = "aviso-corto",
                 icon("user-shield"), tags$b(" Aviso de privacidad. "),
                 "La Universidad Católica de Cuenca trata los datos personales que registre (identificación, contacto e información académica del equipo y de los contactos de empresas aliadas) para gestionar la convocatoria y cumplir sus obligaciones de reporte. Todos son datos ordinarios. ",
                 actionLink("ver_aviso_login", "Leer el aviso completo"))
      )
    ),

    if (es_demo) tags$div(
      class = "alert alert-warning", style = "margin-bottom: 10px;",
      tags$b("Versión de demostración. "),
      "Los proyectos y usuarios son ficticios. Lo que registre aquí puede ser visto por otras personas que usen la demo ",
      "y se borra cuando el servidor se reinicia. No ingrese datos reales ni personales. ",
      "El plazo de postulación no se aplica."
    ),
    tabItems(
      tabItem(tabName = "panel", mod_panel_direccion_ui("panel")),
      tabItem(tabName = "registro", mod_registro_ui("registro")),
      tabItem(tabName = "ver", mod_proyectos_ui("proyectos")),
      tabItem(tabName = "monitoreo", mod_monitoreo_ui("monitoreo")),
      tabItem(tabName = "usuarios", mod_usuarios_ui("usuarios")),
      tabItem(tabName = "proteccion", mod_proteccion_datos_ui("proteccion")),
      tabItem(tabName = "instrucciones", mod_instrucciones_ui("instrucciones")),
      tabItem(tabName = "privacidad", fluidRow(box(width = 12, status = "primary",
                                                   uiOutput("aviso_completo"))))
    )
  )
)

# ============================================================
# SERVER
# ============================================================
server <- function(input, output, session) {

  usuario_rv <- reactiveVal(NULL)   # usuario autenticado (sin hash)
  pendiente  <- reactiveVal(NULL)   # autenticado, falta cambiar clave o aceptar aviso
  iniciado   <- FALSE

  output$aviso_completo <- renderUI(shiny::markdown(texto_aviso()))
  observeEvent(input$ver_aviso_login, showModal(modalDialog(
    shiny::markdown(texto_aviso()), size = "l", easyClose = TRUE, footer = modalButton("Cerrar"))))

  # ─── Valores de la sesión (se llenan al ingresar) ───
  valores <- reactiveValues(
    proyectos = data.frame(), cronograma = data.frame(), gastos = data.frame(),
    riesgos = data.frame(), seguimiento = data.frame(), medios_verificacion = data.frame(),
    indicadores = data.frame(), ppto_interno = data.frame(), outputs_proyecto = data.frame(),
    modo_edicion_proyecto = FALSE, proyecto_editando_id = NULL,
    modo_edicion_gasto = FALSE, gasto_editando_id = NULL,
    modo_edicion_indicador = FALSE, indicador_editando_id = NULL,
    modo_edicion_riesgo = FALSE, riesgo_editando_id = NULL,
    modo_edicion_verificacion = FALSE, verificacion_editando_id = NULL,
    proyecto_global = "", proyecto_activo = NULL, solicitud_cargar = NULL,
    inst_ids = c(), inst_counter = 0
  )
  ruta_pdf_generado <- reactiveVal(NULL)

  # ─── Ingreso ───
  observeEvent(input$login_btn, {
    r <- autenticar(input$login_usuario, input$login_clave)
    updateTextInput(session, "login_clave", value = "")
    if (!isTRUE(r$ok)) {
      output$login_mensaje <- renderUI(tags$p(class = "text-danger", style = "margin-top:10px;", r$mensaje))
      return()
    }
    output$login_mensaje <- renderUI(NULL)
    registrar_bitacora("ingreso", "", usuario = r$usuario$Usuario)
    pendiente(r$usuario)
    siguiente_paso()
  })

  siguiente_paso <- function() {
    u <- pendiente()
    if (is.null(u)) return()
    demo_user <- es_demo && grepl("\\.demo$", u$Usuario)
    if (isTRUE(as.logical(u$CambiarClave)) && !demo_user) {
      showModal(modalDialog(
        title = "Cambie su contraseña", easyClose = FALSE,
        tags$p("Es su primer ingreso o su contraseña fue restablecida. Elija una contraseña personal de al menos 10 caracteres, con letras y números."),
        passwordInput("clave_nueva", "Nueva contraseña:", width = "100%"),
        passwordInput("clave_nueva2", "Repita la contraseña:", width = "100%"),
        uiOutput("clave_mensaje"),
        footer = actionButton("guardar_clave", "Guardar", class = "btn-primary")))
      return()
    }
    if (is.null(u$AvisoAceptado) || is.na(u$AvisoAceptado) || !nzchar(u$AvisoAceptado)) {
      showModal(modalDialog(
        title = "Aviso de privacidad", size = "l", easyClose = FALSE,
        shiny::markdown(texto_aviso()),
        footer = tagList(actionButton("aceptar_aviso", "He leído el aviso y acepto", class = "btn-primary"),
                         actionButton("rechazar_aviso", "Salir", class = "btn-default"))))
      return()
    }
    removeModal()
    iniciar_sesion(u)
  }

  observeEvent(input$guardar_clave, {
    u <- pendiente(); req(u)
    p <- problemas_contrasena(input$clave_nueva %||% "", u$Usuario)
    if (!identical(input$clave_nueva, input$clave_nueva2)) p <- c(p, "Las contraseñas no coinciden.")
    if (verificar_contrasena(input$clave_nueva %||% "", leer_usuarios()$Hash[leer_usuarios()$Usuario == u$Usuario]))
      p <- c(p, "Debe ser distinta de la contraseña temporal.")
    if (length(p)) { output$clave_mensaje <- renderUI(tags$ul(class = "text-danger", lapply(p, tags$li))); return() }
    cambiar_contrasena(u$Usuario, input$clave_nueva, obligar_cambio = FALSE)
    registrar_bitacora("cambio_clave", "", usuario = u$Usuario)
    u$CambiarClave <- FALSE
    pendiente(u)
    siguiente_paso()
  })
  observeEvent(input$aceptar_aviso, {
    u <- pendiente(); req(u)
    ahora <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    actualizar_usuario(u$Usuario, AvisoAceptado = ahora)
    registrar_bitacora("aceptar_aviso", "", usuario = u$Usuario)
    u$AvisoAceptado <- ahora
    pendiente(u)
    siguiente_paso()
  })
  observeEvent(input$rechazar_aviso, session$reload())
  observeEvent(input$salir, {
    u <- usuario_rv(); if (!is.null(u)) registrar_bitacora("salida", "", usuario = u$Usuario)
    session$reload()
  })

  # ─── Arranque de la sesión autenticada ───
  iniciar_sesion <- function(u) {
    if (iniciado) return()
    iniciado <<- TRUE
    pendiente(NULL)
    usuario_rv(u)

    # Qué proyectos ve el usuario
    visibles <- switch(u$Rol,
      direccion = NULL,                                         # todos
      postulante = {
        p <- almacen_leer("proyectos")
        if (nrow(p) && "Usuario" %in% names(p)) as.character(p$Codigo[!is.na(p$Usuario) & p$Usuario == u$Usuario])
        else character(0)
      },
      character(0))                                             # Protección de Datos: ninguno en la vista de trabajo
    for (t in TABLAS_PROYECTO) valores[[t]] <- cargar_tabla_sesion(t, u, visibles)

    shinyjs::hide("capa_login")

    if (tiene_permiso(u, "registrar")) {
      mod_registro_server("registro", valores, usuario = u)
      mod_proyectos_server("proyectos", valores, usuario = u, ruta_pdf_generado = ruta_pdf_generado)
      mod_monitoreo_server("monitoreo", valores)
    }
    if (tiene_permiso(u, "panel"))            mod_panel_direccion_server("panel", valores, u)
    if (tiene_permiso(u, "usuarios"))         mod_usuarios_server("usuarios", u)
    if (tiene_permiso(u, "proteccion_datos")) mod_proteccion_datos_server("proteccion", valores, u)
    mod_instrucciones_server("instrucciones")

    # Guardado automático (solo lo que cambió en la sesión; ver R/almacenamiento.R)
    if (tiene_permiso(u, "registrar")) observe({
      for (t in TABLAS_PROYECTO) guardar_tabla(t, valores[[t]])
    })

    inicio <- if (tiene_permiso(u, "panel")) "panel" else if (tiene_permiso(u, "registrar")) "registro" else "proteccion"
    updateTabItems(session, "sidebarMenu", inicio)
  }

  # ─── Menú según el rol ───
  output$menu <- renderMenu({
    u <- usuario_rv()
    if (is.null(u)) return(sidebarMenu(id = "sidebarMenu"))
    inicio <- if (tiene_permiso(u, "panel")) "panel" else if (tiene_permiso(u, "registrar")) "registro" else "proteccion"
    it <- function(txt, tab, ic) menuItem(txt, tabName = tab, icon = icon(ic), selected = identical(tab, inicio))
    sidebarMenu(
      id = "sidebarMenu",
      if (tiene_permiso(u, "panel")) it("Panel de la Dirección", "panel", "chart-line"),
      if (tiene_permiso(u, "registrar")) it("Registrar Proyecto", "registro", "edit"),
      if (tiene_permiso(u, "registrar")) it(if (identical(u$Rol, "postulante")) "Mis Proyectos" else "Gestionar Proyectos", "ver", "table"),
      if (tiene_permiso(u, "registrar")) it("Monitoreo", "monitoreo", "calendar-check"),
      if (tiene_permiso(u, "usuarios")) it("Usuarios", "usuarios", "users"),
      if (tiene_permiso(u, "proteccion_datos")) it("Protección de datos", "proteccion", "user-shield"),
      it("Instrucciones", "instrucciones", "info-circle"),
      it("Aviso de privacidad", "privacidad", "file-contract")
    )
  })

  output$usuario_cabecera <- renderUI({
    u <- usuario_rv(); if (is.null(u)) return(NULL)
    tags$span(class = "usuario-cabecera", icon("user"), " ", u$Nombre, " · ", nombre_rol(u$Rol), " ",
              actionLink("salir", "Salir", icon = icon("sign-out-alt"), style = "color:#fff; margin-left:8px;"))
  })

  session$onSessionEnded(function() {
    ruta <- isolate(ruta_pdf_generado())
    if (!is.null(ruta) && length(ruta) > 0 && file.exists(ruta)) try(file.remove(ruta), silent = TRUE)
  })
}

shinyApp(ui = ui, server = server)
