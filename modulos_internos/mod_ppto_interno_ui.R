# ============================================================
# MÓDULO: Detalle Presupuesto Interno (UI) — sub-pestaña 4.1
# ============================================================
mod_ppto_interno_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    h3(con_ayuda("Detalle de Presupuesto Interno", "presupuesto")),
    helpText("Presupuesto financiado por la Universidad Católica de Cuenca. Complete cada rubro según la sección 8 de las bases: hasta USD 20.000 por año de ejecución y hasta USD 40.000 por proyecto. No se reconocen gastos anteriores al aval ni posteriores al cierre, salvo el pago de publicaciones del proyecto."),
    
    # ---- 1A. TALENTO HUMANO DOCENTE (VALORADO) ----
    box(
      title = "1A. Talento Humano docente (horas asignadas al proyecto)", width = 12, status = "warning",
      solidHeader = TRUE, collapsible = TRUE, collapsed = FALSE,
      helpText("Valor de las horas que los docentes de la UCACUE dedican al proyecto según su asignación horaria y su costo por hora. Lo cubre la Dirección de Talento Humano, por eso se registra como aporte VALORADO y no suma al monto solicitado a la Dirección de Investigación."),
      div(id = ns("td_container_interno"), style = "margin-bottom:10px;"),
      actionButton(ns("agregar_td_interno"), "+ Agregar docente",
                   class = "btn-primary btn-sm", icon = icon("plus")),
      hr(),
      tags$div(style = "text-align:right;font-weight:bold;",
               "SUBTOTAL TALENTO HUMANO DOCENTE (VALORADO): ",
               uiOutput(ns("subtotal_td_interno"), inline = TRUE))
    ),

    # ---- 1B. TALENTO HUMANO - CONTRATACIONES ----
    box(
      title = "1B. Talento Humano – contrataciones", width = 12, status = "danger",
      solidHeader = TRUE, collapsible = TRUE, collapsed = FALSE,
      helpText("Honorarios de técnicos de laboratorio o de campo que se requieran para las actividades del proyecto y que no estén disponibles en la institución. Máx. 40 % del monto total del proyecto. Se excluye el pago de bonificaciones o semejantes."),
      div(id = ns("th_container_interno"), style = "margin-bottom:10px;"),
      actionButton(ns("agregar_th_interno"), "+ Agregar Talento Humano",
                   class = "btn-primary btn-sm", icon = icon("plus")),
      hr(),
      tags$div(style = "text-align:right;font-weight:bold;",
               "SUBTOTAL TALENTO HUMANO – CONTRATACIONES: ",
               uiOutput(ns("subtotal_th_interno"), inline = TRUE))
    ),
    
    # ---- 2. SUBCONTRATOS Y SERVICIOS ----
    box(
      title = "2. Subcontratos y Servicios", width = 12, status = "danger",
      solidHeader = TRUE, collapsible = TRUE, collapsed = FALSE,
      helpText("Comités de ética, avales ministeriales o semejantes, exámenes y análisis profesionales, pruebas especializadas, asesoría especializada (consultorías), estudio y diseño especializado y apoyo no especializado temporal (jornaleros). Máx. 25 % del monto total del proyecto."),
      div(id = ns("ss_container_interno"), style = "margin-bottom:10px;"),
      actionButton(ns("agregar_ss_interno"), "+ Agregar Subcontrato/Servicio",
                   class = "btn-primary btn-sm", icon = icon("plus")),
      hr(),
      tags$div(style = "text-align:right;font-weight:bold;",
               "SUBTOTAL SUBCONTRATOS Y SERVICIOS: ",
               uiOutput(ns("subtotal_ss_interno"), inline = TRUE))
    ),
    
    # ---- 3. PASAJES Y SUBSISTENCIAS ----
    box(
      title = "3. Pasajes y Subsistencias", width = 12, status = "danger",
      solidHeader = TRUE, collapsible = TRUE, collapsed = FALSE,
      helpText("Viáticos y movilización de miembros del equipo que pertenezcan a la institución, para actividades del proyecto. Máx. 20 % del monto total. No se aplica a viajes a congresos, simposios u otros eventos académicos; sí a estancias de investigación si el proyecto lo requiere."),
      div(id = ns("ps_container_interno"), style = "margin-bottom:10px;"),
      actionButton(ns("agregar_ps_interno"), "+ Agregar Pasaje/Subsistencia",
                   class = "btn-primary btn-sm", icon = icon("plus")),
      hr(),
      tags$div(style = "text-align:right;font-weight:bold;",
               "SUBTOTAL PASAJES Y SUBSISTENCIAS: ",
               uiOutput(ns("subtotal_ps_interno"), inline = TRUE))
    ),
    
    # ---- 4. CAPACITACIONES ----
    box(
      title = "4. Capacitaciones", width = 12, status = "danger",
      solidHeader = TRUE, collapsible = TRUE, collapsed = FALSE,
      helpText("Capacitaciones de alto nivel, en instituciones de excelencia y con estrecha relación con el proyecto. Máx. 10 % del monto total. Solo para participantes que sean miembros de la UCACUE."),
      div(id = ns("cap_container_interno"), style = "margin-bottom:10px;"),
      actionButton(ns("agregar_cap_interno"), "+ Agregar Capacitación",
                   class = "btn-primary btn-sm", icon = icon("plus")),
      hr(),
      tags$div(style = "text-align:right;font-weight:bold;",
               "SUBTOTAL CAPACITACIONES: ",
               uiOutput(ns("subtotal_cap_interno"), inline = TRUE))
    ),
    
    # ---- 5. EQUIPOS ----
    box(
      title = "5. Equipos", width = 12, status = "danger",
      solidHeader = TRUE, collapsible = TRUE, collapsed = FALSE,
      helpText("Equipos e instrumentos necesarios para actividades fundamentales del proyecto que no formen parte de la infraestructura del CIITT u otras dependencias. Los equipos de computación requieren informe previo de la Jefatura de Tecnología Informática; también se pueden asignar equipos del inventario institucional."),
      div(id = ns("eq_container_interno"), style = "margin-bottom:10px;"),
      actionButton(ns("agregar_eq_interno"), "+ Agregar Equipo",
                   class = "btn-primary btn-sm", icon = icon("plus")),
      hr(),
      tags$div(style = "text-align:right;font-weight:bold;",
               "SUBTOTAL EQUIPOS: ",
               uiOutput(ns("subtotal_eq_interno"), inline = TRUE))
    ),
    
    # ---- 6. RECURSOS BIBLIOGRÁFICOS - SOFTWARE ----
    box(
      title = "6. Recursos Bibliográficos - Software", width = 12, status = "danger",
      solidHeader = TRUE, collapsible = TRUE, collapsed = FALSE,
      helpText("Adquisición de bibliografía, software y licencias indispensables. No debe existir repetición institucional."),
      div(id = ns("rb_container_interno"), style = "margin-bottom:10px;"),
      actionButton(ns("agregar_rb_interno"), "+ Agregar Recurso Bibliográfico/Software",
                   class = "btn-primary btn-sm", icon = icon("plus")),
      hr(),
      tags$div(style = "text-align:right;font-weight:bold;",
               "SUBTOTAL RECURSOS BIBLIOGRÁFICOS: ",
               uiOutput(ns("subtotal_rb_interno"), inline = TRUE))
    ),
    
    # ---- 7. MATERIALES Y SUMINISTROS ----
    box(
      title = "7. Materiales y Suministros", width = 12, status = "danger",
      solidHeader = TRUE, collapsible = TRUE, collapsed = FALSE,
      helpText("Reactivos, materiales y suministros para la ejecución del proyecto."),
      div(id = ns("ms_container_interno"), style = "margin-bottom:10px;"),
      actionButton(ns("agregar_ms_interno"), "+ Agregar Material/Suministro",
                   class = "btn-primary btn-sm", icon = icon("plus")),
      hr(),
      tags$div(style = "text-align:right;font-weight:bold;",
               "SUBTOTAL MATERIALES Y SUMINISTROS: ",
               uiOutput(ns("subtotal_ms_interno"), inline = TRUE))
    ),
    
    # ---- 8. PUBLICACIONES Y EVENTOS ----
    box(
      title = "8. Publicaciones", width = 12, status = "danger",
      solidHeader = TRUE, collapsible = TRUE, collapsed = FALSE,
      helpText("Pago de publicación de los artículos comprometidos en revistas Q1 o Q2, conforme al Instructivo para la producción y pago de publicaciones académicas (I-SG-003). No incluye participación en eventos académicos."),
      div(id = ns("pe_container_interno"), style = "margin-bottom:10px;"),
      actionButton(ns("agregar_pe_interno"), "+ Agregar Publicación",
                   class = "btn-primary btn-sm", icon = icon("plus")),
      hr(),
      tags$div(style = "text-align:right;font-weight:bold;",
               "SUBTOTAL PUBLICACIONES: ",
               uiOutput(ns("subtotal_pe_interno"), inline = TRUE))
    ),
    
    # ---- 9. OTRO TIPO DE GASTOS ----
    box(
      title = "9. Otro Tipo de Gastos", width = 12, status = "danger",
      solidHeader = TRUE, collapsible = TRUE, collapsed = FALSE,
      helpText("Componentes no especificados en los rubros anteriores, absolutamente necesarios y que no existan en la institución; también cubre variaciones de precios del listado aprobado. Máx. 10 % del monto anual por cada año de ejecución. No se financian gastos suntuarios, multas, intereses, deudas ni costos sin respaldo técnico."),
      div(id = ns("ot_container_interno"), style = "margin-bottom:10px;"),
      actionButton(ns("agregar_ot_interno"), "+ Agregar Otro Gasto",
                   class = "btn-primary btn-sm", icon = icon("plus")),
      hr(),
      tags$div(style = "text-align:right;font-weight:bold;",
               "SUBTOTAL OTROS GASTOS: ",
               uiOutput(ns("subtotal_ot_interno"), inline = TRUE))
    ),
    
    # ---- 10. PROPIEDAD INTELECTUAL (bases v6: rubro financiable) ----
    box(
      title = "10. Propiedad Intelectual", width = 12, status = "danger",
      solidHeader = TRUE, collapsible = TRUE, collapsed = FALSE,
      helpText("Gastos de registro y protección de los resultados del proyecto (patentes, modelos de utilidad, registro de software o derechos de autor), previo informe de la Jefatura de Gestión del Conocimiento y Propiedad Intelectual."),
      div(id = ns("pi_container_interno"), style = "margin-bottom:10px;"),
      actionButton(ns("agregar_pi_interno"), "+ Agregar gasto de propiedad intelectual",
                   class = "btn-primary btn-sm", icon = icon("plus")),
      hr(),
      tags$div(style = "text-align:right;font-weight:bold;",
               "SUBTOTAL PROPIEDAD INTELECTUAL: ",
               uiOutput(ns("subtotal_pi_interno"), inline = TRUE))
    ),

    # ---- CONTROL DE LÍMITES DE LAS BASES ----
    box(
      title = "Control de límites de las bases (secciones 7 y 8)", width = 12, status = "info",
      solidHeader = TRUE, collapsible = TRUE, collapsed = FALSE,
      uiOutput(ns("control_limites"))
    ),

    # ---- TOTAL PRESUPUESTO INTERNO ----
    box(
      title = "TOTAL PRESUPUESTO INTERNO", width = 12, status = "success", solidHeader = TRUE,
      tags$div(style = "text-align:center;font-size:22px;font-weight:bold;color:#155724;",
               uiOutput(ns("total_ppto_interno")))
    ),
    
    br(),
    fluidRow(
      column(6, actionButton(ns("guardar_ppto_interno"), "Guardar Presupuesto Interno",
                             class = "btn-info btn-margin", icon = icon("save"))),
      column(6, actionButton(ns("limpiar_ppto_interno"), "Limpiar Presupuesto Interno",
                             class = "btn-warning btn-margin", icon = icon("eraser")))
    )
  )
}