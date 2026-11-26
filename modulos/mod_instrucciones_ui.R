# ============================================================
# modulos/mod_instrucciones_ui.R
# Módulo: Instrucciones (solo UI)
# ============================================================
mod_instrucciones_ui <- function(id) {
  ns <- NS(id)
  fluidRow(
    box(
      title = "Instrucciones de Uso",
      width = 12,
      status = "danger",
      solidHeader = TRUE,
      h4("Registro y Monitoreo de Proyectos:"),
      tags$ul(
        tags$li(strong("Registrar Proyecto:"), " Complete el formulario y presione 'Guardar Proyecto'. ",
                "Puede guardar aunque falten datos: el sistema le muestra la lista de lo pendiente. ",
                "El proyecto recibe un código provisional (PROY-P0001) y el definitivo (PROY-0001) cuando se aprueba."),
        tags$li(strong("Editar un proyecto:"), " Elíjalo en 'Proyecto Activo', haga los cambios y presione 'Guardar Proyecto'."),
        tags$li(strong("Documentos:"), " En la pestaña 5 cargue los anexos de la postulación (después de guardar el proyecto)."),
        tags$li(strong("Cronograma y Presupuesto:"), " Registre la gestión hasta llegar al 100% en la sumatoria de pesos, y establezca el presupuesto total planificado por actividad."),
        tags$li(strong("Riesgos:"), " Registre los riesgos acorde a los factores externos o internos que puedan presentarse"),
        tags$li(strong("Monitoreo (solo proyectos aprobados):"),
                tags$ul(
                  tags$li("Cargue las actividades, seleccionando el proyecto, mes y año"),
                  tags$li("Seleccione la Actividad que va a monitorear"),
                  tags$li("Registre el porcentaje Ejecutado")
                )),
        tags$li(strong("Medios de Verificación:"), "Cargue los medios de verificación acorde a la actividad seleccionada")
      ),
      h4(paste0("Reglas de la ", cfg("convocatoria", "nombre", default = "convocatoria"), " (bases v6) que la herramienta controla:")),
      tags$ul(
        tags$li(strong("Categorías:"), " A (alianza público/privada, contraparte ≥ 50 %), B (universidad entre las 500 primeras del mundo o las 50 primeras de América Latina en QS, THE o ARWU; sin contraparte) y C (reto empresarial, solo I+D+i, contraparte ≥ 50 % y Anexo 5)."),
        tags$li(strong("Financiamiento:"), " hasta USD 20.000 por año de ejecución y USD 40.000 por proyecto. Los fondos externos son una fuente, no un rubro."),
        tags$li(strong("Rubros con límite:"), " talento humano 40 %, subcontratos y servicios 25 %, pasajes y subsistencias 20 %, capacitaciones 10 % y otros gastos 10 % del monto anual. Publicaciones (Q1/Q2) y Propiedad intelectual son rubros financiables."),
        tags$li(strong("Duración:"), " hasta 24 meses; hitos en los meses 12, 15 y 24."),
        tags$li(strong("Equipo:"), " director, hasta 4 docentes colaboradores de la UCACUE, al menos 2 ayudantes de investigación y 1 tesista."),
        tags$li(strong("Productos:"), " al menos 2 artículos Q1/Q2 con 2 revistas objetivo cada uno, carta de aceptación al cierre y al menos un resultado transferible."),
        tags$li(strong("Ética:"), " si el proyecto requiere CEISH, se puede postular con la solicitud en trámite; la aprobación se presenta en 3 meses."),
        tags$li(strong("Plazo:"), " del 30 de noviembre de 2026 al 4 de enero de 2027, 23h59. No se aceptan continuaciones de proyectos anteriores.")
      ),
      h4("Gestionar Proyectos:"),
      tags$p("El proyecto se podrá Editar y Descargar en esta pestaña."),
      h4("Formato PDF/CSV/EXCEL:"),
      tags$p("El PDF generará un reporte formal con toda la información del proyecto seleccionado. También se podrán generar bases de datos en CSV o Excel."),
      h4("Seguimiento:"),
      tags$p("Use la pestaña 'Alertas y Vencimientos' para verificar las actividades próximas a realizar, o las que se encuentran retrasadas."),
      tags$p("Los indicadores de semáforo muestran el estado de cumplimiento.")
    )
  )
}