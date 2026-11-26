# ============================================================
# MÓDULO: Datos Generales (UI)
# Sub-pestañas:
#   1.1 Información General
#   1.2 Equipo del Proyecto
#   1.3 Articulaciones
#   1.4 Características
#   1.5 Internacionalización y redes
#   1.6 Empresa participante (obligatoria en la Categoría C, retos empresariales)
#
# Todas las listas se leen de catalogos/ y config/convocatoria.yml.
# ============================================================

etiqueta_pendiente <- function(x, texto = "PENDIENTE DE BASES") {
  if (is.null(x)) tags$span(class = "label label-warning", texto) else NULL
}

sel_vacio <- function(x, texto = "Seleccione...") c(setNames("", texto), x)

mod_datos_generales_ui <- function(id) {
  ns <- NS(id)
  monto_max <- cfg("financiamiento", "monto_maximo_usd")
  dur_max   <- cfg("duracion", "maxima_meses")
  f_ini     <- as.Date(cfg("duracion", "fecha_inicio_sugerida", default = as.character(Sys.Date())))

  tabsetPanel(
    id = ns("pestanas_registro"),

    # ============================================
    # 1.1 INFORMACIÓN GENERAL
    # ============================================
    tabPanel(
      "Información General del Proyecto",
      icon = icon("info-circle"),
      br(),
      h3(con_ayuda("Información General del Proyecto", "titulo")),
      fluidRow(
        column(9, selectInput(ns("convocatoria"), "Convocatoria:",
                              choices = c(CONVOCATORIA_VIGENTE, CONVOCATORIAS_ANTERIORES),
                              selected = CONVOCATORIA_VIGENTE, width = "100%")),
        column(3, br(), etiqueta_pendiente(cfg("convocatoria", "nombre"),
                                           "Nombre oficial pendiente de bases"))
      ),
      fluidRow(
        column(12, textInput(ns("titulo"), "Título del proyecto:*",
                             placeholder = "Ingrese el título del proyecto", width = "100%"))
      ),
      fluidRow(
        column(4, textInput(ns("tipo"), "Tipo de proyecto de investigación:",
                            value = cfg("convocatoria", "tipo_proyecto", default = ""))),
        column(4, selectInput(ns("categoria"), con_ayuda("Categoría del proyecto (bases, sección 3):*", "categoria"),
                              choices = if (length(CATEGORIAS)) sel_vacio(CATEGORIAS) else opciones_o_pendiente(CATEGORIAS),
                              width = "100%")),
        column(4, selectInput(ns("modalidad"), "Tipo de proyecto (I+D, I+D+i, I+V):*",
                              choices = if (length(MODALIDADES)) sel_vacio(MODALIDADES) else opciones_o_pendiente(MODALIDADES),
                              width = "100%"))
      ),
      uiOutput(ns("aviso_categoria")),

      h3("Información Institucional"),
      fluidRow(
        column(6, selectInput(ns("departamento"), "Departamento de Investigación al que se adscribe:*",
                              choices = sel_vacio(DEPARTAMENTOS), width = "100%")),
        column(6, textInput(ns("responsable"), "Coordinador del Departamento de Investigación:*",
                            placeholder = "Se completa al elegir el departamento", width = "100%"))
      ),
      fluidRow(
        column(4, selectInput(ns("sede_proyecto"), "Matriz, sede o extensión a la que se ancla el proyecto:*",
                              choices = sel_vacio(SEDES), width = "100%")),
        column(4, selectInput(ns("area"), "Facultad o unidad a la que se ancla el proyecto:*",
                              choices = sel_vacio(FACULTADES), width = "100%")),
        column(4, selectInput(ns("carreras"), "Carrera a la que se ancla el proyecto:*",
                              choices = sel_vacio(character(0), "Seleccione una facultad primero"),
                              width = "100%"))
      ),
      fluidRow(
        column(4, radioButtons(ns("posgrado_ancla"), "¿El proyecto se ancla a un programa de posgrado?",
                               choices = c("SI", "NO"), selected = "NO", inline = TRUE)),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'SI'", ns("posgrado_ancla")),
          column(4, selectInput(ns("posgrado_tipo"), "Tipo de posgrado:",
                                choices = sel_vacio(TIPOS_POSGRADO), width = "100%")),
          column(4, selectInput(ns("posgrado_programa"), "Programa de posgrado:",
                                choices = sel_vacio(character(0), "Seleccione el tipo primero"),
                                width = "100%"))
        )
      ),
      fluidRow(
        column(12,
               textAreaInput(ns("problema"), "Problema de la carrera o del entorno al que responde el proyecto:*",
                             placeholder = "Describa el problema. Justifíquelo en la Matriz institucional de dominios, líneas y problemas.",
                             rows = 3, width = "100%"),
               selectInput(ns("problema_sugerido"),
                           "Problemas declarados en el listado anterior de la carrera (referencial; al elegir uno se copia arriba):",
                           choices = c("—" = ""), width = "100%"),
               helpText("El listado actualizado de problemas por carrera está pendiente (Dirección de Investigación / Analítica de Datos)."))
      ),

      h3("Línea de Investigación"),
      fluidRow(
        column(6, selectInput(ns("linea_investigacion"), "Línea de investigación:*",
                              choices = sel_vacio(LINEAS), width = "100%")),
        column(6, selectInput(ns("dominios"), "Dominio académico (se propone según la línea):",
                              choices = sel_vacio(DOMINIOS), width = "100%"))
      ),
      fluidRow(
        column(6, selectInput(ns("sublinea_principal"), "Sublínea de investigación:*",
                              choices = sel_vacio(character(0), "Seleccione una línea primero"),
                              width = "100%")),
        column(6, selectInput(ns("sublinea_secundaria"), "Sublínea secundaria (si no aplica, elija NO APLICA):",
                              choices = sel_vacio(character(0), "Seleccione una línea primero"),
                              width = "100%"))
      ),

      h3("Grupo y laboratorio"),
      fluidRow(
        column(4, radioButtons(ns("grupo_ancla"), "¿El proyecto está anclado a un grupo de investigación de la UCACUE?",
                               choices = c("SI", "NO"), selected = "NO", inline = TRUE)),
        column(8, conditionalPanel(
          condition = sprintf("input['%s'] == 'SI'", ns("grupo_ancla")),
          selectInput(ns("sponsor"), "Grupo de investigación:",
                      choices = sel_vacio(GRUPOS_INVESTIGACION), width = "100%")))
      ),
      fluidRow(
        column(4, radioButtons(ns("laboratorio_ancla"), "¿El proyecto está vinculado a un laboratorio del CIITT?",
                               choices = c("SI", "NO"), selected = "NO", inline = TRUE)),
        column(8, conditionalPanel(
          condition = sprintf("input['%s'] == 'SI'", ns("laboratorio_ancla")),
          selectInput(ns("laboratorio"), "Laboratorio del CIITT:",
                      choices = sel_vacio(LABORATORIOS_CIITT), width = "100%")))
      ),

      h3("Alcance y localización del proyecto"),
      helpText("Elija primero el alcance territorial; los datos de ubicación que se piden dependen de él."),
      radioButtons(ns("alcance_territorial"), "Alcance territorial:*",
                   choices = c("INSTITUCIONAL", "PARROQUIAL", "CANTONAL", "PROVINCIAL",
                               "NACIONAL", "INTERNACIONAL"),
                   selected = "INSTITUCIONAL", inline = TRUE),
      fluidRow(
        conditionalPanel(
          condition = sprintf("['PARROQUIAL','CANTONAL','PROVINCIAL'].includes(input['%s'])", ns("alcance_territorial")),
          column(4, selectInput(ns("provincia"), "Provincia:*", choices = sel_vacio(PROVINCIAS_ECUADOR), width = "100%"))),
        conditionalPanel(
          condition = sprintf("['PARROQUIAL','CANTONAL'].includes(input['%s'])", ns("alcance_territorial")),
          column(4, textInput(ns("canton"), "Cantón:*", width = "100%")),
          column(4, selectInput(ns("sector"), "Sector:", choices = c("Urbano", "Rural", "Periurbano", "Urbano y rural"),
                                width = "100%"))),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'PARROQUIAL'", ns("alcance_territorial")),
          column(4, textInput(ns("parroquia"), "Parroquia:*", placeholder = "Nombre de la parroquia", width = "100%"))),
        conditionalPanel(
          condition = sprintf("['INSTITUCIONAL','PARROQUIAL'].includes(input['%s'])", ns("alcance_territorial")),
          column(8, textInput(ns("ubicacion"), "Lugar específico:",
                              placeholder = "Sede, campus, comunidad, institución o barrio donde se ejecuta", width = "100%"))),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'NACIONAL'", ns("alcance_territorial")),
          column(12, helpText("Alcance nacional: no se requiere especificar provincia, cantón ni sector."))),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'INTERNACIONAL'", ns("alcance_territorial")),
          column(8, textInput(ns("paises"), "País o países:*", placeholder = "Ej.: Ecuador, Perú, España", width = "100%")))
      ),

      h3(con_ayuda("Duración del Proyecto", "duracion")),
      fluidRow(
        column(3, selectInput(ns("nuevo"), "Determinación:", choices = c("Nuevo", "Continuación"))),
        column(3, dateInput(ns("fecha_inicio"), "Fecha de inicio planificada:*",
                            value = f_ini, format = "dd/mm/yyyy", language = "es")),
        column(3, dateInput(ns("fecha_fin"), "Fecha de fin planificada:*",
                            value = if (is.null(dur_max)) f_ini + 364 else seq(f_ini, by = paste(dur_max, "months"), length.out = 2)[2] - 1,
                            format = "dd/mm/yyyy", language = "es")),
        column(3, numericInput(ns("duracion_meses"), "Duración en meses (se calcula):", value = 12, min = 1))
      ),
      conditionalPanel(
        condition = sprintf("input['%s'] == 'Continuación'", ns("nuevo")),
        wellPanel(
          tags$strong("Proyecto o trabajo previo del que se desprende"),
          fluidRow(
            column(4, selectInput(ns("antecedente_tipo"), "Tipo de antecedente:*",
                                  choices = c("Seleccione..." = "", "Proyecto de investigación científica",
                                              "Proyecto de investigación formativa", "Trabajo de titulación o tesis",
                                              "Proyecto de vinculación", "Otro"), width = "100%")),
            column(5, textInput(ns("antecedente_nombre"), "Nombre o código del proyecto previo:*", width = "100%")),
            column(3, numericInput(ns("antecedente_anio"), "Año de finalización:", value = NA, min = 2000, max = 2100))
          ),
          textAreaInput(ns("antecedente_resultados"), "Resultados del proyecto previo que se continúan:*",
                        rows = 2, width = "100%"))
      ),
      uiOutput(ns("aviso_duracion")),
      helpText(if (is.null(dur_max)) "Duración máxima: pendiente de bases." else
        paste0("Duración máxima según las bases: ", dur_max, " meses. ",
               "El proyecto debe ser inédito: las bases (sección 5) no aceptan continuaciones, fases ni etapas de proyectos aprobados en convocatorias anteriores.")),
      tags$div(class = "alert alert-info",
               tags$strong("Fases e hitos de control (bases, sección 6)"),
               tags$ul(lapply(unlist(cfg("duracion", "fases", default = list())), tags$li)),
               tags$ul(lapply(cfg("duracion", "hitos", default = list()), function(h)
                 tags$li(tags$strong(paste0("Mes ", h$mes, ": ")), h$descripcion))),
               "La asignación presupuestaria del segundo año depende de la aprobación del hito del mes 12. ",
               "Prórroga: una sola vez, hasta ", cfg("duracion", "prorroga_max_meses", default = 3),
               " meses, solicitada con al menos 30 días de anticipación."),
      br(),
      fluidRow(
        column(6, actionButton(ns("guardar_info_general"), "Revisar Información General",
                               class = "btn-info btn-margin", icon = icon("check"))),
        column(6, actionButton(ns("limpiar_info_general"), "Limpiar Información General",
                               class = "btn-warning btn-margin", icon = icon("eraser")))
      )
    ),

    # ============================================
    # 1.2 EQUIPO DEL PROYECTO
    # ============================================
    tabPanel(
      "Equipo del Proyecto",
      icon = icon("users"),
      br(),
      h3(con_ayuda("Director del Proyecto (Investigador Principal)", "equipo")),
      fluidRow(
        column(6, textInput(ns("director"), "Apellidos y nombres del director:*",
                            placeholder = "Apellidos y nombres", width = "100%")),
        column(3, textInput(ns("dir_cedula"), "Cédula o pasaporte:*", placeholder = "Máx. 10 caracteres")),
        column(3, selectInput(ns("dir_senescyt"), "Investigador acreditado por la SENESCYT:",
                              choices = c("Si", "No"), selected = "No"))
      ),
      fluidRow(
        column(4, textInput(ns("dir_correo"), "Correo electrónico institucional:",
                            placeholder = "usuario@ucacue.edu.ec")),
        column(4, textInput(ns("dir_telefono"), "Teléfono:", placeholder = "Ej: 0999999999")),
        column(4, textInput(ns("dir_anexo_registro"), "Registro SENESCYT (número o enlace):"))
      ),
      fluidRow(
        column(4, selectInput(ns("dir_matriz_sede"), "Matriz, sede o extensión del director:",
                              choices = SEDES)),
        column(4, selectInput(ns("dir_facultad"), "Facultad del director:",
                              choices = sel_vacio(FACULTADES))),
        column(4, selectInput(ns("dir_carrera"), "Carrera del director:",
                              choices = sel_vacio(character(0), "Seleccione una facultad primero")))
      ),
      fluidRow(
        column(4, selectInput(ns("dir_cargo_uc"), "Cargo en la UCACUE:",
                              choices = c("Docente - Investigador", "Docente", "Técnico", "Administrativo"),
                              selected = "Docente")),
        column(4, selectInput(ns("dir_dedicacion"), "Dedicación:",
                              choices = c("Tiempo Completo", "Medio Tiempo", "Tiempo Parcial"))),
        column(4, textInput(ns("dir_anexo_produccion"), "Producción científica (enlace o referencia):"))
      ),
      fluidRow(
        column(6, textAreaInput(ns("dir_proyectos_uc"),
                                "Proyectos de investigación en la UCACUE (últimos cinco años):",
                                rows = 3, width = "100%")),
        column(6, textAreaInput(ns("dir_proyectos_externos"),
                                "Proyectos de investigación externos (últimos cinco años):",
                                rows = 3, width = "100%"))
      ),

      h3(con_ayuda("Docentes colaboradores", "equipo")),
      helpText(paste0("Bases, sección 4: director, colaboradores docentes de la institución (máximo ",
                      cfg("equipo", "max_docentes_colaboradores", default = "-"),
                      "), al menos ", cfg("equipo", "min_ayudantes", default = "-"),
                      " estudiantes ayudantes de investigación de grado y ", cfg("equipo", "min_tesistas", default = "-"),
                      " estudiante tesista de grado o posgrado. Los técnicos y los investigadores externos no cuentan en el máximo de docentes.")),
      h5("Docentes de la UCACUE"),
      div(id = ns("internos_container"), style = "margin-bottom:10px;"),
      actionButton(ns("agregar_interno"), "Agregar docente de la UCACUE",
                   class = "btn-primary btn-sm", icon = icon("plus")),
      h5("Investigadores externos"),
      div(id = ns("externos_container"), style = "margin-bottom:10px;"),
      actionButton(ns("agregar_externo"), "Agregar investigador externo",
                   class = "btn-primary btn-sm", icon = icon("plus")),

      h3("Estudiantes"),
      div(id = ns("estudiantes_container"), style = "margin-bottom:10px;"),
      actionButton(ns("agregar_estudiante"), "Agregar estudiante",
                   class = "btn-primary btn-sm", icon = icon("plus")),
      br(), br(),
      uiOutput(ns("resumen_equipo")),
      checkboxInput(ns("dec_inhabilidades"), width = "100%",
                    "Declaro que ningún integrante del equipo incurre en las inhabilidades de la sección 5 de las bases (sanciones vigentes, obligaciones pendientes de cierre, proyectos cancelados por incumplimiento, o ser director o colaborador en dos o más proyectos internos en ejecución).*"),
      br(),
      fluidRow(
        column(6, actionButton(ns("guardar_equipo"), "Revisar Equipo",
                               class = "btn-info btn-margin", icon = icon("check"))),
        column(6, actionButton(ns("limpiar_equipo"), "Limpiar Equipo del Proyecto",
                               class = "btn-warning btn-margin", icon = icon("eraser")))
      )
    ),

    # ============================================
    # 1.3 ARTICULACIONES
    # ============================================
    tabPanel(
      title = "Articulaciones del Proyecto",
      value = "tab_articulaciones",
      icon = icon("link"),
      br(),
      h3("Objetivos de Desarrollo Sostenible (ODS)"),
      fluidRow(
        column(6, selectInput(ns("ods_objetivo"), "Objetivo ODS:", choices = c(
          "1. FIN DE LA POBREZA", "2. HAMBRE CERO", "3. SALUD Y BIENESTAR", "4. EDUCACIÓN DE CALIDAD",
          "5. IGUALDAD DE GÉNERO", "6. AGUA LIMPIA Y SANEAMIENTO",
          "7. ENERGÍA ASEQUIBLE Y NO CONTAMINANTE", "8. TRABAJO DECENTE Y CRECIMIENTO ECONÓMICO",
          "9. INDUSTRIA, INNOVACIÓN E INFRAESTRUCTURA", "10. REDUCCIÓN DE LAS DESIGUALDADES",
          "11. CIUDADES Y COMUNIDADES SOSTENIBLES", "12. PRODUCCIÓN Y CONSUMO RESPONSABLES",
          "13. ACCIÓN POR EL CLIMA", "14. VIDA SUBMARINA",
          "15. VIDA Y ECOSISTEMAS TERRESTRES", "16. PAZ, JUSTICIA E INSTITUCIONES SÓLIDAS",
          "17. ALIANZAS PARA LOGRAR LOS OBJETIVOS"), width = "100%")),
        column(6, selectInput(ns("ods_meta"), "Meta ODS:", choices = c("Seleccione..." = ""),
                              width = "100%"))
      ),
      h3("Plan Nacional de Desarrollo"),
      fluidRow(
        column(4, selectInput(ns("pnd_eje"), "Eje del PND:",
                              choices = sel_vacio(names(pnd_estructura)), width = "100%")),
        column(4, selectInput(ns("pnd_objetivo"), "Objetivo del PND:",
                              choices = c("Seleccione un eje primero" = ""), width = "100%")),
        column(4, selectInput(ns("pnd_politica"), "Política del PND:",
                              choices = c("Seleccione un objetivo primero" = ""), width = "100%"))
      ),
      fluidRow(
        column(12, selectInput(ns("pnd_meta"), "Meta del PND:",
                               choices = c("Seleccione una política primero" = ""), width = "100%"))
      ),
      h3("Plan Estratégico Institucional"),
      fluidRow(
        column(4, textInput(ns("pei_eje"), "Eje estratégico del PEI:",
                            value = cfg("pei", "eje", default = ""), width = "100%")),
        column(8, textAreaInput(ns("pei_objetivo"), "Objetivo estratégico del PEI:",
                                value = OEI_FIJO, rows = 3, width = "100%"))
      ),
      fluidRow(
        column(6, selectInput(ns("pei_ooi"), "Objetivo operativo (OOI):",
                              choices = sel_vacio(names(pei_estructura[[1]])), width = "100%")),
        column(6, selectInput(ns("pei_ei"), "Estrategia institucional (EI):",
                              choices = c("Seleccione un OOI primero" = ""), width = "100%"))
      ),
      br(),
      fluidRow(
        column(6, actionButton(ns("guardar_articulaciones"), "Revisar Articulaciones",
                               class = "btn-info btn-margin", icon = icon("check"))),
        column(6, actionButton(ns("limpiar_articulaciones"), "Limpiar Articulaciones",
                               class = "btn-warning btn-margin", icon = icon("eraser")))
      )
    ),

    # ============================================
    # 1.4 CARACTERÍSTICAS
    # ============================================
    tabPanel(
      title = "Características del Proyecto",
      value = "tab_caracteristicas",
      icon = icon("clipboard-check"),
      br(),
      h4(tags$strong("¿El proyecto está orientado al análisis ambiental?")),
      fluidRow(
        column(4, radioButtons(ns("analisis_ambiental"), NULL, choices = c("SI", "NO"),
                               selected = "NO", inline = TRUE)),
        column(8, textAreaInput(ns("analisis_ambiental_just"), "Justifique su respuesta:",
                                rows = 2, width = "100%"))
      ),
      h4(tags$strong("¿El proyecto se relaciona con Creación, Memoria, Conocimiento y Diversidad?")),
      fluidRow(
        column(4, radioButtons(ns("creacion_memoria_conocimiento"), NULL, choices = c("SI", "NO"),
                               selected = "NO", inline = TRUE)),
        column(8, textAreaInput(ns("creacion_memoria_just"), "Justifique su respuesta:",
                                rows = 2, width = "100%"))
      ),

      h4(tags$strong("Campo del conocimiento (CINE – Anexo I 2023, Reglamento CES)")),
      fluidRow(
        column(5, selectInput(ns("cine_campo_amplio"), "Campo amplio:*",
                              choices = sel_vacio(CINE_AMPLIOS), width = "100%")),
        column(5, selectInput(ns("cine_campo_detallado"), "Campo detallado:*",
                              choices = c("Seleccione un campo amplio primero" = ""), width = "100%")),
        column(2, textInput(ns("cine_codigo_detallado"), "Código:", value = ""))
      ),


      h4(tags$strong("Financiamiento"), ayuda_icono("financiamiento")),
      fluidRow(
        column(4, numericInput(ns("monto_financiamiento_uc"),
                               if (is.null(monto_max)) "Presupuesto solicitado a la UCACUE (USD):*"
                               else if (!is.null(cfg("financiamiento", "monto_maximo_anual_usd")))
                                 paste0("Presupuesto solicitado a la UCACUE (USD, máx. ",
                                        format(cfg("financiamiento", "monto_maximo_anual_usd"), big.mark = ".", decimal.mark = ","),
                                        " por año y ", format(monto_max, big.mark = ".", decimal.mark = ","), " por proyecto):*")
                               else paste0("Presupuesto solicitado a la UCACUE (USD, máx. ",
                                           format(monto_max, big.mark = ".", decimal.mark = ","), "):*"),
                               value = 0, min = 0, step = 0.01)),
        column(4, numericInput(ns("monto_financiamiento_externo"),
                               "Financiamiento externo monetario que ingresa a la UCACUE (USD):",
                               value = 0, min = 0, step = 0.01)),
        column(4, numericInput(ns("monto_externo_valorado"),
                               "Financiamiento externo valorado / en especie (USD):",
                               value = 0, min = 0, step = 0.01))
      ),
      helpText("Los montos externos (contraparte) deben coincidir con la pestaña 4. Detalle Presupuesto Externo (aporte efectivo y valorado). Los fondos externos son una fuente de financiamiento, no un rubro.",
               if (is.null(monto_max)) "Monto máximo: pendiente de bases." else NULL),
      uiOutput(ns("aviso_financiamiento")),
      fluidRow(
        column(6, textInput(ns("origen_fondos_uc"), "Origen de los fondos UCACUE:",
                            value = cfg("financiamiento", "origen_fondos", default = ""), width = "100%")),
        column(6, textInput(ns("parametro_cumplimiento"), "Parámetro de cumplimiento:",
                            value = "Costos Salariales Personal (Preestablecido)", width = "100%"))
      ),

      h4(tags$strong("Convenio asociado")),
      fluidRow(
        column(4, radioButtons(ns("convenio_asociado"), "¿Existe convenio asociado?",
                               choices = c("SI", "NO APLICA"), selected = "NO APLICA", inline = TRUE)),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'SI'", ns("convenio_asociado")),
          column(5, textInput(ns("convenio_nombre"), "Nombre del convenio:*", width = "100%")),
          column(3, dateInput(ns("convenio_vencimiento"), "Fecha de vencimiento:*",
                              value = character(0), format = "dd/mm/yyyy", language = "es"))
        )
      ),
      fluidRow(
        column(6, textAreaInput(ns("contraparte_legalizada_nombres"),
                                "Contraparte legalizada – nombre(s):", rows = 2, width = "100%")),
        column(6, textInput(ns("contraparte_legalizada_anexo"),
                            "Presupuesto firmado de la contraparte (referencia):", width = "100%"))
      ),

      h4(tags$strong("Aval ético (CEISH)"), ayuda_icono("ceish")),
      fluidRow(
        column(4, radioButtons(ns("ceish_requiere"), "¿El proyecto requiere aval de un Comité de Ética en Seres Humanos (CEISH)?",
                               choices = c("SI", "NO"), selected = "NO", inline = TRUE)),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'SI'", ns("ceish_requiere")),
          column(4, selectInput(ns("ceish_estado"), "Estado del aval:*",
                                choices = c("Seleccione..." = "", "Aprobado", "Solicitud en trámite"),
                                width = "100%")),
          column(4, textInput(ns("ceish_comite"), "Comité (CEISH) y número de trámite o aprobación:",
                              width = "100%"))
        )
      ),
      helpText("Bases, sección 3: se puede postular con la solicitud en trámite. La aprobación del CEISH debe presentarse en un máximo de 3 meses desde la notificación de aprobación del proyecto; sin ella el proyecto no tiene inicio formal. Cargue la aprobación o la evidencia de la solicitud en la pestaña 5. Documentos."),

      h4(tags$strong("Avales especiales y organismos de control"), ayuda_icono("aval_especial")),
      fluidRow(
        column(12, radioButtons(ns("aval_especial_requiere"),
                                "¿Requiere algún aval especial, aprobación del comité de ética del Ministerio de Salud Pública, del Ministerio del Ambiente u otro organismo de control?",
                                choices = c("SI", "NO"), selected = "NO", inline = TRUE))
      ),
      fluidRow(
        column(12, textAreaInput(ns("aval_especial_just"),
                                 "Justificación (máximo 200 palabras; obligatoria si responde SI):",
                                 rows = 4, width = "100%"),
               uiOutput(ns("contador_aval_especial")))
      ),

      h4(tags$strong("Beneficiarios")),
      fluidRow(
        column(6, textAreaInput(ns("beneficiarios_directos"), "Directos:", rows = 3, width = "100%")),
        column(6, textAreaInput(ns("beneficiarios_indirectos"), "Indirectos:", rows = 3, width = "100%"))
      ),
      h4(tags$strong("Actividades I+D e I+D+i")),
      textAreaInput(ns("descripcion_id"), "Descripción de las actividades I+D:", rows = 4, width = "100%"),
      textAreaInput(ns("descripcion_idi"), "Descripción de las actividades I+D+i:", rows = 4, width = "100%"),
      br(),
      fluidRow(
        column(6, actionButton(ns("guardar_caracteristicas"), "Revisar Características",
                               class = "btn-info btn-margin", icon = icon("check"))),
        column(6, actionButton(ns("limpiar_caracteristicas"), "Limpiar Características",
                               class = "btn-warning btn-margin", icon = icon("eraser")))
      )
    ),

    # ============================================
    # 1.5 INTERNACIONALIZACIÓN Y REDES
    # ============================================
    tabPanel(
      title = "Redes e Internacionalización",
      value = "tab_internacionalizacion",
      icon = icon("globe"),
      br(),
      textInput(ns("red_interna"), "Red interna (institucional) que apoya el proyecto (o NO APLICA):",
                value = "NO APLICA", width = "100%"),
      h4(tags$strong("Red externa nacional (afiliación institucional, no a título personal)")),
      fluidRow(
        column(3, radioButtons(ns("red_nacional"), NULL, choices = c("SI", "NO"),
                               selected = "NO", inline = TRUE)),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'SI'", ns("red_nacional")),
          column(5, textInput(ns("red_nacional_nombre"), "Nombre de la red:", width = "100%")),
          column(4, textInput(ns("red_nacional_anexo"), "Certificado de adhesión (referencia):", width = "100%"))
        )
      ),
      h4(tags$strong("Red externa internacional (afiliación institucional)")),
      fluidRow(
        column(3, radioButtons(ns("red_internacional"), NULL, choices = c("SI", "NO"),
                               selected = "NO", inline = TRUE)),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'SI'", ns("red_internacional")),
          column(5, textInput(ns("red_internacional_nombre"), "Nombre de la red:", width = "100%")),
          column(4, textInput(ns("red_internacional_anexo"), "Certificado (referencia):", width = "100%"))
        )
      ),
      h4(tags$strong("Cooperación internacional")),
      fluidRow(
        column(3, radioButtons(ns("cooperacion_internacional"), NULL, choices = c("SI", "NO"),
                               selected = "NO", inline = TRUE)),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'SI'", ns("cooperacion_internacional")),
          column(5, textInput(ns("cooperacion_organismo"), "Organismo:", width = "100%")),
          column(4, numericInput(ns("cooperacion_fondos"), "Fondos recibidos (USD):",
                                 value = 0, min = 0, step = 0.01))
        )
      ),
      h4(tags$strong("Universidad socia de excelencia (obligatoria en la Categoría B)"), ayuda_icono("universidad_socia")),
      helpText(paste0("Bases, secciones 3, 5 y 12: universidad nacional o extranjera entre las ",
                      cfg("rankings", "tope_mundial", default = 500), " primeras del mundo o entre las ",
                      cfg("rankings", "tope_latam", default = 50),
                      " primeras de América Latina, en la edición vigente de QS, THE o ARWU (Shanghái), ",
                      "o en los rankings regionales de QS o THE para América Latina. Se toma la edición vigente a la fecha de cierre de la convocatoria.")),
      radioButtons(ns("univ_extranjera_tipo"), NULL, width = "100%",
                   choices = c(
                     "Sí, universidad socia ubicada en un ranking admitido (QS, THE o ARWU)" = "TOP100",
                     "Sí, una universidad con convenio de intercambio vigente con la UCACUE (no acredita la Categoría B)" = "CONVENIO",
                     "No" = "NO"),
                   selected = "NO"),
      conditionalPanel(
        condition = sprintf("input['%s'] == 'TOP100'", ns("univ_extranjera_tipo")),
        wellPanel(
          fluidRow(
            column(6, selectizeInput(ns("univ_top100"), "Universidad socia:*",
                                     choices = sel_vacio(UNIV_TOP100), width = "100%",
                                     options = list(create = TRUE, placeholder = "Elija de la lista o escriba el nombre"))),
            column(3, textInput(ns("univ_pais"), "País:*", width = "100%")),
            column(3, textInput(ns("univ_ranking_edicion"), "Edición del ranking:*", placeholder = "Ej.: 2026"))
          ),
          fluidRow(
            column(4, selectInput(ns("univ_ranking"), "Ranking utilizado:*",
                                  choices = sel_vacio(unlist(cfg("rankings", "admitidos", default = list()))),
                                  width = "100%")),
            column(4, numericInput(ns("univ_posicion_mundial"), "Mejor posición mundial (QS, THE o ARWU):",
                                   value = NA, min = 1, step = 1)),
            column(4, numericInput(ns("univ_posicion_latam"), "Posición en América Latina (si no está entre las 500 del mundo):",
                                   value = NA, min = 1, step = 1))
          ),
          fluidRow(
            column(4, radioButtons(ns("univ_norte_global"),
                                   paste0("¿Está en un país del Norte Global? (", cfg("rankings", "paises_norte_global", default = ""), ")"),
                                   choices = c("SI", "NO"), selected = "NO", inline = TRUE)),
            column(4, radioButtons(ns("univ_idioma_no_espanol"), "¿El idioma de trabajo de la universidad socia es distinto del español?",
                                   choices = c("SI", "NO"), selected = "NO", inline = TRUE)),
            column(4, textInput(ns("univ_grupo_socio"), "Grupo de investigación socio y su aporte concreto:", width = "100%"))
          ),
          uiOutput(ns("aviso_ranking")),
          helpText("La lista desplegable es solo una ayuda (lista preliminar de universidades del Norte Global). Puede escribir cualquier universidad que cumpla los requisitos de las bases.")
        )
      ),
      conditionalPanel(
        condition = sprintf("input['%s'] == 'CONVENIO'", ns("univ_extranjera_tipo")),
        if (length(UNIV_CONVENIO) > 0)
          selectInput(ns("univ_convenio"), "Universidad con convenio:",
                      choices = sel_vacio(UNIV_CONVENIO), width = "100%")
        else
          textInput(ns("univ_convenio"), "Universidad – País – Convenio:",
                    placeholder = "El listado oficial de convenios está pendiente", width = "100%")
      ),
      helpText("En la Categoría B la participación se respalda con la carta compromiso del investigador o de la instancia de la universidad socia y la evidencia de su posición en el ranking (Anexo 3), en la pestaña 5. Documentos."),
      br(),
      fluidRow(
        column(6, actionButton(ns("guardar_internacionalizacion"), "Revisar Redes",
                               class = "btn-info btn-margin", icon = icon("check"))),
        column(6, actionButton(ns("limpiar_internacionalizacion"), "Limpiar Redes",
                               class = "btn-warning btn-margin", icon = icon("eraser")))
      )
    ),

    # ============================================
    # 1.6 EMPRESA PARTICIPANTE
    # ============================================
    if (isTRUE(cfg("convocatoria", "universidad_empresa", default = FALSE))) tabPanel(
      title = "Empresa participante",
      value = "tab_empresa",
      icon = icon("industry"),
      br(),
      tags$div(class = "alert alert-info",
               ayuda_icono("empresa"), " ",
               tags$strong("Obligatoria en la Categoría C (retos empresariales). "),
               "Bases, secciones 3 y 10: la empresa u organización del sector productivo plantea un problema real y aporta una contraparte ",
               "efectiva de al menos el 50 % del monto solicitado a la UCACUE (recursos económicos, equipos e insumos o trabajo técnico). ",
               "Debe presentar el Anexo 5 (carta compromiso, formato libre, firmada por su representante legal) con el reto y el detalle y la valoración de sus aportes. ",
               "En las Categorías A y B puede dejar esta pestaña en blanco."),
      fluidRow(
        column(6, textInput(ns("empresa_razon_social"), "Razón social:", width = "100%")),
        column(3, textInput(ns("empresa_ruc"), "RUC:", placeholder = "13 dígitos")),
        column(3, selectInput(ns("empresa_tamano"), "Tamaño:",
                              choices = c("Seleccione..." = "", "Microempresa", "Pequeña",
                                          "Mediana", "Grande")))
      ),
      fluidRow(
        column(6, textInput(ns("empresa_sector"), "Sector o actividad económica:", width = "100%")),
        column(6, textInput(ns("empresa_representante"), "Representante legal:", width = "100%"))
      ),
      fluidRow(
        column(3, textInput(ns("empresa_contacto_nombre"), "Contacto técnico:")),
        column(3, textInput(ns("empresa_contacto_cargo"), "Cargo:")),
        column(3, textInput(ns("empresa_contacto_correo"), "Correo:")),
        column(3, textInput(ns("empresa_contacto_telefono"), "Teléfono:"))
      ),
      textAreaInput(ns("empresa_necesidad"), "Reto o problema real del sector productivo que plantea la empresa:",
                    rows = 3, width = "100%"),
      fluidRow(
        column(3, numericInput(ns("empresa_aporte_monetario"), "Aporte monetario (USD):", value = 0, min = 0)),
        column(3, numericInput(ns("empresa_aporte_valorado"), "Aporte valorado (USD):", value = 0, min = 0)),
        column(3, selectInput(ns("empresa_trl_inicial"), "TRL inicial (si aplica):",
                              choices = c("No aplica" = "", as.character(1:9)))),
        column(3, selectInput(ns("empresa_trl_final"), "TRL esperado al cierre:",
                              choices = c("No aplica" = "", as.character(1:9))))
      ),
      textAreaInput(ns("empresa_pi_acuerdo"), "Acuerdo sobre propiedad intelectual y uso de resultados:",
                    rows = 3, width = "100%"),
      helpText("El Anexo 5 (carta compromiso de la empresa) se carga en la pestaña 5. Documentos.")
    )
  )
}
