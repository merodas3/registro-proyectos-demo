# ============================================================
# MÓDULO: Propuesta de Investigación (UI)
# Contiene las sub-pestañas:
#   2.1 Descripción
#   2.2 Impacto
#   2.3 Transferencia de Resultados
#   2.4 Información de Cierre
# ============================================================
mod_propuesta_ui <- function(id) {
  ns <- NS(id)
  
  tabsetPanel(
    id = ns("pestanas_propuesta"),
    
    # ==============================================
    # SUB-PESTAÑA 2.1: DESCRIPCIÓN DE LA PROPUESTA
    # ==============================================
    tabPanel(
      title = "Descripción de la Propuesta de Investigación",
      value = "tab_prop_descripcion",
      icon = icon("file-alt"),
      br(),
      
      h3("Descripción de la Propuesta de Investigación"),
      
      h4(con_ayuda("1. Resumen", "resumen")),
      fluidRow(
        column(12, textAreaInput(ns("prop_resumen"), "",
                                 placeholder = paste0("(Síntesis clara y concisa del proyecto. Máximo ",
                                                      cfg("textos", "max_palabras_resumen", default = 400),
                                                      " palabras. Sin enlaces a sitios web.)"),
                                 rows = 8, width = "100%"),
                   uiOutput(ns("contador_resumen")))
      ),
      
      h4("2. Palabras Clave"),
      fluidRow(
        column(12, textInput(ns("prop_palabras_clave"), "",
                             placeholder = "(Conjunto de palabras separadas por comas... Máximo 6 palabras)",
                             width = "100%"))
      ),
      
      h4(con_ayuda("3. Planteamiento del Problema", "planteamiento")),
      fluidRow(
        column(12, textAreaInput(ns("prop_planteamiento"), "",
                                 placeholder = "(Es el punto de partida de la principal pregunta de investigación... Máximo 500 palabras)",
                                 rows = 8, width = "100%"))
      ),
      
      h4("4. Pregunta de Investigación e Hipótesis"),
      fluidRow(
        column(12, textAreaInput(ns("prop_pregunta_hipotesis"), "",
                                 placeholder = "(Colocar No Aplica, si no es pertinente con el estudio)",
                                 rows = 4, width = "100%"))
      ),
      
      h4("5. Marco Teórico y Estado del Arte"),
      fluidRow(
        column(12, textAreaInput(ns("prop_marco_teorico"), "",
                                 placeholder = "(Desarrollar una revisión breve, crítica y actualizada de la literatura científica... Máximo 1500 palabras)",
                                 rows = 12, width = "100%"))
      ),
      h5(tags$strong("5.1 Estado de la técnica en bases de datos de propiedad intelectual*"), ayuda_icono("estado_tecnica")),
      helpText("Bases, sección 5 y criterio de evaluación 2: además de la literatura científica, analice el estado de la técnica en bases de datos de propiedad intelectual (por ejemplo, Espacenet, PATENTSCOPE, Google Patents o SENADI) para identificar soluciones existentes, evitar duplicidades y orientar la protección de los resultados. La Jefatura de Propiedad Intelectual y Gestión del Conocimiento puede asesorar este análisis."),
      fluidRow(
        column(12, textAreaInput(ns("prop_estado_tecnica"), "",
                                 placeholder = "(Bases consultadas, términos de búsqueda, documentos de patente o registros relevantes encontrados y su relación con la propuesta)",
                                 rows = 6, width = "100%"))
      ),
      
      h4("6. Factibilidad y Resultados Esperados"),
      fluidRow(
        column(12, textAreaInput(ns("prop_factibilidad"), "",
                                 placeholder = "(Demostrar que el equipo cuenta con la base necesaria para ejecutar el proyecto y describir los resultados que se esperan obtener... Máximo 400 palabras)",
                                 rows = 6, width = "100%"))
      ),
      
      h4(con_ayuda("7. Objetivo General", "objetivos")),
      fluidRow(
        column(12, textAreaInput(ns("prop_objetivo_general"), "",
                                 placeholder = "(Describir el objetivo general en un sólo párrafo)",
                                 rows = 4, width = "100%"),
                   uiOutput(ns("contador_objetivos")))
      ),
      
      h4(con_ayuda("8. Objetivos Específicos", "objetivos")),
      fluidRow(
        column(12,
               helpText("Agregue cada objetivo específico de forma individual. Presione '+' para añadir más."),
               div(id = ns("objetivos_especificos_container"), style = "margin-bottom:10px;"),
               actionButton(ns("agregar_objetivo_especifico"), "+ Agregar Objetivo Específico",
                            class = "btn-primary btn-sm", icon = icon("plus"))
        )
      ),
      
      h4(con_ayuda("9. Marco Metodológico", "metodologia")),
      fluidRow(
        column(12, textAreaInput(ns("prop_marco_metodologico"), "",
                                 placeholder = "(Exponer de forma clara y concisa la metodología... Máximo 1500 palabras)",
                                 rows = 12, width = "100%"))
      ),
      
      h4("10. Operacionalización de las Variables"),
      fluidRow(
        column(12,
               helpText("Agregue cada variable con sus definiciones, dimensiones, indicadores, escala e instrumento."),
               actionButton(ns("agregar_variable_operacionalizacion"), "+ Agregar Variable",
                            class = "btn-primary btn-sm", icon = icon("plus")),
               actionButton(ns("editar_variable_operacionalizacion"), "Editar Seleccionada",
                            class = "btn-warning btn-sm", icon = icon("edit")),
               actionButton(ns("eliminar_variable_operacionalizacion"), "Eliminar Seleccionada",
                            class = "btn-danger btn-sm", icon = icon("trash")),
               br(), br(),
               DTOutput(ns("tabla_operacionalizacion")) %>% withSpinner()
        )
      ),
      
      br(),
      fluidRow(
        column(6, actionButton(ns("guardar_descripcion_propuesta"), "Guardar Descripción",
                               class = "btn-info btn-margin", icon = icon("save"))),
        column(6, actionButton(ns("limpiar_descripcion_propuesta"), "Limpiar Descripción",
                               class = "btn-warning btn-margin", icon = icon("eraser")))
      )
    ),
    
    # ==============================================
    # SUB-PESTAÑA 2.2: IMPACTO
    # ==============================================
    tabPanel(
      title = "Impacto del Proyecto de Investigación",
      value = "tab_prop_impacto",
      icon = icon("bullseye"),
      br(),
      
      h3("Impacto del Proyecto de Investigación"),
      
      fluidRow(
        column(6, textAreaInput(ns("prop_impacto_social"), "11.1 Impacto Social:",
                                placeholder = "En caso de no existir, especifique: NO APLICA",
                                rows = 4)),
        column(6, textAreaInput(ns("prop_impacto_cientifico"), "11.2 Impacto Científico:",
                                placeholder = "En caso de no existir, especifique: NO APLICA",
                                rows = 4))
      ),
      fluidRow(
        column(6, textAreaInput(ns("prop_impacto_ambiental"), "11.3 Impacto Ambiental:",
                                placeholder = "En caso de no existir, especifique: NO APLICA",
                                rows = 4)),
        column(6, textAreaInput(ns("prop_impacto_economico"), "11.4 Impacto Económico:",
                                placeholder = "En caso de no existir, especifique: NO APLICA",
                                rows = 4))
      ),
      fluidRow(
        column(6, textAreaInput(ns("prop_impacto_politico"), "11.5 Impacto Político:",
                                placeholder = "En caso de no existir, especifique: NO APLICA",
                                rows = 4)),
        column(6, textAreaInput(ns("prop_impacto_otro"), "11.6 Otro Impacto:",
                                placeholder = "En caso de no existir, especifique: NO APLICA",
                                rows = 4))
      ),
      
      br(),
      fluidRow(
        column(6, actionButton(ns("guardar_impacto_propuesta"), "Guardar Impacto",
                               class = "btn-info btn-margin", icon = icon("save"))),
        column(6, actionButton(ns("limpiar_impacto_propuesta"), "Limpiar Impacto",
                               class = "btn-warning btn-margin", icon = icon("eraser")))
      )
    ),
    
    # ==============================================
    # SUB-PESTAÑA 2.3: TRANSFERENCIA
    # ==============================================
    tabPanel(
      title = "Transferencia de Resultados",
      value = "tab_prop_transferencia",
      icon = icon("share-alt"),
      br(),
      
      h3("Transferencia de Resultados"),
      
      h4(con_ayuda("12.1 Resultados esperados: producción científica, productos, difusión, divulgación científica o innovación", "resultados")),
      helpText("Transferencia y difusión de resultados"),
      
      # ---------- 12.1.1 Artículos ----------
      tags$div(
        style = "background-color:#f8f9fa; padding:12px; border-radius:5px; border-left:4px solid #003366; margin-bottom:15px;",
        h5(icon("file-lines"), " Artículos planificados"),
        helpText(cfg("textos", "productos_minimos", default = "")),
        div(id = ns("articulos_container"), style = "margin-bottom:10px;"),
        actionButton(ns("agregar_articulo"), "+ Agregar artículo",
                     class = "btn-primary btn-sm", icon = icon("plus"))
      ),
      
      # ---------- 12.1.2 Libros ----------
      tags$div(
        style = "background-color:#f8f9fa; padding:12px; border-radius:5px; border-left:4px solid #003366; margin-bottom:15px;",
        h5(icon("book"), " Libros o capítulos de libros"),
        div(id = ns("libros_container"), style = "margin-bottom:10px;"),
        actionButton(ns("agregar_libro"), "+ Agregar libro/capítulo",
                     class = "btn-primary btn-sm", icon = icon("plus"))
      ),
      
      # ---------- 12.1.3 Eventos ----------
      tags$div(
        style = "background-color:#f8f9fa; padding:12px; border-radius:5px; border-left:4px solid #003366; margin-bottom:15px;",
        h5(icon("calendar-check"), " Participación en eventos académicos"),
        helpText("Solo se considera cuando se presenten productos derivados del evento."),
        div(id = ns("eventos_container"), style = "margin-bottom:10px;"),
        actionButton(ns("agregar_evento"), "+ Agregar evento",
                     class = "btn-primary btn-sm", icon = icon("plus"))
      ),
      
      # ---------- 12.1.4 Divulgación ----------
      tags$div(
        style = "background-color:#f8f9fa; padding:12px; border-radius:5px; border-left:4px solid #003366; margin-bottom:15px;",
        h5(icon("bullhorn"), " Divulgación científica"),
        div(id = ns("divulgacion_container"), style = "margin-bottom:10px;"),
        actionButton(ns("agregar_divulgacion"), "+ Agregar divulgación",
                     class = "btn-primary btn-sm", icon = icon("plus"))
      ),
      
      # ---------- 12.1.5 Innovación ----------
      tags$div(
        style = "background-color:#f8f9fa; padding:12px; border-radius:5px; border-left:4px solid #003366; margin-bottom:15px;",
        h5(icon("lightbulb"), " Componentes de innovación y transferencia tecnológica (al menos un resultado transferible)*"),
        helpText("Bases, sección 9: cada propuesta debe comprometer al menos un resultado transferible (tecnología, metodología, conjunto de datos o activo de propiedad intelectual) con potencial de transferencia, vinculación o emprendimiento. Ejemplos: patentes, modelos de utilidad, prototipos y productos tecnológicos, software, aplicaciones y herramientas digitales."),
        div(id = ns("innovacion_container"), style = "margin-bottom:10px;"),
        actionButton(ns("agregar_innovacion"), "+ Agregar componente",
                     class = "btn-primary btn-sm", icon = icon("plus"))
      ),
      
      fluidRow(
        column(12, textAreaInput(ns("prop_plan_datos"),
                                 "12.2 Plan de gestión de datos y ciencia abierta:",
                                 placeholder = "(Describir brevemente cómo se manejarán los datos y productos del proyecto... Máximo 300 palabras. Si no aplica, escriba: NO APLICA)",
                                 rows = 8, width = "100%"))
      ),
      
      br(),
      fluidRow(
        column(6, actionButton(ns("guardar_transferencia_propuesta"), "Guardar Transferencia",
                               class = "btn-info btn-margin", icon = icon("save"))),
        column(6, actionButton(ns("limpiar_transferencia_propuesta"), "Limpiar Transferencia",
                               class = "btn-warning btn-margin", icon = icon("eraser")))
      )
    ),
    
    # ==============================================
    # SUB-PESTAÑA 2.4: INFORMACIÓN DE CIERRE
    # ==============================================
    tabPanel(
      title = "Información de Cierre del Proyecto de Investigación",
      value = "tab_prop_cierre",
      icon = icon("clipboard-check"),
      br(),
      
      h3("Información de Cierre del Proyecto de Investigación"),
      
      fluidRow(
        column(12, textAreaInput(ns("prop_consideraciones_eticas"),
                                 "13.1 Consideraciones éticas de la propuesta:",
                                 placeholder = "(Comité de ética, consentimiento informado, protección de datos, bioseguridad)",
                                 rows = 5, width = "100%"))
      ),
      fluidRow(
        column(12, textAreaInput(ns("prop_referencias"),
                                 "13.2 Referencias bibliográficas:",
                                 rows = 8, width = "100%"))
      ),
      
      h4("13.3 Uso de inteligencia artificial"),
      fluidRow(
        column(4, radioButtons(ns("prop_uso_ia"), "¿Se utilizó inteligencia artificial en la elaboración de la propuesta?",
                               choices = c("SI", "NO"), selected = "NO", inline = TRUE)),
        column(8, conditionalPanel(
          condition = sprintf("input['%s'] == 'SI'", ns("prop_uso_ia")),
          textAreaInput(ns("prop_uso_ia_detalle"), "Herramienta(s) y en qué secciones se usó:",
                        rows = 2, width = "100%")))
      ),

      h4("13.4 Declaración Final"),
      fluidRow(
        column(12,
               tags$div(
                 style = "background-color:#f8f9fa; padding:15px; border-radius:5px; border-left:4px solid #003366; margin-bottom:15px; text-align:justify;",
                 tags$p("El equipo de investigadores, representado por el Director del Proyecto, y todas las entidades postulantes, a través de su Representante o delegado formal, de forma libre y voluntaria acepta que si el proyecto es aprobado y accede al financiamiento de la Universidad Católica de Cuenca y como parte de los resultados del mismo, se genera algún producto, desarrollo, procedimiento susceptible de obtener derechos de propiedad intelectual, de los cuales se deriven beneficios, éstos serán de la Universidad Católica de Cuenca o compartidos con la entidad contraparte o instituciones que compartieron la investigación y el equipo de investigadores, según los términos definidos en el respectivo convenio específico.")
               )
        )
      ),
      fluidRow(
        column(12,
               checkboxInput(ns("prop_declaracion_acepta"),
                             "Declaro haber leído y aceptar los términos de la declaración final.",
                             value = FALSE)
        )
      ),
      
      h4("13.5 Firmas de Responsabilidad"),
      fluidRow(
        column(6,
               tags$div(
                 style = "background-color:#f8f9fa; padding:20px; border-radius:5px; border-left:4px solid #003366; text-align:center; min-height:150px;",
                 tags$br(),
                 tags$div(style = "border-top:1px solid #333; margin: 20px 30px 0 30px;"),
                 tags$br(),
                 tags$strong("DIRECTOR DEL PROYECTO"),
                 tags$br(), tags$br(),
                 textInput(ns("prop_firma_director"), NULL,
                           placeholder = "Nombre del Director del Proyecto",
                           width = "100%"),
                 tags$div(
                   style = "margin-top:5px;",
                   tags$strong("Código del Proyecto: "),
                   uiOutput(ns("prop_codigo_firma_ui"), inline = TRUE)
                 )
               )
        ),
        column(6,
               tags$div(
                 style = "background-color:#f8f9fa; padding:20px; border-radius:5px; border-left:4px solid #003366; text-align:center; min-height:150px;",
                 tags$br(),
                 tags$div(style = "border-top:1px solid #333; margin: 20px 30px 0 30px;"),
                 tags$br(),
                 tags$strong(cfg("textos", "cargo_firma_direccion", default = "DIRECTOR DE INVESTIGACIÓN")),
                 tags$br(), tags$br(),
                 textInput(ns("prop_firma_jefe_inv"), NULL,
                           placeholder = "Nombre",
                           width = "100%")
               )
        )
      ),
      
      br(),
      fluidRow(
        column(6, actionButton(ns("guardar_cierre_propuesta"), "Guardar Información de Cierre",
                               class = "btn-info btn-margin", icon = icon("save"))),
        column(6, actionButton(ns("limpiar_cierre_propuesta"), "Limpiar Información de Cierre",
                               class = "btn-warning btn-margin", icon = icon("eraser")))
      )
    )
  )
}