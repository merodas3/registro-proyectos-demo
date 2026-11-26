# ============================================================
# MÓDULO: Propuesta de Investigación (Server)
#
# Expone al módulo de Registro: recolectar(), cargar(p), limpiar(), validar()
# ============================================================

CAMPOS_PROPUESTA <- list(
  campo("prop_resumen", "Prop_Resumen", "textarea"),
  campo("prop_palabras_clave", "Prop_PalabrasClave"),
  campo("prop_planteamiento", "Prop_Planteamiento", "textarea"),
  campo("prop_pregunta_hipotesis", "Prop_PreguntaHipotesis", "textarea"),
  campo("prop_marco_teorico", "Prop_MarcoTeorico", "textarea"),
  campo("prop_estado_tecnica", "Prop_EstadoTecnica", "textarea"),
  campo("prop_factibilidad", "Prop_Factibilidad", "textarea"),
  campo("prop_objetivo_general", "Prop_ObjetivoGeneral", "textarea"),
  campo("prop_marco_metodologico", "Prop_MarcoMetodologico", "textarea"),
  campo("prop_impacto_social", "Prop_ImpactoSocial", "textarea"),
  campo("prop_impacto_cientifico", "Prop_ImpactoCientifico", "textarea"),
  campo("prop_impacto_ambiental", "Prop_ImpactoAmbiental", "textarea"),
  campo("prop_impacto_economico", "Prop_ImpactoEconomico", "textarea"),
  campo("prop_impacto_politico", "Prop_ImpactoPolitico", "textarea"),
  campo("prop_impacto_otro", "Prop_ImpactoOtro", "textarea"),
  campo("prop_plan_datos", "Prop_PlanDatos", "textarea"),
  campo("prop_consideraciones_eticas", "Prop_ConsideracionesEticas", "textarea"),
  campo("prop_referencias", "Prop_Referencias", "textarea"),
  campo("prop_uso_ia", "Prop_UsoIA", "radio", "NO"),
  campo("prop_uso_ia_detalle", "Prop_UsoIADetalle", "textarea"),
  campo("prop_declaracion_acepta", "Prop_DeclaracionAcepta", "checkbox", FALSE),
  campo("prop_firma_director", "Prop_FirmaDirector"),
  campo("prop_firma_jefe_inv", "Prop_FirmaJefeInv")
)

VARIABLES_VACIAS <- data.frame(
  Variable = character(0), DefinicionConceptual = character(0),
  DefinicionOperacional = character(0), Dimensiones = character(0),
  Indicadores = character(0), EscalaMedicion = character(0),
  InstrumentoRecoleccion = character(0), stringsAsFactors = FALSE
)

# Objetivos específicos: texto guardado "1. ...\n\n2. ..." -> vector
partir_objetivos <- function(texto) {
  if (is.null(texto) || length(texto) == 0 || is.na(texto) || !nzchar(trimws(texto))) return(character(0))
  t <- gsub("\r\n?", "\n", texto)
  partes <- if (grepl("\n\\s*\n", t)) unlist(strsplit(t, "\n\\s*\n")) else unlist(strsplit(t, "\n"))
  partes <- trimws(sub("^\\s*[\\-\\*•]\\s*", "", sub("^\\s*[0-9]+\\s*[\\.\\)\\-]\\s*", "", partes)))
  partes[nzchar(partes)]
}

mod_propuesta_server <- function(id, valores) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    variables_operacionalizacion <- reactiveVal(VARIABLES_VACIAS)
    variable_editando_id <- reactiveVal(NULL)

    # ─────────────────────────────────────────────
    # CÓDIGO DEL PROYECTO EN FIRMAS
    # ─────────────────────────────────────────────
    output$prop_codigo_firma_ui <- renderUI({
      cod <- valores$proyecto_activo
      if (!is.null(cod) && nzchar(cod) && !grepl("^PROY-P", cod)) {
        tags$span(style = "font-weight:bold; color:#003366;", cod)
      } else {
        tags$span(style = "color:#6c757d; font-style:italic;", "Pendiente de asignación")
      }
    })

    # ─────────────────────────────────────────────
    # CONTADORES DE PALABRAS
    # ─────────────────────────────────────────────
    contador_ui <- function(n, max) {
      col <- if (n > max) "#dc3545" else "#6c757d"
      tags$small(style = paste0("color:", col, ";"), sprintf("%d / %d palabras", n, max))
    }
    output$contador_resumen <- renderUI({
      contador_ui(contar_palabras(input$prop_resumen),
                  cfg("textos", "max_palabras_resumen", default = 400))
    })
    output$contador_objetivos <- renderUI({
      n <- contar_palabras(input$prop_objetivo_general) +
        sum(vapply(objetivos$leer()$texto %||% character(0), contar_palabras, 0))
      tagList(contador_ui(n, cfg("textos", "max_palabras_objetivos", default = 400)),
              tags$small(" (objetivo general + objetivos específicos)"))
    })

    # ─────────────────────────────────────────────
    # LISTAS DINÁMICAS
    # ─────────────────────────────────────────────
    objetivos <- lista_dinamica(input, session, "objetivos_especificos_container", "obj_esp",
      columnas = "texto",
      ui_fila = function(i, v, n) fluidRow(
        column(1, tags$strong(paste0("N° ", n))),
        column(11, textAreaInput(i("texto"), NULL, value = v("texto"),
                                 placeholder = "Describa el objetivo específico...",
                                 rows = 3, width = "100%"))))

    articulos <- lista_dinamica(input, session, "articulos_container", "artic",
      columnas = c("cantidad", "base_datos", "cuartil", "revistas_objetivo"),
      ui_fila = function(i, v, n) tagList(fluidRow(
        column(2, numericInput(i("cantidad"), "Cantidad:", value = as.numeric(v("cantidad", 1)), min = 1)),
        column(5, selectInput(i("base_datos"), "Base de datos:",
                              choices = unique(c("Scopus (SJR)", "Web of Science (JCR)", setdiff(v("base_datos"), ""))),
                              selected = v("base_datos", "Scopus (SJR)"))),
        column(5, selectInput(i("cuartil"), "Cuartil:", choices = c("Q1", "Q2", "Q3", "Q4", "No aplica"),
                              selected = v("cuartil", "Q1")))),
        fluidRow(column(12, textAreaInput(i("revistas_objetivo"),
          "Revistas objetivo Q1 o Q2 (al menos dos por artículo; una por línea, con su ISSN):",
          value = v("revistas_objetivo"), rows = 2, width = "100%")))))

    libros <- lista_dinamica(input, session, "libros_container", "libro",
      columnas = c("cantidad", "tipo", "editorial", "pais"),
      ui_fila = function(i, v, n) fluidRow(
        column(2, numericInput(i("cantidad"), "Cantidad:", value = as.numeric(v("cantidad", 1)), min = 1)),
        column(4, textInput(i("tipo"), "Libro o capítulo:", value = v("tipo"))),
        column(4, textInput(i("editorial"), "Editorial de prestigio:", value = v("editorial"))),
        column(2, textInput(i("pais"), "País:", value = v("pais")))))

    eventos <- lista_dinamica(input, session, "eventos_container", "evento",
      columnas = c("cantidad", "nombre_evento", "detalle"),
      ui_fila = function(i, v, n) fluidRow(
        column(2, numericInput(i("cantidad"), "Cantidad:", value = as.numeric(v("cantidad", 1)), min = 1)),
        column(5, textInput(i("nombre_evento"), "Nombre del evento:", value = v("nombre_evento"))),
        column(5, textInput(i("detalle"), "Detalle:", value = v("detalle")))))

    divulgacion <- lista_dinamica(input, session, "divulgacion_container", "divulg",
      columnas = c("actividad", "descripcion", "detalle"),
      ui_fila = function(i, v, n) fluidRow(
        column(4, textInput(i("actividad"), "Actividad:", value = v("actividad"))),
        column(4, textInput(i("descripcion"), "Descripción:", value = v("descripcion"))),
        column(4, textInput(i("detalle"), "Detalle:", value = v("detalle")))))

    innovacion <- lista_dinamica(input, session, "innovacion_container", "innov",
      columnas = c("cantidad", "descripcion", "detalle"),
      ui_fila = function(i, v, n) fluidRow(
        column(2, numericInput(i("cantidad"), "Cantidad:", value = as.numeric(v("cantidad", 1)), min = 1)),
        column(5, textInput(i("descripcion"), "Descripción:", value = v("descripcion"),
                            placeholder = "Prototipo / Servicio / Proceso / Modelo / Software")),
        column(5, textInput(i("detalle"), "Detalle:", value = v("detalle")))))

    RESULTADOS <- list(Prop_Articulos = articulos, Prop_Libros = libros, Prop_Eventos = eventos,
                       Prop_Divulgacion = divulgacion, Prop_Innovacion = innovacion)

    observeEvent(input$agregar_objetivo_especifico, objetivos$agregar())
    observeEvent(input$agregar_articulo, articulos$agregar())
    observeEvent(input$agregar_libro, libros$agregar())
    observeEvent(input$agregar_evento, eventos$agregar())
    observeEvent(input$agregar_divulgacion, divulgacion$agregar())
    observeEvent(input$agregar_innovacion, innovacion$agregar())

    # ─────────────────────────────────────────────
    # OPERACIONALIZACIÓN DE VARIABLES
    # ─────────────────────────────────────────────
    observeEvent(input$agregar_variable_operacionalizacion, {
      variable_editando_id(NULL)
      
      showModal(modalDialog(
        title = "Agregar Variable para Operacionalización",
        size = "l",
        easyClose = FALSE,
        
        fluidRow(
          column(12, textInput(ns("modal_var_variable"), "Variable:*",
                               placeholder = "Nombre de la variable", width = "100%"))
        ),
        fluidRow(
          column(6, textAreaInput(ns("modal_var_def_conceptual"),
                                  "Definición Conceptual:*",
                                  placeholder = "Definición teórica de la variable",
                                  rows = 3, width = "100%")),
          column(6, textAreaInput(ns("modal_var_def_operacional"),
                                  "Definición Operacional:*",
                                  placeholder = "Cómo se medirá operativamente",
                                  rows = 3, width = "100%"))
        ),
        fluidRow(
          column(6, textAreaInput(ns("modal_var_dimensiones"),
                                  "Dimensiones:*",
                                  placeholder = "Dimensiones (una por línea)",
                                  rows = 3, width = "100%")),
          column(6, textAreaInput(ns("modal_var_indicadores"),
                                  "Indicadores:*",
                                  placeholder = "Indicadores (uno por línea)",
                                  rows = 3, width = "100%"))
        ),
        fluidRow(
          column(6, textInput(ns("modal_var_escala"),
                              "Escala de Medición:*",
                              placeholder = "Ej: Nominal, Ordinal, Intervalo, Razón, Likert 1-5",
                              width = "100%")),
          column(6, textInput(ns("modal_var_instrumento"),
                              "Instrumento de Recolección:*",
                              placeholder = "Ej: Cuestionario, Entrevista, Observación, Ficha",
                              width = "100%"))
        ),
        
        footer = tagList(
          actionButton(ns("guardar_variable_operacionalizacion"), "Guardar Variable",
                       class = "btn-success", icon = icon("save")),
          modalButton("Cancelar")
        )
      ))
    })
    
    observeEvent(input$guardar_variable_operacionalizacion, {
      
      if (is.null(input$modal_var_variable) || trimws(input$modal_var_variable) == "") {
        showNotification("Ingrese el nombre de la Variable.", type = "error"); return()
      }
      if (is.null(input$modal_var_def_conceptual) || trimws(input$modal_var_def_conceptual) == "") {
        showNotification("Ingrese la Definición Conceptual.", type = "error"); return()
      }
      if (is.null(input$modal_var_def_operacional) || trimws(input$modal_var_def_operacional) == "") {
        showNotification("Ingrese la Definición Operacional.", type = "error"); return()
      }
      if (is.null(input$modal_var_dimensiones) || trimws(input$modal_var_dimensiones) == "") {
        showNotification("Ingrese las Dimensiones.", type = "error"); return()
      }
      if (is.null(input$modal_var_indicadores) || trimws(input$modal_var_indicadores) == "") {
        showNotification("Ingrese los Indicadores.", type = "error"); return()
      }
      if (is.null(input$modal_var_escala) || trimws(input$modal_var_escala) == "") {
        showNotification("Ingrese la Escala de Medición.", type = "error"); return()
      }
      if (is.null(input$modal_var_instrumento) || trimws(input$modal_var_instrumento) == "") {
        showNotification("Ingrese el Instrumento de Recolección.", type = "error"); return()
      }
      
      nueva_fila <- data.frame(
        Variable               = trimws(input$modal_var_variable),
        DefinicionConceptual   = trimws(input$modal_var_def_conceptual),
        DefinicionOperacional  = trimws(input$modal_var_def_operacional),
        Dimensiones            = trimws(input$modal_var_dimensiones),
        Indicadores            = trimws(input$modal_var_indicadores),
        EscalaMedicion         = trimws(input$modal_var_escala),
        InstrumentoRecoleccion = trimws(input$modal_var_instrumento),
        stringsAsFactors = FALSE
      )
      
      df_actual <- variables_operacionalizacion()
      id_edit <- variable_editando_id()
      
      if (is.null(id_edit)) {
        variables_operacionalizacion(rbind(df_actual, nueva_fila))
        showNotification("Variable agregada correctamente.", type = "message")
      } else {
        df_actual[id_edit, ] <- nueva_fila
        variables_operacionalizacion(df_actual)
        variable_editando_id(NULL)
        showNotification("Variable actualizada correctamente.", type = "message")
      }
      
      removeModal()
    })
    
    output$tabla_operacionalizacion <- renderDT({
      df <- variables_operacionalizacion()
      
      if (is.null(df) || nrow(df) == 0) {
        return(datatable(
          data.frame(Mensaje = "No hay variables registradas. Presione '+ Agregar Variable'."),
          options = list(dom = 't'), rownames = FALSE
        ))
      }
      
      datatable(
        df,
        selection = "single",
        options = list(
          scrollX = TRUE,
          pageLength = 5,
          autoWidth = TRUE,
          columnDefs = list(
            list(width = '150px', targets = 0),
            list(width = '200px', targets = c(1,2,3,4)),
            list(width = '120px', targets = c(5,6))
          )
        ),
        rownames = FALSE,
        colnames = c("Variable", "Definición Conceptual", "Definición Operacional",
                     "Dimensiones", "Indicadores", "Escala de Medición",
                     "Instrumento de Recolección")
      )
    })
    
    observeEvent(input$editar_variable_operacionalizacion, {
      fila_sel <- input$tabla_operacionalizacion_rows_selected
      if (length(fila_sel) == 0) {
        showNotification("Seleccione una variable de la tabla para editar.", type = "warning")
        return()
      }
      
      df <- variables_operacionalizacion()
      if (fila_sel > nrow(df)) return()
      
      variable_editando_id(fila_sel)
      fila <- df[fila_sel, ]
      
      showModal(modalDialog(
        title = "Editar Variable para Operacionalización",
        size = "l",
        easyClose = FALSE,
        
        fluidRow(
          column(12, textInput(ns("modal_var_variable"), "Variable:*",
                               value = fila$Variable, width = "100%"))
        ),
        fluidRow(
          column(6, textAreaInput(ns("modal_var_def_conceptual"), "Definición Conceptual:*",
                                  value = fila$DefinicionConceptual, rows = 3, width = "100%")),
          column(6, textAreaInput(ns("modal_var_def_operacional"), "Definición Operacional:*",
                                  value = fila$DefinicionOperacional, rows = 3, width = "100%"))
        ),
        fluidRow(
          column(6, textAreaInput(ns("modal_var_dimensiones"), "Dimensiones:*",
                                  value = fila$Dimensiones, rows = 3, width = "100%")),
          column(6, textAreaInput(ns("modal_var_indicadores"), "Indicadores:*",
                                  value = fila$Indicadores, rows = 3, width = "100%"))
        ),
        fluidRow(
          column(6, textInput(ns("modal_var_escala"), "Escala de Medición:*",
                              value = fila$EscalaMedicion, width = "100%")),
          column(6, textInput(ns("modal_var_instrumento"), "Instrumento de Recolección:*",
                              value = fila$InstrumentoRecoleccion, width = "100%"))
        ),
        
        footer = tagList(
          actionButton(ns("guardar_variable_operacionalizacion"), "Guardar Cambios",
                       class = "btn-success", icon = icon("save")),
          modalButton("Cancelar")
        )
      ))
    })
    
    observeEvent(input$eliminar_variable_operacionalizacion, {
      fila_sel <- input$tabla_operacionalizacion_rows_selected
      if (length(fila_sel) == 0) {
        showNotification("Seleccione una variable de la tabla para eliminar.", type = "warning")
        return()
      }
      
      df <- variables_operacionalizacion()
      if (fila_sel > nrow(df)) return()
      
      variable_sel <- df$Variable[fila_sel]
      
      showModal(modalDialog(
        title = "Confirmar eliminación",
        tags$div(
          tags$p("¿Eliminar la siguiente variable?"),
          tags$hr(),
          tags$p(strong("Variable:"), variable_sel),
          tags$p(style = "color: #dc3545; font-weight: bold;",
                 "⚠ Esta acción no se puede deshacer.")
        ),
        footer = tagList(
          actionButton(ns("confirmar_eliminar_variable_operacionalizacion"), "Sí, eliminar",
                       class = "btn-danger"),
          modalButton("Cancelar")
        )
      ))
    })
    
    observeEvent(input$confirmar_eliminar_variable_operacionalizacion, {
      fila_sel <- input$tabla_operacionalizacion_rows_selected
      if (length(fila_sel) > 0) {
        df <- variables_operacionalizacion()
        df <- df[-fila_sel, , drop = FALSE]
        variables_operacionalizacion(df)
        removeModal()
        showNotification("Variable eliminada.", type = "warning")
      }
    })
    
    # ─────────────────────────────────────────────
    # VALIDACIÓN
    # ─────────────────────────────────────────────
    validar <- function() {
      isolate({
        err <- c()
        mr <- cfg("textos", "max_palabras_resumen", default = 400)
        n_res <- contar_palabras(input$prop_resumen)
        if (n_res == 0) err <- c(err, "Resumen de la propuesta")
        if (n_res > mr) err <- c(err, sprintf("El resumen tiene %d palabras; el máximo es %d", n_res, mr))
        if (tiene_enlaces(input$prop_resumen)) err <- c(err, "El resumen no debe contener enlaces a sitios web")
        mo <- cfg("textos", "max_palabras_objetivos", default = 400)
        txt_obj <- c(input$prop_objetivo_general, objetivos$leer()$texto)
        n_obj <- sum(vapply(txt_obj %||% "", contar_palabras, 0))
        if (contar_palabras(input$prop_objetivo_general) == 0) err <- c(err, "Objetivo general")
        if (nrow(objetivos$leer()) == 0) err <- c(err, "Al menos un objetivo específico")
        if (n_obj > mo) err <- c(err, sprintf("Los objetivos suman %d palabras; el máximo es %d", n_obj, mo))
        if (any(vapply(txt_obj %||% "", tiene_enlaces, FALSE)))
          err <- c(err, "Los objetivos no deben contener enlaces a sitios web")
        if (identical(input$prop_uso_ia, "SI") && contar_palabras(input$prop_uso_ia_detalle) == 0)
          err <- c(err, "Detalle del uso de inteligencia artificial")
        if (!isTRUE(input$prop_declaracion_acepta)) err <- c(err, "Aceptar la declaración final")
        # Bases v6, secciones 5 y 9
        if (contar_palabras(input$prop_estado_tecnica) == 0)
          err <- c(err, "Estado de la técnica en bases de datos de propiedad intelectual (5.1)")
        art <- articulos$leer()
        n_q <- if (nrow(art)) sum(suppressWarnings(as.numeric(art$cantidad[art$cuartil %in% c("Q1", "Q2")])), na.rm = TRUE) else 0
        min_art <- cfg("productos", "min_articulos_q1q2", default = 2)
        if (n_q < min_art)
          err <- c(err, sprintf("Se requieren al menos %d artículos en revistas Q1 o Q2 (hay %d)", min_art, n_q))
        min_rev <- cfg("productos", "min_revistas_objetivo_por_articulo", default = 2)
        if (nrow(art)) for (k in which(art$cuartil %in% c("Q1", "Q2"))) {
          nrev <- length(partir_objetivos(art$revistas_objetivo[k]))
          cant <- max(1, suppressWarnings(as.numeric(art$cantidad[k])), na.rm = TRUE)
          if (nrev < min_rev * cant)
            err <- c(err, sprintf("Artículos (fila %d): indique al menos %d revistas objetivo Q1/Q2 por artículo (%d en total)",
                                  k, min_rev, min_rev * cant))
        }
        if (nrow(innovacion$leer()) < cfg("productos", "min_resultados_transferibles", default = 1))
          err <- c(err, "Al menos un resultado transferible (Componentes de innovación y transferencia)")
        sin_enlaces <- setdiff(vapply(CAMPOS_PROPUESTA, `[[`, "", "id"), "prop_referencias")
        con <- sin_enlaces[vapply(sin_enlaces, function(k) tiene_enlaces(input[[k]]), FALSE)]
        if (length(con)) err <- c(err, paste("Hay enlaces a sitios web en:", paste(etiqueta_columna(
          vapply(Filter(function(cp) cp$id %in% con, CAMPOS_PROPUESTA), `[[`, "", "columna")), collapse = ", "),
          "(redacte el contenido; los enlaces solo van en Referencias)"))
        err
      })
    }

    # ─────────────────────────────────────────────
    # BOTONES REVISAR / LIMPIAR
    # ─────────────────────────────────────────────
    revisar <- function() {
      e <- validar()
      if (length(e)) showModal(modalDialog(title = "Revise estos campos", tags$ul(lapply(e, tags$li)),
                                           easyClose = TRUE, footer = modalButton("Entendido")))
      else showNotification("Propuesta completa. Presione 'Guardar Proyecto' para conservar los cambios.",
                            type = "message", duration = 5)
    }
    observeEvent(input$guardar_descripcion_propuesta, revisar())
    observeEvent(input$guardar_impacto_propuesta, revisar())
    observeEvent(input$guardar_transferencia_propuesta, revisar())
    observeEvent(input$guardar_cierre_propuesta, revisar())

    confirmar <- function(boton, texto) showModal(modalDialog(
      title = "Confirmar limpieza", texto,
      footer = tagList(actionButton(ns(boton), "Sí, limpiar", class = "btn-danger"), modalButton("Cancelar"))))
    observeEvent(input$limpiar_descripcion_propuesta, confirmar("ok_limpiar_desc", "¿Limpiar la Descripción de la Propuesta?"))
    observeEvent(input$limpiar_impacto_propuesta, confirmar("ok_limpiar_imp", "¿Limpiar el Impacto del Proyecto?"))
    observeEvent(input$limpiar_transferencia_propuesta, confirmar("ok_limpiar_transf", "¿Limpiar la Transferencia de Resultados?"))
    observeEvent(input$limpiar_cierre_propuesta, confirmar("ok_limpiar_cierre", "¿Limpiar la Información de Cierre?"))

    campos_que <- function(patron) Filter(function(cp) grepl(patron, cp$id), CAMPOS_PROPUESTA)
    observeEvent(input$ok_limpiar_desc, {
      escribir_campos(session, campos_que("resumen|palabras|planteamiento|pregunta|marco|factibilidad|objetivo"))
      objetivos$vaciar(); variables_operacionalizacion(VARIABLES_VACIAS)
      removeModal(); showNotification("Descripción limpiada.", type = "warning")
    })
    observeEvent(input$ok_limpiar_imp, {
      escribir_campos(session, campos_que("impacto")); removeModal()
      showNotification("Impacto limpiado.", type = "warning")
    })
    observeEvent(input$ok_limpiar_transf, {
      for (l in RESULTADOS) l$vaciar()
      escribir_campos(session, campos_que("plan_datos")); removeModal()
      showNotification("Transferencia limpiada.", type = "warning")
    })
    observeEvent(input$ok_limpiar_cierre, {
      escribir_campos(session, campos_que("eticas|referencias|uso_ia|declaracion|firma")); removeModal()
      showNotification("Información de cierre limpiada.", type = "warning")
    })

    # ─────────────────────────────────────────────
    # INTERFAZ PARA EL MÓDULO DE REGISTRO
    # ─────────────────────────────────────────────
    recolectar <- function() {
      isolate({
        out <- leer_campos(input, CAMPOS_PROPUESTA)
        objs <- objetivos$leer()
        textos <- if (nrow(objs)) trimws(objs$texto) else character(0)
        textos <- textos[nzchar(textos)]
        out$Prop_ObjetivosEspecificos <- if (length(textos))
          paste(paste0(seq_along(textos), ". ", textos), collapse = "\n\n") else ""
        pad <- c(textos, rep("", 5))[1:5]
        for (k in 1:5) out[[paste0("ObjetivoEspecifico", k)]] <- pad[k]
        out$ObjetivoGeneral <- out$Prop_ObjetivoGeneral
        df_op <- variables_operacionalizacion()
        out$Prop_Operacionalizacion <- if (nrow(df_op)) as.character(
          jsonlite::toJSON(df_op, auto_unbox = TRUE, force = TRUE)) else "[]"
        for (col in names(RESULTADOS)) out[[col]] <- RESULTADOS[[col]]$a_json()
        out
      })
    }

    cargar <- function(p) {
      isolate({
        escribir_campos(session, CAMPOS_PROPUESTA, p)
        objs <- partir_objetivos(valor_col(p, "Prop_ObjetivosEspecificos", ""))
        if (length(objs) == 0)
          objs <- Filter(nzchar, vapply(1:5, function(k)
            as.character(valor_col(p, paste0("ObjetivoEspecifico", k), "")), ""))
        objetivos$cargar(if (length(objs)) data.frame(texto = objs, stringsAsFactors = FALSE) else data.frame())
        df_op <- json_a_df(valor_col(p, "Prop_Operacionalizacion", "[]"))
        variables_operacionalizacion(if (nrow(df_op)) df_op[, intersect(names(VARIABLES_VACIAS), names(df_op)), drop = FALSE]
                                     else VARIABLES_VACIAS)
        for (col in names(RESULTADOS)) RESULTADOS[[col]]$cargar(json_a_df(valor_col(p, col, "[]")))
      })
    }

    limpiar <- function() {
      isolate({
        escribir_campos(session, CAMPOS_PROPUESTA)
        objetivos$vaciar()
        for (l in RESULTADOS) l$vaciar()
        variables_operacionalizacion(VARIABLES_VACIAS)
      })
    }

    objetivos_texto <- function() {
      df <- objetivos$leer()
      if (nrow(df) == 0) return(character(0))
      x <- trimws(df$texto); x[nzchar(x)]
    }

    list(recolectar = recolectar, cargar = cargar, limpiar = limpiar, validar = validar,
         objetivos_texto = objetivos_texto,
         objetivo_general = function() input$prop_objetivo_general %||% "",
         variables_operacionalizacion = variables_operacionalizacion)
  })
}
