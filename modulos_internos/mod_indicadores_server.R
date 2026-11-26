# ============================================================
# MÓDULO: Registro de Indicadores (Server) — sub-pestaña 3.5
# ============================================================
mod_indicadores_server <- function(id, valores) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # ─────────────────────────────────────────────
    # ESTADOS LOCALES
    # ─────────────────────────────────────────────
    modo_edicion_indicador <- reactiveVal(FALSE)
    indicador_editando_id  <- reactiveVal(NULL)
    
    # ─────────────────────────────────────────────
    # INDICADOR: PROYECTO ACTIVO
    # ─────────────────────────────────────────────
    output$proyecto_activo_indicador_ui <- renderUI({
      proyecto_sel <- valores$proyecto_global
      if (is.null(proyecto_sel) || length(proyecto_sel) == 0 ||
          !nzchar(proyecto_sel) ||
          proyecto_sel %in% c("No hay proyectos", "No hay proyectos aprobados")) {
        return(
          tags$div(
            style = "background-color:#fff3cd; color:#856404; padding:10px; border-radius:5px; border-left:4px solid #ffc107; margin-bottom:10px;",
            icon("exclamation-triangle"),
            tags$strong(" No hay un proyecto activo. "),
            "Seleccione un proyecto en la parte superior."
          )
        )
      }
      tags$div(
        style = "background-color:#d4edda; color:#155724; padding:10px; border-radius:5px; border-left:4px solid #28a745; margin-bottom:10px;",
        icon("chart-line"),
        tags$strong(" Proyecto activo: "),
        proyecto_sel
      )
    })
    
    output$modo_edicion_indicador_reg <- renderUI({
      if (isTRUE(modo_edicion_indicador())) {
        tags$div(class = "edit-mode",
                 style = "padding: 10px; margin-bottom: 15px; border-radius: 5px;",
                 icon("edit"), " MODO EDICIÓN - Editando indicador: ",
                 tags$strong(indicador_editando_id()))
      }
    })
    
    # ─────────────────────────────────────────────
    # FACULTAD AUTOCARGADA
    # ─────────────────────────────────────────────
    output$facultad_reg_indicador_ui <- renderUI({
      req(valores$proyecto_global)
      proyecto_sel <- valores$proyecto_global
      if (is.null(proyecto_sel) || length(proyecto_sel) == 0 ||
          proyecto_sel %in% c("", "No hay proyectos", "No hay proyectos aprobados")) {
        return(NULL)
      }
      
      codigo <- trimws(as.character(extraer_codigo(proyecto_sel)[1]))
      p <- valores$proyectos %>% filter(trimws(as.character(Codigo)) == codigo)
      if (nrow(p) == 0) return(NULL)
      
      tags$div(
        style = "background-color:#f8f9fa; padding:10px; border-radius:5px; border-left:4px solid #003366; margin-top:25px;",
        tags$strong("Facultad: "), p$Area[1],
        tags$br(),
        tags$strong("Proyecto: "), p$Titulo[1]
      )
    })
    
    # ─────────────────────────────────────────────
    # SELECTOR DE OUTPUT (output_indicador_sel_ui)
    # ─────────────────────────────────────────────
    output$output_indicador_sel_ui <- renderUI({
      proyecto_sel <- valores$proyecto_global
      
      if (is.null(proyecto_sel) || length(proyecto_sel) == 0 ||
          proyecto_sel %in% c("", "No hay proyectos", "No hay proyectos aprobados")) {
        return(selectInput(
          ns("output_indicador_sel"),
          "Producto/entregable (origen del medio de verificación):",
          choices = c("Seleccione un proyecto primero" = ""),
          width = "100%"
        ))
      }
      
      codigo_sel <- trimws(as.character(extraer_codigo(proyecto_sel)[1]))
      titulo_sel <- trimws(extraer_titulo_selector(proyecto_sel))
      
      df <- valores$outputs_proyecto
      
      if (is.null(df) || nrow(df) == 0) {
        return(selectInput(
          ns("output_indicador_sel"),
          "Producto/entregable (origen del medio de verificación):",
          choices = c("Este proyecto no tiene productos/entregables registrados en 'Objetivos y Meta'" = ""),
          width = "100%"
        ))
      }
      
      df <- df %>%
        filter(
          trimws(as.character(Proyecto)) == codigo_sel |
            trimws(as.character(Proyecto)) == titulo_sel
        )
      
      if (nrow(df) == 0) {
        return(selectInput(
          ns("output_indicador_sel"),
          "Producto/entregable (origen del medio de verificación):",
          choices = c("Este proyecto no tiene productos/entregables registrados en 'Objetivos y Meta'" = ""),
          width = "100%"
        ))
      }
      
      df <- df %>% arrange(NumeroOE, NumeroOutput)
      
      opciones <- setNames(
        df$ID,
        paste0("OE ", df$NumeroOE, " | Out ", df$NumeroOutput, " - ", df$Output)
      )
      
      sel_actual <- isolate(input$output_indicador_sel)
      if (is.null(sel_actual) || !nzchar(sel_actual) ||
          !sel_actual %in% unname(opciones)) {
        sel_actual <- unname(opciones)[1]
      }
      
      selectInput(
        ns("output_indicador_sel"),
        "Producto/entregable (origen del medio de verificación):",
        choices  = c("Seleccione un producto/entregable..." = "", opciones),
        selected = sel_actual,
        width    = "100%"
      )
    })
    
    # ─────────────────────────────────────────────
    # AUTOCOMPLETAR NOMBRE DEL INDICADOR CON EL MV
    # ─────────────────────────────────────────────
    observeEvent(input$output_indicador_sel, {
      output_id <- as.character(input$output_indicador_sel)
      if (is.null(output_id) || !nzchar(output_id)) return()
      
      out_row <- valores$outputs_proyecto %>%
        filter(trimws(as.character(ID)) == trimws(output_id))
      
      if (nrow(out_row) == 0) return()
      
      mv <- trimws(as.character(out_row$MV_Output[1]))
      
      if (is.na(mv) || mv == "") {
        showNotification(
          "El producto/entregable seleccionado no tiene medio de verificación registrado. Escríbalo manualmente.",
          type = "warning", duration = 4
        )
        return()
      }
      
      updateTextInput(session, "nombre_indicador_reg", value = mv)
    }, ignoreInit = TRUE)
    
    # ─────────────────────────────────────────────
    # LIMPIAR FORMULARIO
    # ─────────────────────────────────────────────
    limpiar_form_indicador_reg <- function() {
      updateTextInput(session, "nombre_indicador_reg", value = "")
      updateSelectInput(session, "output_indicador_sel", selected = "")
      updateTextInput(session, "periodo_indicador_reg", value = "")
      updateTextInput(session, "responsable_indicador_reg", value = "")
      updateSelectInput(session, "frecuencia_medicion_reg", selected = toupper(ADJ_PERIODO))
      updateSelectInput(session, "unidad_medida_reg", selected = "Porcentaje (%)")
      updateNumericInput(session, "meta_anual_reg", value = 0)
      updateNumericInput(session, "limite_superior_reg", value = 0)
      updateNumericInput(session, "limite_inferior_reg", value = 0)
      updateTextAreaInput(session, "forma_calculo_reg", value = "")
      updateTextAreaInput(session, "medio_verificacion_reg", value = "")
      updateNumericInput(session, "t1_plan_reg", value = 0)
      updateNumericInput(session, "t2_plan_reg", value = 0)
      updateNumericInput(session, "t3_plan_reg", value = 0)
      updateNumericInput(session, "t4_plan_reg", value = 0)
      updateTextAreaInput(session, "t1_obs_reg", value = "")
      updateTextAreaInput(session, "t2_obs_reg", value = "")
      updateTextAreaInput(session, "t3_obs_reg", value = "")
      updateTextAreaInput(session, "t4_obs_reg", value = "")
      modo_edicion_indicador(FALSE)
      indicador_editando_id(NULL)
    }
    
    # ─────────────────────────────────────────────
    # GUARDAR NUEVO INDICADOR
    # ─────────────────────────────────────────────
    observeEvent(input$guardar_indicador_reg, {
      
      if (is.null(valores$proyecto_global) ||
          length(valores$proyecto_global) == 0 ||
          !nzchar(valores$proyecto_global) ||
          valores$proyecto_global %in% c("No hay proyectos", "No hay proyectos aprobados")) {
        showModal(modalDialog(title = "Error", "Seleccione un proyecto.", easyClose = TRUE))
        return()
      }
      
      nombre_proyecto <- extraer_titulo_selector(valores$proyecto_global)
      
      if (is.na(nombre_proyecto) || !nzchar(nombre_proyecto) || nombre_proyecto == "-") {
        showModal(modalDialog(
          title = "Error",
          "No se pudo identificar el nombre del proyecto seleccionado.",
          easyClose = TRUE
        ))
        return()
      }
      
      p <- valores$proyectos %>% filter(trimws(as.character(Titulo)) == nombre_proyecto)
      if (nrow(p) == 0) {
        showModal(modalDialog(
          title = "Error",
          paste0("El proyecto '", nombre_proyecto, "' no existe en la base."),
          easyClose = TRUE
        ))
        return()
      }
      facultad <- p$Area[1]
      
      if (is.null(input$nombre_indicador_reg) ||
          trimws(input$nombre_indicador_reg) == "") {
        showModal(modalDialog(title = "Error",
                              "Ingrese el nombre del indicador.",
                              easyClose = TRUE))
        return()
      }
      
      nuevo <- data.frame(
        ID         = generar_id("IND"),
        Proyecto   = nombre_proyecto,
        Facultad   = facultad,
        OutputID   = input$output_indicador_sel %||% "",
        Indicador  = trimws(input$nombre_indicador_reg),
        Periodo    = input$periodo_indicador_reg %||% "",
        Responsable= input$responsable_indicador_reg %||% "",
        FrecuenciaMedicion = input$frecuencia_medicion_reg %||% toupper(ADJ_PERIODO),
        UnidadMedida     = input$unidad_medida_reg %||% "",
        MetaAnual        = as.numeric(input$meta_anual_reg) %||% 0,
        LimiteSuperior   = as.numeric(input$limite_superior_reg) %||% 0,
        LimiteInferior   = as.numeric(input$limite_inferior_reg) %||% 0,
        FormaCalculo     = input$forma_calculo_reg %||% "",
        MedioVerificacion= input$medio_verificacion_reg %||% "",
        Anio       = as.integer(format(Sys.Date(), "%Y")),
        T1_Plan = as.numeric(input$t1_plan_reg) %||% 0, T1_Ejec = 0, T1_Obs = input$t1_obs_reg %||% "",
        T2_Plan = as.numeric(input$t2_plan_reg) %||% 0, T2_Ejec = 0, T2_Obs = input$t2_obs_reg %||% "",
        T3_Plan = as.numeric(input$t3_plan_reg) %||% 0, T3_Ejec = 0, T3_Obs = input$t3_obs_reg %||% "",
        T4_Plan = as.numeric(input$t4_plan_reg) %||% 0, T4_Ejec = 0, T4_Obs = input$t4_obs_reg %||% "",
        FechaRegistro = as.character(Sys.time()),
        stringsAsFactors = FALSE
      )
      
      if (nrow(valores$indicadores) > 0) {
        for (col in setdiff(names(valores$indicadores), names(nuevo))) {
          nuevo[[col]] <- NA
        }
        nuevo <- nuevo[, names(valores$indicadores), drop = FALSE]
        valores$indicadores <- rbind(valores$indicadores, nuevo)
      } else {
        valores$indicadores <- nuevo
      }
      guardar_tabla("indicadores", valores$indicadores)
      
      limpiar_form_indicador_reg()
      showModal(modalDialog(
        title = "Éxito",
        paste0("Indicador registrado para el proyecto: ", nombre_proyecto),
        easyClose = TRUE
      ))
    })
    
    # ─────────────────────────────────────────────
    # CARGAR INDICADOR PARA EDITAR
    # ─────────────────────────────────────────────
    observeEvent(input$tabla_indicadores_registro_rows_selected, {
      fila_sel <- input$tabla_indicadores_registro_rows_selected
      if (length(fila_sel) == 0 || nrow(valores$indicadores) == 0) return()
      if (fila_sel > nrow(valores$indicadores)) return()
      
      # Necesitamos el ID real porque la tabla puede estar filtrada
      df_filtrado <- valores$indicadores
      proyecto_txt <- valores$proyecto_global
      if (!is.null(proyecto_txt) && length(proyecto_txt) > 0 && nzchar(proyecto_txt) &&
          !proyecto_txt %in% c("No hay proyectos", "No hay proyectos aprobados")) {
        nombre_sel <- extraer_titulo_selector(proyecto_txt)
        if (!is.na(nombre_sel) && nzchar(nombre_sel)) {
          df_filtrado <- df_filtrado %>% filter(trimws(as.character(Proyecto)) == trimws(nombre_sel))
        }
      }
      
      if (fila_sel > nrow(df_filtrado)) return()
      ind <- df_filtrado[fila_sel, , drop = FALSE]
      
      modo_edicion_indicador(TRUE)
      indicador_editando_id(ind$ID[1])
      
      updateTextInput(session, "nombre_indicador_reg", value = ind$Indicador[1] %||% "")
      updateTextInput(session, "periodo_indicador_reg", value = ind$Periodo[1] %||% "")
      updateTextInput(session, "responsable_indicador_reg", value = ind$Responsable[1] %||% "")
      updateSelectInput(session, "frecuencia_medicion_reg",
                        selected = ind$FrecuenciaMedicion[1] %||% toupper(ADJ_PERIODO))
      updateSelectInput(session, "unidad_medida_reg",
                        selected = ind$UnidadMedida[1] %||% "Porcentaje (%)")
      updateNumericInput(session, "meta_anual_reg", value = as.numeric(ind$MetaAnual[1]) %||% 0)
      updateNumericInput(session, "limite_superior_reg", value = as.numeric(ind$LimiteSuperior[1]) %||% 0)
      updateNumericInput(session, "limite_inferior_reg", value = as.numeric(ind$LimiteInferior[1]) %||% 0)
      updateTextAreaInput(session, "forma_calculo_reg", value = ind$FormaCalculo[1] %||% "")
      updateTextAreaInput(session, "medio_verificacion_reg", value = ind$MedioVerificacion[1] %||% "")
      updateNumericInput(session, "t1_plan_reg", value = as.numeric(ind$T1_Plan[1]) %||% 0)
      updateNumericInput(session, "t2_plan_reg", value = as.numeric(ind$T2_Plan[1]) %||% 0)
      updateNumericInput(session, "t3_plan_reg", value = as.numeric(ind$T3_Plan[1]) %||% 0)
      updateNumericInput(session, "t4_plan_reg", value = as.numeric(ind$T4_Plan[1]) %||% 0)
      updateTextAreaInput(session, "t1_obs_reg", value = ind$T1_Obs[1] %||% "")
      updateTextAreaInput(session, "t2_obs_reg", value = ind$T2_Obs[1] %||% "")
      updateTextAreaInput(session, "t3_obs_reg", value = ind$T3_Obs[1] %||% "")
      updateTextAreaInput(session, "t4_obs_reg", value = ind$T4_Obs[1] %||% "")
      
      if ("OutputID" %in% names(ind) && !is.na(ind$OutputID[1]) && nzchar(ind$OutputID[1])) {
        shinyjs::delay(300, {
          updateSelectInput(session, "output_indicador_sel", selected = ind$OutputID[1])
        })
      }
      
      showNotification("Indicador cargado para edición", type = "warning")
    })
    
    # ─────────────────────────────────────────────
    # ACTUALIZAR INDICADOR
    # ─────────────────────────────────────────────
    observeEvent(input$actualizar_indicador_reg, {
      if (!isTRUE(modo_edicion_indicador()) || is.null(indicador_editando_id())) {
        showModal(modalDialog(title = "Error",
                              "No hay indicador en edición. Seleccione uno de la tabla.",
                              easyClose = TRUE))
        return()
      }
      
      idx <- which(valores$indicadores$ID == indicador_editando_id())
      if (length(idx) == 0) {
        showModal(modalDialog(title = "Error",
                              "No se encontró el indicador.",
                              easyClose = TRUE))
        limpiar_form_indicador_reg()
        return()
      }
      
      nombre_proyecto <- extraer_titulo_selector(valores$proyecto_global)
      
      p <- valores$proyectos %>% filter(trimws(as.character(Titulo)) == nombre_proyecto)
      facultad <- if (nrow(p) > 0) p$Area[1] else valores$indicadores$Facultad[idx]
      
      if (is.null(input$nombre_indicador_reg) ||
          trimws(input$nombre_indicador_reg) == "") {
        showModal(modalDialog(title = "Error",
                              "Ingrese el nombre del indicador.",
                              easyClose = TRUE))
        return()
      }
      
      valores$indicadores[idx, "Proyecto"]           <- nombre_proyecto
      valores$indicadores[idx, "Facultad"]           <- facultad
      valores$indicadores[idx, "OutputID"]           <- input$output_indicador_sel %||% ""
      valores$indicadores[idx, "Indicador"]          <- trimws(input$nombre_indicador_reg)
      valores$indicadores[idx, "Periodo"]            <- input$periodo_indicador_reg %||% ""
      valores$indicadores[idx, "Responsable"]        <- input$responsable_indicador_reg %||% ""
      valores$indicadores[idx, "FrecuenciaMedicion"] <- input$frecuencia_medicion_reg %||% toupper(ADJ_PERIODO)
      valores$indicadores[idx, "UnidadMedida"]       <- input$unidad_medida_reg %||% ""
      valores$indicadores[idx, "MetaAnual"]          <- as.numeric(input$meta_anual_reg) %||% 0
      valores$indicadores[idx, "LimiteSuperior"]     <- as.numeric(input$limite_superior_reg) %||% 0
      valores$indicadores[idx, "LimiteInferior"]     <- as.numeric(input$limite_inferior_reg) %||% 0
      valores$indicadores[idx, "FormaCalculo"]       <- input$forma_calculo_reg %||% ""
      valores$indicadores[idx, "MedioVerificacion"]  <- input$medio_verificacion_reg %||% ""
      valores$indicadores[idx, "T1_Plan"] <- as.numeric(input$t1_plan_reg) %||% 0
      valores$indicadores[idx, "T2_Plan"] <- as.numeric(input$t2_plan_reg) %||% 0
      valores$indicadores[idx, "T3_Plan"] <- as.numeric(input$t3_plan_reg) %||% 0
      valores$indicadores[idx, "T4_Plan"] <- as.numeric(input$t4_plan_reg) %||% 0
      valores$indicadores[idx, "T1_Obs"]  <- input$t1_obs_reg %||% ""
      valores$indicadores[idx, "T2_Obs"]  <- input$t2_obs_reg %||% ""
      valores$indicadores[idx, "T3_Obs"]  <- input$t3_obs_reg %||% ""
      valores$indicadores[idx, "T4_Obs"]  <- input$t4_obs_reg %||% ""
      
      guardar_tabla("indicadores", valores$indicadores)
      limpiar_form_indicador_reg()
      showModal(modalDialog(title = "Éxito", "Indicador actualizado.", easyClose = TRUE))
    })
    
    # ─────────────────────────────────────────────
    # ELIMINAR INDICADOR
    # ─────────────────────────────────────────────
    observeEvent(input$eliminar_indicador_reg, {
      if (!isTRUE(modo_edicion_indicador()) || is.null(indicador_editando_id())) {
        showModal(modalDialog(title = "Advertencia",
                              "Seleccione un indicador de la tabla para eliminar.",
                              easyClose = TRUE))
        return()
      }
      showModal(modalDialog(
        title = "Confirmar eliminación",
        tags$div(
          tags$p("¿Eliminar este indicador?"),
          tags$hr(),
          tags$p(strong("Indicador:"), input$nombre_indicador_reg),
          tags$p(style = "color:#dc3545;font-weight:bold;",
                 "⚠ Esta acción no se puede deshacer.")
        ),
        footer = tagList(
          actionButton(ns("confirmar_eliminar_indicador_reg"), "Sí, eliminar", class = "btn-danger"),
          modalButton("Cancelar")
        )
      ))
    })
    
    observeEvent(input$confirmar_eliminar_indicador_reg, {
      idx <- which(valores$indicadores$ID == indicador_editando_id())
      if (length(idx) > 0) {
        valores$indicadores <- valores$indicadores[-idx, , drop = FALSE]
        guardar_tabla("indicadores", valores$indicadores)
      }
      removeModal()
      limpiar_form_indicador_reg()
      showNotification("Indicador eliminado.", type = "warning")
    })
    
    observeEvent(input$limpiar_indicador_reg, {
      limpiar_form_indicador_reg()
      showNotification("Formulario limpiado.", type = "default")
    })
    
    # ─────────────────────────────────────────────
    # TABLA DE INDICADORES
    # ─────────────────────────────────────────────
    output$tabla_indicadores_registro <- renderDT({
      tryCatch({
        df <- valores$indicadores
        if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) {
          return(datatable(
            data.frame(Mensaje = "No hay indicadores registrados"),
            options = list(dom = 't'), rownames = FALSE
          ))
        }
        
        cols_requeridas <- c(
          "Proyecto", "OutputID", "Indicador", "Periodo", "Responsable",
          "FrecuenciaMedicion", "UnidadMedida", "MetaAnual",
          "LimiteInferior", "LimiteSuperior",
          paste0("T", seq_len(N_PERIODOS_ANIO), "_Plan")
        )
        for (col in cols_requeridas) {
          if (!col %in% names(df)) df[[col]] <- NA
        }
        
        df$Proyecto <- ifelse(
          is.na(df$Proyecto) | trimws(as.character(df$Proyecto)) == "",
          "(Sin proyecto)",
          as.character(df$Proyecto)
        )
        
        proyecto_txt <- valores$proyecto_global
        if (!is.null(proyecto_txt) && length(proyecto_txt) > 0 && nzchar(proyecto_txt) &&
            !proyecto_txt %in% c("No hay proyectos", "No hay proyectos aprobados")) {
          
          nombre_sel <- extraer_titulo_selector(proyecto_txt)
          if (!is.na(nombre_sel) && nzchar(nombre_sel)) {
            df <- df[trimws(df$Proyecto) == nombre_sel, , drop = FALSE]
          }
        }
        
        if (nrow(df) == 0) {
          return(datatable(
            data.frame(Mensaje = "No hay indicadores para este proyecto"),
            options = list(dom = 't'), rownames = FALSE
          ))
        }
        
        outs <- valores$outputs_proyecto
        if (!is.null(outs) && nrow(outs) > 0 && "ID" %in% names(outs)) {
          outs_ref <- outs %>%
            mutate(
              OutputEtiqueta = paste0(
                "Producto/entregable ", NumeroOutput,
                ifelse(!is.na(Output) & nzchar(trimws(Output)),
                       paste0(" - ", trimws(Output)), "")
              )
            ) %>%
            select(ID, OutputEtiqueta)
          
          df <- df %>%
            left_join(outs_ref, by = c("OutputID" = "ID")) %>%
            mutate(
              OutputEtiqueta = ifelse(
                is.na(OutputEtiqueta) | !nzchar(trimws(OutputEtiqueta)),
                "(Sin producto/entregable asignado)",
                OutputEtiqueta
              )
            )
        } else {
          df$OutputEtiqueta <- "(Sin producto/entregable asignado)"
        }
        
        cols_mostrar <- c(
          "Proyecto", "OutputEtiqueta", "Indicador", "Periodo", "Responsable",
          "FrecuenciaMedicion", "UnidadMedida", "MetaAnual",
          "LimiteInferior", "LimiteSuperior",
          paste0("T", seq_len(N_PERIODOS_ANIO), "_Plan")
        )
        df_out <- df[, cols_mostrar, drop = FALSE]
        
        dt <- datatable(
          df_out,
          selection = "single",
          options   = list(scrollX = TRUE, pageLength = 5),
          rownames  = FALSE,
          colnames  = c("Proyecto", "Output", "Indicador", "Período",
                        "Responsable", "Frec. Medición", "Unidad", "Meta Anual",
                        "Lím. Inferior", "Lím. Superior",
                        paste(abrev_periodo(seq_len(N_PERIODOS_ANIO)), "Plan"))
        )
        
        cols_num <- c("MetaAnual","LimiteInferior","LimiteSuperior",
                      paste0("T", seq_len(N_PERIODOS_ANIO), "_Plan"))
        cols_num_existen <- cols_num[cols_num %in% names(df_out)]
        if (length(cols_num_existen) > 0) {
          dt <- dt %>% formatRound(cols_num_existen, 2)
        }
        
        dt
        
      }, error = function(e) {
        datatable(
          data.frame(Mensaje = paste("Error al mostrar indicadores:", e$message)),
          options = list(dom = 't'), rownames = FALSE
        )
      })
    })
    
    # ─────────────────────────────────────────────
    # DEVOLVER AL MÓDULO PADRE
    # ─────────────────────────────────────────────
    return(list(
      modo_edicion_indicador = modo_edicion_indicador,
      indicador_editando_id = indicador_editando_id
    ))
  })
}