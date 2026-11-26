# ============================================================
# MÓDULO: Cronograma (Server) — sub-pestaña 3.2
# ============================================================
mod_cronograma_server <- function(id, valores) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # ─────────────────────────────────────────────
    # ESTADOS LOCALES
    # ─────────────────────────────────────────────
    modo_edicion_cronograma <- reactiveVal(FALSE)
    cronograma_editando_id  <- reactiveVal(NULL)
    cronograma_display      <- reactiveVal(NULL)
    fila_cronograma_a_eliminar <- reactiveVal(NULL)
    resultado_editando      <- reactiveVal(NULL)
    
    meses <- c("ene","feb","mar","abr","may","jun","jul","ago","sep","oct","nov","dic")
    
    # ─────────────────────────────────────────────
    # INDICADOR: PROYECTO ACTIVO
    # ─────────────────────────────────────────────
    output$proyecto_activo_cronograma_ui <- renderUI({
      proyecto_sel <- valores$proyecto_global
      if (is.null(proyecto_sel) || length(proyecto_sel) == 0 ||
          !nzchar(proyecto_sel) ||
          proyecto_sel %in% c("No hay proyectos", "No hay proyectos aprobados")) {
        return(
          tags$div(
            style = "background-color:#fff3cd; color:#856404; padding:10px; border-radius:5px; border-left:4px solid #ffc107; margin-bottom:10px;",
            icon("exclamation-triangle"),
            tags$strong(" No hay un proyecto activo. "),
            "Seleccione un proyecto en la parte superior (Proyecto Activo)."
          )
        )
      }
      tags$div(
        style = "background-color:#d4edda; color:#155724; padding:10px; border-radius:5px; border-left:4px solid #28a745; margin-bottom:10px;",
        icon("calendar"),
        tags$strong(" Proyecto activo: "),
        proyecto_sel
      )
    })
    
    output$modo_edicion_cronograma_indicador <- renderUI({
      if (isTRUE(modo_edicion_cronograma())) {
        tags$div(class = "edit-mode", style = "padding:10px; margin-bottom:15px; border-radius:5px;",
                 icon("edit"), " MODO EDICIÓN - Editando actividad del cronograma")
      }
    })
    
    # ─────────────────────────────────────────────
    # INDICADOR: SUMA DE PESOS
    # ─────────────────────────────────────────────
    output$indicador_suma_pesos <- renderUI({
      proyecto_sel <- valores$proyecto_global
      
      if (is.null(proyecto_sel) || length(proyecto_sel) == 0 ||
          proyecto_sel %in% c("", "No hay proyectos", "No hay proyectos aprobados")) {
        return(tags$div(
          style = "background-color: #6c757d; color: white; padding: 10px; border-radius: 5px; text-align: center; font-weight: bold;",
          "Seleccione un proyecto para ver la suma de pesos."
        ))
      }
      
      if (is.null(valores$cronograma) ||
          nrow(valores$cronograma) == 0 ||
          !"DescripcionProyecto" %in% names(valores$cronograma)) {
        return(tags$div(
          style = "background-color: #dc3545; color: white; padding: 10px; border-radius: 5px; text-align: center; font-weight: bold;",
          "No hay actividades en el cronograma."
        ))
      }
      
      actividades_proyecto <- valores$cronograma %>%
        filter(trimws(DescripcionProyecto) == trimws(proyecto_sel))
      
      suma <- round(sum(as.numeric(actividades_proyecto$PesoActividad), na.rm = TRUE), 1)
      if (is.na(suma)) suma <- 0
      
      if (suma >= 99.9) {
        color <- "#28a745"
        mensaje <- "¡Suma de pesos completada al 100%!"
        suma <- 100
      } else if (suma == 0) {
        color <- "#6c757d"
        mensaje <- "Aún no hay actividades registradas (0%)"
      } else {
        color <- "#dc3545"
        faltante <- round(100 - suma, 1)
        mensaje <- paste0("Falta ", faltante, "% para completar el 100%")
      }
      
      tags$div(
        style = paste0("background-color:", color, "; color: white; padding: 10px; border-radius: 5px; text-align: center; font-weight: bold;"),
        tags$div(style = "font-size: 24px;", paste0(suma, "%")),
        tags$div(mensaje)
      )
    })
    
    # ─────────────────────────────────────────────
    # INDICADOR: TOTAL GESTIÓN (en vivo)
    # ─────────────────────────────────────────────
    output$indicador_total_gestion <- renderUI({
      total <- sum(
        input$ene_act, input$feb_act, input$mar_act, input$abr_act,
        input$may_act, input$jun_act, input$jul_act, input$ago_act,
        input$sep_act, input$oct_act, input$nov_act, input$dic_act,
        na.rm = TRUE
      )
      
      if (abs(total - 100) < 0.01) {
        color <- "#28a745"
        mensaje <- "¡Distribución correcta (100%)!"
      } else {
        color <- "#dc3545"
        mensaje <- paste0("Total: ", round(total, 1), "% - Debe sumar 100%")
      }
      
      tags$div(
        style = paste0("background-color:", color, "; color: white; padding: 8px; border-radius: 5px; text-align: center; font-weight: bold;"),
        mensaje
      )
    })
    
    # ─────────────────────────────────────────────
    # SELECTOR DE OUTPUT
    # ─────────────────────────────────────────────
    output$resultado_ui <- renderUI({
      req(valores$proyecto_global)
      proyecto_sel <- as.character(valores$proyecto_global)
      
      if (proyecto_sel == "" ||
          proyecto_sel %in% c("No hay proyectos", "No hay proyectos aprobados")) {
        return(selectInput(
          ns("resultado_cronograma"),
          "Producto/entregable:",
          choices = c("Seleccione un proyecto primero" = ""),
          width = "100%"
        ))
      }
      
      codigo_sel <- trimws(as.character(extraer_codigo(proyecto_sel)[1]))
      titulo_sel <- trimws(extraer_titulo_selector(proyecto_sel))
      
      df <- valores$outputs_proyecto
      
      if (is.null(df) || nrow(df) == 0) {
        return(selectInput(
          ns("resultado_cronograma"),
          "Producto/entregable:",
          choices = c("Este proyecto no tiene productos/entregables registrados en Objetivos y Meta" = ""),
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
          ns("resultado_cronograma"),
          "Producto/entregable:",
          choices = c("Este proyecto no tiene productos/entregables registrados en Objetivos y Meta" = ""),
          width = "100%"
        ))
      }
      
      df <- df %>% arrange(NumeroOE, NumeroOutput)
      
      opciones <- setNames(
        df$ID,
        paste0("OE ", df$NumeroOE, " | Out ", df$NumeroOutput, " - ", df$Output)
      )
      
      sel_actual <- isolate(input$resultado_cronograma)
      if (is.null(sel_actual) || !nzchar(sel_actual) ||
          !sel_actual %in% unname(opciones)) {
        sel_actual <- unname(opciones)[1]
      }
      
      selectInput(
        ns("resultado_cronograma"),
        "Producto/entregable:",
        choices = opciones,
        selected = sel_actual,
        width = "100%"
      )
    })
    
    # ─────────────────────────────────────────────
    # AGREGAR ACTIVIDAD
    # ─────────────────────────────────────────────
    observeEvent(input$agregar_actividad_cronograma, {
      
      if (is.null(valores$proyecto_global) ||
          valores$proyecto_global == "" ||
          valores$proyecto_global == "No hay proyectos") {
        showModal(modalDialog(
          title = "Error", "Seleccione un proyecto.", easyClose = TRUE
        ))
        return()
      }
      
      if (is.null(input$resultado_cronograma) ||
          length(input$resultado_cronograma) == 0 ||
          trimws(as.character(input$resultado_cronograma)) == "") {
        showModal(modalDialog(
          title = "Error",
          "Seleccione el producto/entregable al que pertenece esta actividad.",
          easyClose = TRUE
        ))
        return()
      }
      
      if (is.null(input$actividades_output) ||
          trimws(input$actividades_output) == "") {
        showModal(modalDialog(
          title = "Error", "Complete el campo 'Actividades'.", easyClose = TRUE
        ))
        return()
      }
      
      proyecto_desc   <- as.character(valores$proyecto_global)
      codigo_proyecto <- trimws(as.character(extraer_codigo(proyecto_desc)[1]))
      
      output_id <- trimws(as.character(input$resultado_cronograma))
      
      if (is.na(output_id) || !nzchar(output_id)) {
        showModal(modalDialog(
          title = "Error",
          "El producto/entregable seleccionado no es válido. Vuelva a seleccionarlo.",
          easyClose = TRUE
        ))
        return()
      }
      
      out_row <- valores$outputs_proyecto %>%
        filter(trimws(as.character(ID)) == output_id)
      
      if (nrow(out_row) == 0) {
        showModal(modalDialog(
          title = "Error",
          paste0("El producto/entregable seleccionado no existe en la base (ID: '",
                 output_id, "'). Vuelva a cargar el proyecto."),
          easyClose = TRUE
        ))
        return()
      }
      
      out_row <- out_row[1, , drop = FALSE]
      numero_output      <- as.integer(out_row$NumeroOutput[1])
      descripcion_output <- trimws(as.character(out_row$Output[1]))
      
      # Distribución mensual
      total_mensual <- sum(
        sapply(meses, function(m) input[[paste0(m, "_act")]]),
        na.rm = TRUE
      )
      
      if (abs(total_mensual - 100) > 0.01) {
        showModal(modalDialog(
          title = "Advertencia",
          paste0("La distribución mensual del avance suma ",
                 total_mensual, "%. Debe ser exactamente 100%."),
          easyClose = TRUE,
          footer = modalButton("Entendido")
        ))
        return()
      }
      
      # Estructura del cronograma
      if (nrow(valores$cronograma) == 0 ||
          length(names(valores$cronograma)) == 0) {
        columnas_cronograma <- c(
          "ID", "DescripcionProyecto", "OutputID", "NumeroOutput", "Output",
          "NumeroActividad", "ActividadesOutput", "PesoActividad", "Requisitos",
          "Responsables", "FechaInicio", "FechaFin",
          "Ene_Gestion","Feb_Gestion","Mar_Gestion","Abr_Gestion","May_Gestion","Jun_Gestion",
          "Jul_Gestion","Ago_Gestion","Sep_Gestion","Oct_Gestion","Nov_Gestion","Dic_Gestion",
          "Total_Gestion", "OrigenFondos", "PartidaPresupuestaria",
          "Total_Presupuesto", "FechaRegistro"
        )
        valores$cronograma <- data.frame(
          matrix(ncol = length(columnas_cronograma), nrow = 0)
        )
        colnames(valores$cronograma) <- columnas_cronograma
      }
      
      nueva_lista <- list(
        ID                    = generar_id("C"),
        DescripcionProyecto   = proyecto_desc,
        OutputID              = output_id,
        NumeroOutput          = numero_output,
        Output                = descripcion_output,
        NumeroActividad       = as.integer(input$numero_actividad),
        ActividadesOutput     = input$actividades_output,
        PesoActividad         = as.numeric(input$peso_actividad),
        Requisitos            = input$requisitos_mverificacion,
        Responsables          = input$responsables_actividad,
        FechaInicio           = as.character(input$fecha_inicio_act),
        FechaFin              = as.character(input$fecha_fin_act),
        Ene_Gestion           = input$ene_act,
        Feb_Gestion           = input$feb_act,
        Mar_Gestion           = input$mar_act,
        Abr_Gestion           = input$abr_act,
        May_Gestion           = input$may_act,
        Jun_Gestion           = input$jun_act,
        Jul_Gestion           = input$jul_act,
        Ago_Gestion           = input$ago_act,
        Sep_Gestion           = input$sep_act,
        Oct_Gestion           = input$oct_act,
        Nov_Gestion           = input$nov_act,
        Dic_Gestion           = input$dic_act,
        Total_Gestion         = total_mensual,
        OrigenFondos          = NA_character_,
        PartidaPresupuestaria = NA_character_,
        Total_Presupuesto     = input$presupuesto_planificado_actividad,
        FechaRegistro         = as.character(Sys.time())
      )
      
      nueva <- as.data.frame(nueva_lista, stringsAsFactors = FALSE)
      
      if (is.null(valores$cronograma) || nrow(valores$cronograma) == 0) {
        valores$cronograma <- nueva
      } else {
        for (col in setdiff(names(nueva), names(valores$cronograma))) {
          valores$cronograma[[col]] <- NA
        }
        for (col in setdiff(names(valores$cronograma), names(nueva))) {
          nueva[[col]] <- NA
        }
        nueva <- nueva[, names(valores$cronograma), drop = FALSE]
        valores$cronograma <- rbind(valores$cronograma, nueva)
      }
      
      guardar_tabla("cronograma", valores$cronograma)
      
      showNotification(
        paste("Actividad agregada al proyecto", codigo_proyecto,
              "— producto/entregable", numero_output),
        type = "message"
      )
    })
    
    # ─────────────────────────────────────────────
    # EDITAR ACTIVIDAD (cargar)
    # ─────────────────────────────────────────────
    observeEvent(input$modo_edicion_cronograma, {
      fila_sel <- input$tabla_cronograma_rows_selected
      if (length(fila_sel) == 0) {
        showModal(modalDialog(title = "Seleccionar actividad",
                              "Seleccione una actividad.", easyClose = TRUE))
        return()
      }
      
      display_df <- cronograma_display()
      if (is.null(display_df) || fila_sel > nrow(display_df)) {
        showModal(modalDialog(title = "Error",
                              "No se pudo identificar la actividad.", easyClose = TRUE))
        return()
      }
      
      act_id <- display_df$ID[fila_sel]
      act <- valores$cronograma[valores$cronograma$ID == act_id, , drop = FALSE]
      
      if (nrow(act) == 0) {
        showModal(modalDialog(title = "Error", "La actividad ya no existe.", easyClose = TRUE))
        return()
      }
      
      modo_edicion_cronograma(TRUE)
      cronograma_editando_id(act$ID[1])
      
      if ("OutputID" %in% names(act) && !is.na(act$OutputID[1])) {
        updateSelectInput(session, "resultado_cronograma", selected = act$OutputID[1])
      } else {
        codigo_tmp <- trimws(as.character(extraer_codigo(act$DescripcionProyecto[1])[1]))
        match_out <- valores$outputs_proyecto %>%
          filter(trimws(as.character(Proyecto)) == codigo_tmp,
                 NumeroOutput == act$NumeroOutput[1])
        if (nrow(match_out) > 0) {
          updateSelectInput(session, "resultado_cronograma", selected = match_out$ID[1])
        }
      }
      
      updateNumericInput(session, "numero_actividad", value = act$NumeroActividad[1])
      updateTextAreaInput(session, "actividades_output", value = act$ActividadesOutput[1])
      updateNumericInput(session, "peso_actividad", value = act$PesoActividad[1])
      updateTextAreaInput(session, "requisitos_mverificacion", value = act$Requisitos[1])
      updateTextAreaInput(session, "responsables_actividad", value = act$Responsables[1])
      updateNumericInput(session, "presupuesto_planificado_actividad", value = act$Total_Presupuesto[1])
      updateDateInput(session, "fecha_inicio_act", value = as.Date(act$FechaInicio[1]))
      updateDateInput(session, "fecha_fin_act", value = as.Date(act$FechaFin[1]))
      
      for (mes in meses) {
        updateNumericInput(session, paste0(mes, "_act"),
                           value = act[[paste0(toupper(mes), "_Gestion")]][1])
      }
      
      showNotification("Actividad cargada para edición", type = "warning")
    })
    
    # ─────────────────────────────────────────────
    # ACTUALIZAR ACTIVIDAD
    # ─────────────────────────────────────────────
    observeEvent(input$actualizar_actividad_cronograma, {
      if (!isTRUE(modo_edicion_cronograma())) {
        showModal(modalDialog(title = "Error", "No hay actividad en edición", easyClose = TRUE))
        return()
      }
      if (input$actividades_output == "") {
        showModal(modalDialog(title = "Error", "Complete el campo 'Actividades'", easyClose = TRUE))
        return()
      }
      if (is.null(input$fecha_inicio_act) || is.null(input$fecha_fin_act) ||
          input$fecha_fin_act <= input$fecha_inicio_act) {
        showModal(modalDialog(title = "Error", "Verifique las fechas", easyClose = TRUE))
        return()
      }
      
      idx <- which(valores$cronograma$ID == cronograma_editando_id())
      if (length(idx) == 0) {
        showModal(modalDialog(title = "Error", "No se encontró la actividad", easyClose = TRUE))
        modo_edicion_cronograma(FALSE)
        cronograma_editando_id(NULL)
        return()
      }
      
      total_mensual <- sum(sapply(meses, function(m) input[[paste0(m, "_act")]]), na.rm = TRUE)
      
      fila_actualizada_lista <- setNames(
        vector("list", length(names(valores$cronograma))),
        names(valores$cronograma)
      )
      
      for (col in names(valores$cronograma)) {
        if (col == "ID") {
          fila_actualizada_lista[[col]] <- valores$cronograma$ID[idx]
        } else if (col == "DescripcionProyecto") {
          fila_actualizada_lista[[col]] <- valores$cronograma$DescripcionProyecto[idx]
        } else if (col == "FechaRegistro") {
          fila_actualizada_lista[[col]] <- valores$cronograma$FechaRegistro[idx]
        } else if (col == "OutputID") {
          fila_actualizada_lista[[col]] <- as.character(input$resultado_cronograma)
        } else if (col == "NumeroOutput") {
          out_row <- valores$outputs_proyecto %>%
            filter(trimws(as.character(ID)) == trimws(as.character(input$resultado_cronograma)))
          fila_actualizada_lista[[col]] <- if (nrow(out_row) > 0) as.integer(out_row$NumeroOutput[1]) else NA
        } else if (col == "Output") {
          out_row <- valores$outputs_proyecto %>%
            filter(trimws(as.character(ID)) == trimws(as.character(input$resultado_cronograma)))
          fila_actualizada_lista[[col]] <- if (nrow(out_row) > 0) as.character(out_row$Output[1]) else ""
        } else if (col == "NumeroActividad") {
          fila_actualizada_lista[[col]] <- input$numero_actividad
        } else if (col == "ActividadesOutput") {
          fila_actualizada_lista[[col]] <- input$actividades_output
        } else if (col == "PesoActividad") {
          fila_actualizada_lista[[col]] <- input$peso_actividad
        } else if (col == "Requisitos") {
          fila_actualizada_lista[[col]] <- input$requisitos_mverificacion
        } else if (col == "Responsables") {
          fila_actualizada_lista[[col]] <- input$responsables_actividad
        } else if (col == "FechaInicio") {
          fila_actualizada_lista[[col]] <- as.character(input$fecha_inicio_act)
        } else if (col == "FechaFin") {
          fila_actualizada_lista[[col]] <- as.character(input$fecha_fin_act)
        } else if (col == "Total_Gestion") {
          fila_actualizada_lista[[col]] <- total_mensual
        } else if (col == "Total_Presupuesto") {
          fila_actualizada_lista[[col]] <- input$presupuesto_planificado_actividad
        } else if (grepl("_Gestion$", col)) {
          mes <- tolower(gsub("_Gestion$", "", col))
          if (mes %in% meses) {
            fila_actualizada_lista[[col]] <- input[[paste0(mes, "_act")]]
          } else {
            fila_actualizada_lista[[col]] <- NA
          }
        } else {
          fila_actualizada_lista[[col]] <- NA
        }
      }
      
      fila_actualizada <- as.data.frame(fila_actualizada_lista, stringsAsFactors = FALSE)
      
      valores$cronograma[idx, ] <- fila_actualizada
      guardar_tabla("cronograma", valores$cronograma)
      modo_edicion_cronograma(FALSE)
      cronograma_editando_id(NULL)
      showModal(modalDialog(title = "Éxito", "Actividad actualizada", easyClose = TRUE))
    })
    
    # ─────────────────────────────────────────────
    # ELIMINAR ACTIVIDAD
    # ─────────────────────────────────────────────
    observeEvent(input$eliminar_actividad, {
      fila_sel <- input$tabla_cronograma_rows_selected
      if (length(fila_sel) == 0) {
        showModal(modalDialog(title = "Advertencia", "Seleccione una actividad.", easyClose = TRUE))
        return()
      }
      
      display_df <- cronograma_display()
      if (is.null(display_df) || fila_sel > nrow(display_df)) {
        showModal(modalDialog(title = "Error", "No se pudo identificar la actividad.", easyClose = TRUE))
        return()
      }
      
      act_id <- display_df$ID[fila_sel]
      act <- valores$cronograma[valores$cronograma$ID == act_id, , drop = FALSE]
      
      if (nrow(act) == 0) {
        showModal(modalDialog(title = "Error", "La actividad ya no existe.", easyClose = TRUE))
        return()
      }
      
      fila_cronograma_a_eliminar(act_id)
      
      showModal(modalDialog(
        title = "Confirmar eliminación",
        tags$div(
          tags$p("¿Eliminar la siguiente actividad?"),
          tags$hr(),
          tags$p(strong("N° Actividad:"), act$NumeroActividad[1]),
          tags$p(strong("Actividad:"), act$ActividadesOutput[1]),
          tags$p(style = "color: #dc3545; font-weight: bold;",
                 "⚠ Esta acción no se puede deshacer.")
        ),
        footer = tagList(
          actionButton(ns("confirmar_eliminar_actividad"), "Sí, eliminar", class = "btn-danger"),
          modalButton("Cancelar")
        )
      ))
    })
    
    observeEvent(input$confirmar_eliminar_actividad, {
      act_id <- fila_cronograma_a_eliminar()
      if (is.null(act_id)) {
        removeModal()
        return()
      }
      
      idx <- which(valores$cronograma$ID == act_id)
      if (length(idx) == 0) {
        removeModal()
        fila_cronograma_a_eliminar(NULL)
        showNotification("La actividad ya no existe.", type = "warning")
        return()
      }
      
      valores$cronograma <- valores$cronograma[-idx, , drop = FALSE]
      guardar_tabla("cronograma", valores$cronograma)
      fila_cronograma_a_eliminar(NULL)
      removeModal()
      showNotification("Actividad eliminada correctamente.", type = "message")
    })
    
    # ─────────────────────────────────────────────
    # CANCELAR / LIMPIAR
    # ─────────────────────────────────────────────
    observeEvent(input$cancelar_edicion_cronograma, {
      modo_edicion_cronograma(FALSE)
      cronograma_editando_id(NULL)
      resultado_editando(NULL)
      showNotification("Edición cancelada", type = "default")
    })
    
    observeEvent(input$limpiar_cronograma, {
      resultado_editando(NULL)
      updateNumericInput(session, "numero_actividad", value = 1)
      updateTextAreaInput(session, "actividades_output", value = "")
      updateNumericInput(session, "peso_actividad", value = 2.5)
      updateTextAreaInput(session, "requisitos_mverificacion", value = "")
      updateTextAreaInput(session, "responsables_actividad", value = "")
      updateDateInput(session, "fecha_inicio_act", value = as.Date("2026-01-01"))
      updateDateInput(session, "fecha_fin_act", value = as.Date("2027-12-31"))
      updateNumericInput(session, "presupuesto_planificado_actividad", value = 0)
      for (mes in meses) {
        updateNumericInput(session, paste0(mes, "_act"), value = 0)
      }
      showNotification("Formulario limpiado", type = "warning")
    })
    
    observeEvent(input$guardar_cronograma, {
      showNotification("Cronograma guardado", type = "message")
    })
    
    observeEvent(input$crear_nuevo_cronograma, {
      cronograma_display(valores$cronograma)
      showNotification("Mostrando todos los cronogramas", type = "message")
    })
    
    observeEvent(input$calcular_totales_cronograma, {
      if (nrow(valores$cronograma) > 0) {
        total_peso <- sum(valores$cronograma$PesoActividad, na.rm = TRUE)
        total_gestion <- sum(valores$cronograma$Total_Gestion, na.rm = TRUE)
        showModal(modalDialog(
          title = "Totales del Cronograma",
          tags$div(
            tags$p(strong("Total peso:"), round(total_peso, 2), "%"),
            tags$p(strong("Total gestión:"), round(total_gestion, 2), "%"),
            tags$p(strong("Nº actividades:"), nrow(valores$cronograma))
          ),
          easyClose = TRUE
        ))
      }
    })
    
    # ─────────────────────────────────────────────
    # TABLA DE CRONOGRAMA
    # ─────────────────────────────────────────────
    observe({
      proyecto <- valores$proyecto_global
      
      if (is.null(proyecto) || length(proyecto) == 0 ||
          !nzchar(proyecto) ||
          proyecto %in% c("No hay proyectos", "No hay proyectos aprobados")) {
        output$tabla_cronograma <- renderDT({
          datatable(
            data.frame(Mensaje = "Seleccione un proyecto con actividades"),
            options = list(dom = 't'), rownames = FALSE
          )
        })
        cronograma_display(NULL)
        return()
      }
      
      if (is.null(valores$cronograma) ||
          nrow(valores$cronograma) == 0 ||
          !"DescripcionProyecto" %in% names(valores$cronograma)) {
        output$tabla_cronograma <- renderDT({
          datatable(
            data.frame(Mensaje = "No hay actividades registradas para este proyecto"),
            options = list(dom = 't'), rownames = FALSE
          )
        })
        cronograma_display(NULL)
        return()
      }
      
      filtrado <- valores$cronograma %>%
        filter(trimws(DescripcionProyecto) == trimws(proyecto)) %>%
        arrange(NumeroOutput, NumeroActividad)
      
      if (nrow(filtrado) == 0) {
        output$tabla_cronograma <- renderDT({
          datatable(
            data.frame(Mensaje = "No hay actividades para este proyecto"),
            options = list(dom = 't'), rownames = FALSE
          )
        })
        cronograma_display(NULL)
        return()
      }
      
      cronograma_display(filtrado)
      
      output$tabla_cronograma <- renderDT({
        datos <- filtrado %>%
          mutate(
            Codigo        = extraer_codigo(DescripcionProyecto),
            Proyecto      = sapply(DescripcionProyecto, extraer_titulo, USE.NAMES = FALSE),
            Grupo = paste0(Codigo, " · ", Proyecto,
                           " · producto/entregable ", NumeroOutput, " - ", Output),
            Total_Gestion = Total_Gestion / 100,
            PesoActividad = PesoActividad / 100
          ) %>%
          arrange(Codigo, NumeroOutput, NumeroActividad)
        
        datos_show <- datos %>%
          select(Grupo,
                 NumeroActividad, ActividadesOutput,
                 PesoActividad, Requisitos, Responsables, Total_Gestion)
        
        datatable(
          datos_show,
          selection  = "single",
          extensions = c("RowGroup"),
          options = list(
            scrollX    = TRUE,
            pageLength = 20,
            rowGroup   = list(
              dataSrc = 0,
              startRender = DT::JS(
                "function(rows, group) {
                 return $('<tr/>').append('<td colspan=\"7\" style=\"background-color:#d6e4f0; font-weight:bold; padding:8px; border-top:2px solid #003366;\">' + group + '</td>');
               }"
              )
            ),
            columnDefs = list(
              list(visible = FALSE, targets = 0)
            )
          ),
          rownames  = FALSE,
          colnames  = c("Grupo", "N° Actividad", "Actividad",
                        "Peso (%)", "Medio de verificación de la actividad", "Responsables", "Total Gestión (%)")
        ) %>%
          formatPercentage("PesoActividad", 1) %>%
          formatPercentage("Total_Gestion", 1)
      })
    })
    
    # ─────────────────────────────────────────────
    # TABLA DISTRIBUCIÓN MENSUAL
    # ─────────────────────────────────────────────
    output$tabla_distribucion_mensual <- renderDT({
      
      proyecto_sel <- valores$proyecto_global
      if (is.null(proyecto_sel) || length(proyecto_sel) == 0 ||
          proyecto_sel %in% c("", "No hay proyectos", "No hay proyectos aprobados")) {
        return(datatable(
          data.frame(Mensaje = "Seleccione un proyecto para ver su distribución mensual."),
          options = list(dom = 't'), rownames = FALSE
        ))
      }
      
      filtrado <- valores$cronograma %>%
        filter(trimws(DescripcionProyecto) == trimws(proyecto_sel))
      
      if (nrow(filtrado) == 0) {
        return(datatable(
          data.frame(Mensaje = "No hay actividades registradas para este proyecto."),
          options = list(dom = 't'), rownames = FALSE
        ))
      }
      
      meses_cols <- c("Ene_Gestion","Feb_Gestion","Mar_Gestion","Abr_Gestion",
                      "May_Gestion","Jun_Gestion","Jul_Gestion","Ago_Gestion",
                      "Sep_Gestion","Oct_Gestion","Nov_Gestion","Dic_Gestion")
      meses_labels <- c("Ene","Feb","Mar","Abr","May","Jun",
                        "Jul","Ago","Sep","Oct","Nov","Dic")
      
      for (col in meses_cols) {
        if (!col %in% names(filtrado)) filtrado[[col]] <- 0
      }
      
      df_act <- data.frame(
        `N°` = filtrado$NumeroActividad,
        Actividad = filtrado$ActividadesOutput,
        Peso = round(as.numeric(filtrado$PesoActividad), 2),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
      
      for (i in seq_along(meses_cols)) {
        df_act[[meses_labels[i]]] <- round(as.numeric(filtrado[[meses_cols[i]]]), 2)
      }
      
      df_act$`Total Gestión` <- round(as.numeric(filtrado$Total_Gestion), 2)
      
      # SUMATORIA vertical simple
      fila_suma <- data.frame(`N°` = NA, Actividad = "SUMATORIA", Peso = NA,
                              check.names = FALSE, stringsAsFactors = FALSE)
      for (lbl in meses_labels) {
        fila_suma[[lbl]] <- round(sum(df_act[[lbl]], na.rm = TRUE), 2)
      }
      fila_suma$`Total Gestión` <- round(sum(df_act$`Total Gestión`, na.rm = TRUE), 2)
      
      # SUMATORIA PONDERADA (Peso × %mes)
      fila_suma_peso <- data.frame(`N°` = NA,
                                   Actividad = "SUMATORIA PONDERADA (Peso × % mes)",
                                   Peso = NA,
                                   check.names = FALSE, stringsAsFactors = FALSE)
      for (lbl in meses_labels) {
        fila_suma_peso[[lbl]] <- round(
          sum(df_act$Peso * df_act[[lbl]] / 100, na.rm = TRUE), 2
        )
      }
      fila_suma_peso$`Total Gestión` <- round(
        sum(df_act$Peso * df_act$`Total Gestión` / 100, na.rm = TRUE), 2
      )
      
      df_final <- rbind(df_act, fila_suma, fila_suma_peso)
      
      datatable(
        df_final,
        options = list(
          scrollX = TRUE,
          pageLength = 20,
          dom = 't',
          ordering = FALSE,
          columnDefs = list(
            list(className = 'dt-center', targets = c(0, 2, 3:(2 + length(meses_labels) + 1))),
            list(className = 'dt-left',   targets = 1)
          )
        ),
        rownames = FALSE,
        colnames = c("N°", "Actividad", "Peso (%)", meses_labels, "Total Gestión (%)")
      ) %>%
        formatStyle(
          columns = "Actividad",
          target = "row",
          fontWeight = styleEqual(c("SUMATORIA", "SUMATORIA PONDERADA (Peso × % mes)"),
                                  c("bold", "bold")),
          backgroundColor = styleEqual(c("SUMATORIA", "SUMATORIA PONDERADA (Peso × % mes)"),
                                       c("#d6e4f0", "#fff3cd"))
        ) %>%
        formatStyle(
          columns = c("Peso", meses_labels, "Total Gestión"),
          fontWeight = "bold"
        )
    })
    
    # ─────────────────────────────────────────────
    # VALUE BOXES
    # ─────────────────────────────────────────────
    output$vb_suma_peso_actividades <- renderValueBox({
      proyecto_sel <- valores$proyecto_global
      if (is.null(proyecto_sel) || length(proyecto_sel) == 0 ||
          proyecto_sel %in% c("", "No hay proyectos", "No hay proyectos aprobados")) {
        return(valueBox("—", "Suma de pesos de actividades",
                        icon = icon("calculator"), color = "black"))
      }
      
      filtrado <- valores$cronograma %>%
        filter(trimws(DescripcionProyecto) == trimws(proyecto_sel))
      
      suma_peso <- round(sum(as.numeric(filtrado$PesoActividad), na.rm = TRUE), 2)
      color_vb <- if (suma_peso >= 99.9 && suma_peso <= 100.1) "green"
      else if (suma_peso > 0) "yellow"
      else "red"
      
      valueBox(
        value = paste0(suma_peso, " %"),
        subtitle = "Suma de pesos de actividades",
        icon = icon("calculator"),
        color = color_vb
      )
    })
    
    output$vb_suma_total_gestion <- renderValueBox({
      proyecto_sel <- valores$proyecto_global
      if (is.null(proyecto_sel) || length(proyecto_sel) == 0 ||
          proyecto_sel %in% c("", "No hay proyectos", "No hay proyectos aprobados")) {
        return(valueBox("—", "Suma total gestión (%)",
                        icon = icon("chart-line"), color = "black"))
      }
      
      filtrado <- valores$cronograma %>%
        filter(trimws(DescripcionProyecto) == trimws(proyecto_sel))
      
      suma_total <- round(sum(as.numeric(filtrado$Total_Gestion), na.rm = TRUE), 2)
      color_vb <- if (suma_total >= 99.9 && suma_total <= 100.1) "green"
      else if (suma_total > 0) "yellow"
      else "red"
      
      valueBox(
        value = paste0(suma_total, " %"),
        subtitle = "Suma total gestión (horizontal)",
        icon = icon("chart-line"),
        color = color_vb
      )
    })
    
    output$vb_suma_peso_x_gestion <- renderValueBox({
      proyecto_sel <- valores$proyecto_global
      if (is.null(proyecto_sel) || length(proyecto_sel) == 0 ||
          proyecto_sel %in% c("", "No hay proyectos", "No hay proyectos aprobados")) {
        return(valueBox("—", "Peso × Gestión",
                        icon = icon("weight-hanging"), color = "black"))
      }
      
      filtrado <- valores$cronograma %>%
        filter(trimws(DescripcionProyecto) == trimws(proyecto_sel))
      
      suma_ponderada <- round(
        sum(as.numeric(filtrado$PesoActividad) * as.numeric(filtrado$Total_Gestion) / 100,
            na.rm = TRUE), 2
      )
      
      valueBox(
        value = paste0(suma_ponderada, " %"),
        subtitle = "Suma ponderada (Peso × Gestión)",
        icon = icon("weight-hanging"),
        color = "aqua"
      )
    })
    
    # ─────────────────────────────────────────────
    # DEVOLVER AL MÓDULO PADRE
    # ─────────────────────────────────────────────
    return(list(
      modo_edicion_cronograma = modo_edicion_cronograma,
      cronograma_editando_id = cronograma_editando_id
    ))
  })
}