# ============================================================
# MÓDULO: Riesgos (Server) — sub-pestaña 3.4
# ============================================================
mod_riesgos_server <- function(id, valores) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # ─────────────────────────────────────────────
    # ESTADOS LOCALES
    # ─────────────────────────────────────────────
    modo_edicion_riesgo <- reactiveVal(FALSE)
    riesgo_editando_id  <- reactiveVal(NULL)
    riesgos_filtro_proyecto <- reactiveVal(NULL)
    
    # ─────────────────────────────────────────────
    # INDICADOR: PROYECTO ACTIVO
    # ─────────────────────────────────────────────
    output$proyecto_activo_riesgos_ui <- renderUI({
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
        icon("exclamation-triangle"),
        tags$strong(" Proyecto activo: "),
        proyecto_sel
      )
    })
    
    output$modo_edicion_riesgo_indicador <- renderUI({
      if (isTRUE(modo_edicion_riesgo())) {
        tags$div(class = "edit-mode", style = "padding:10px; margin-bottom:15px; border-radius:5px;",
                 icon("edit"), " MODO EDICIÓN - Editando riesgo")
      }
    })
    
    # ─────────────────────────────────────────────
    # SELECTOR DE OUTPUT (riesgo_output_ui)
    # ─────────────────────────────────────────────
    output$riesgo_output_ui <- renderUI({
      proyecto_sel <- valores$proyecto_global
      
      if (is.null(proyecto_sel) || length(proyecto_sel) == 0 ||
          proyecto_sel %in% c("", "No hay proyectos", "No hay proyectos aprobados")) {
        return(selectInput(
          ns("riesgo_output"),
          "Output (Resultado) al que se asocia el riesgo:",
          choices = c("Seleccione un proyecto primero" = ""),
          width = "100%"
        ))
      }
      
      codigo_sel <- trimws(as.character(extraer_codigo(proyecto_sel)[1]))
      titulo_sel <- trimws(extraer_titulo_selector(proyecto_sel))
      
      df <- valores$outputs_proyecto
      
      if (is.null(df) || nrow(df) == 0) {
        return(selectInput(
          ns("riesgo_output"),
          "Output (Resultado) al que se asocia el riesgo:",
          choices = c("Este proyecto no tiene Outputs registrados en 'Objetivos y Meta'" = ""),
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
          ns("riesgo_output"),
          "Output (Resultado) al que se asocia el riesgo:",
          choices = c("Este proyecto no tiene Outputs registrados en 'Objetivos y Meta'" = ""),
          width = "100%"
        ))
      }
      
      df <- df %>% arrange(NumeroOE, NumeroOutput)
      
      opciones <- setNames(
        df$ID,
        paste0("OE ", df$NumeroOE, " | Out ", df$NumeroOutput, " - ", df$Output)
      )
      
      sel_actual <- isolate(input$riesgo_output)
      if (is.null(sel_actual) || !nzchar(sel_actual) ||
          !sel_actual %in% unname(opciones)) {
        sel_actual <- NULL
      }
      
      selectInput(
        ns("riesgo_output"),
        "Output (Resultado) al que se asocia el riesgo:*",
        choices = c("Seleccione un Output..." = "", opciones),
        selected = sel_actual,
        width = "100%"
      )
    })
    
    # ─────────────────────────────────────────────
    # SEVERIDAD CALCULADA
    # ─────────────────────────────────────────────
    output$severidad_calc <- renderUI({
      req(input$probabilidad, input$impacto)
      fila <- data.frame(
        Probabilidad = c("Baja","Baja","Baja","Media","Media","Media","Alta","Alta","Alta"),
        Impacto = c("Bajo","Medio","Alto","Bajo","Medio","Alto","Bajo","Medio","Alto"),
        SeveridadNum = c(2,4,6,4,6,8,6,8,10),
        Color = c("#28a745","#a6d96a","#fff176","#a6d96a","#fff176","#fd7e14",
                  "#fff176","#fd7e14","#dc3545"),
        stringsAsFactors = FALSE
      )
      fila <- fila[fila$Probabilidad == input$probabilidad & fila$Impacto == input$impacto, ]
      if (nrow(fila) == 0) return(NULL)
      tags$div(class = "severidad-box",
               style = paste0("background-color:", fila$Color, ";"),
               fila$SeveridadNum)
    })
    
    # ─────────────────────────────────────────────
    # AGREGAR RIESGO
    # ─────────────────────────────────────────────
    observeEvent(input$agregar_riesgo, {
      if (is.null(input$descripcion_riesgo) || input$descripcion_riesgo == "") {
        showModal(modalDialog(title = "Error",
                              "Complete la descripción del riesgo.",
                              easyClose = TRUE))
        return()
      }
      
      if (is.null(input$riesgo_output) || input$riesgo_output == "") {
        showModal(modalDialog(
          title = "Error",
          "Debe seleccionar el Output (Resultado) al que se asocia el riesgo.",
          easyClose = TRUE
        ))
        return()
      }
      
      output_id <- as.character(input$riesgo_output)
      out_row <- valores$outputs_proyecto %>%
        filter(trimws(as.character(ID)) == trimws(output_id))
      
      if (nrow(out_row) == 0) {
        showModal(modalDialog(
          title = "Error",
          "El Output seleccionado no existe. Vuelva a seleccionarlo.",
          easyClose = TRUE
        ))
        return()
      }
      
      out_row <- out_row[1, , drop = FALSE]
      numero_output      <- as.integer(out_row$NumeroOutput[1])
      descripcion_output <- trimws(as.character(out_row$Output[1]))
      
      fila <- data.frame(
        Probabilidad = c("Baja","Baja","Baja","Media","Media","Media","Alta","Alta","Alta"),
        Impacto = c("Bajo","Medio","Alto","Bajo","Medio","Alto","Bajo","Medio","Alto"),
        SeveridadNum = c(2,4,6,4,6,8,6,8,10),
        Color = c("#28a745","#a6d96a","#fff176","#a6d96a","#fff176","#fd7e14",
                  "#fff176","#fd7e14","#dc3545"),
        stringsAsFactors = FALSE
      )
      fila <- fila[fila$Probabilidad == input$probabilidad & fila$Impacto == input$impacto, ]
      if (nrow(fila) == 0) {
        showModal(modalDialog(title = "Error",
                              "Seleccione probabilidad e impacto.",
                              easyClose = TRUE))
        return()
      }
      
      proyecto_riesgo <- if (!is.null(valores$proyecto_global) && valores$proyecto_global != "") {
        valores$proyecto_global
      } else {
        "Proyecto no especificado"
      }
      
      nuevo <- data.frame(
        ID                = generar_id("R"),
        Proyecto          = proyecto_riesgo,
        OutputNumero      = numero_output,
        OutputDescripcion = descripcion_output,
        Factor            = input$factor,
        DescripcionRiesgo = input$descripcion_riesgo,
        Probabilidad      = input$probabilidad,
        Impacto           = input$impacto,
        Severidad         = fila$SeveridadNum,
        ColorSeveridad    = fila$Color,
        AccionesMitigacion= input$acciones_mitigacion,
        Estado            = input$estado_riesgo,
        Responsable       = input$responsable_riesgo,
        FechaRegistro     = as.character(Sys.time()),
        stringsAsFactors  = FALSE
      )
      
      if (nrow(valores$riesgos) == 0) {
        valores$riesgos <- nuevo
      } else {
        for (col in setdiff(names(valores$riesgos), names(nuevo))) {
          nuevo[[col]] <- NA
        }
        nuevo <- nuevo[, names(valores$riesgos), drop = FALSE]
        valores$riesgos <- rbind(valores$riesgos, nuevo)
      }
      
      guardar_tabla("riesgos", valores$riesgos)
      
      showModal(modalDialog(
        title = "Éxito",
        paste0("Riesgo registrado y vinculado al Output ", numero_output,
               ": ", descripcion_output),
        easyClose = TRUE
      ))
    })
    
    # ─────────────────────────────────────────────
    # CARGAR RIESGO PARA EDITAR
    # ─────────────────────────────────────────────
    observeEvent(input$modo_edicion_riesgo, {
      fila_sel <- input$tabla_riesgos_rows_selected
      if (length(fila_sel) == 0) {
        showModal(modalDialog(title = "Seleccionar riesgo",
                              "Seleccione un riesgo de la tabla.",
                              easyClose = TRUE))
        return()
      }
      
      # Necesitamos el ID real porque la tabla puede estar filtrada
      df_filtrado <- valores$riesgos
      filtro <- riesgos_filtro_proyecto()
      if (!is.null(filtro) && nzchar(filtro)) {
        df_filtrado <- df_filtrado %>%
          filter(sapply(as.character(Proyecto), function(p) match_proyecto(p, filtro)))
      }
      
      if (fila_sel > nrow(df_filtrado)) return()
      riesgo <- df_filtrado[fila_sel, ]
      
      modo_edicion_riesgo(TRUE)
      riesgo_editando_id(riesgo$ID)
      
      updateSelectInput(session, "factor", selected = riesgo$Factor)
      updateTextInput(session, "descripcion_riesgo", value = riesgo$DescripcionRiesgo)
      updateSelectInput(session, "probabilidad", selected = riesgo$Probabilidad)
      updateSelectInput(session, "impacto", selected = riesgo$Impacto)
      updateTextAreaInput(session, "acciones_mitigacion", value = riesgo$AccionesMitigacion)
      updateSelectInput(session, "estado_riesgo", selected = riesgo$Estado)
      updateTextInput(session, "responsable_riesgo", value = riesgo$Responsable)
      
      if ("OutputNumero" %in% names(riesgo) && !is.na(riesgo$OutputNumero[1])) {
        codigo_tmp <- trimws(as.character(extraer_codigo(riesgo$Proyecto[1])[1]))
        match_out <- valores$outputs_proyecto %>%
          filter(trimws(as.character(Proyecto)) == codigo_tmp,
                 NumeroOutput == riesgo$OutputNumero[1])
        if (nrow(match_out) > 0) {
          shinyjs::delay(300, {
            updateSelectInput(session, "riesgo_output", selected = match_out$ID[1])
          })
        }
      }
      
      showNotification("Riesgo cargado para edición", type = "warning")
    })
    
    # ─────────────────────────────────────────────
    # ACTUALIZAR RIESGO
    # ─────────────────────────────────────────────
    observeEvent(input$actualizar_riesgo, {
      if (!isTRUE(modo_edicion_riesgo())) {
        showModal(modalDialog(title = "Error",
                              "No hay riesgo en edición. Seleccione uno de la tabla.",
                              easyClose = TRUE))
        return()
      }
      if (is.null(input$descripcion_riesgo) || input$descripcion_riesgo == "") {
        showModal(modalDialog(title = "Error",
                              "Complete la descripción del riesgo.",
                              easyClose = TRUE))
        return()
      }
      if (is.null(input$riesgo_output) || input$riesgo_output == "") {
        showModal(modalDialog(
          title = "Error",
          "Debe seleccionar el Output (Resultado) al que se asocia el riesgo.",
          easyClose = TRUE
        ))
        return()
      }
      
      idx <- which(valores$riesgos$ID == riesgo_editando_id())
      if (length(idx) == 0) {
        showModal(modalDialog(title = "Error",
                              "No se encontró el riesgo.",
                              easyClose = TRUE))
        modo_edicion_riesgo(FALSE)
        riesgo_editando_id(NULL)
        return()
      }
      
      output_id <- as.character(input$riesgo_output)
      out_row <- valores$outputs_proyecto %>%
        filter(trimws(as.character(ID)) == trimws(output_id))
      
      if (nrow(out_row) == 0) {
        showModal(modalDialog(title = "Error",
                              "El Output seleccionado no existe.",
                              easyClose = TRUE))
        return()
      }
      
      out_row <- out_row[1, , drop = FALSE]
      numero_output      <- as.integer(out_row$NumeroOutput[1])
      descripcion_output <- trimws(as.character(out_row$Output[1]))
      
      fila <- data.frame(
        Probabilidad = c("Baja","Baja","Baja","Media","Media","Media","Alta","Alta","Alta"),
        Impacto = c("Bajo","Medio","Alto","Bajo","Medio","Alto","Bajo","Medio","Alto"),
        SeveridadNum = c(2,4,6,4,6,8,6,8,10),
        Color = c("#28a745","#a6d96a","#fff176","#a6d96a","#fff176","#fd7e14",
                  "#fff176","#fd7e14","#dc3545"),
        stringsAsFactors = FALSE
      )
      fila <- fila[fila$Probabilidad == input$probabilidad & fila$Impacto == input$impacto, ]
      
      valores$riesgos[idx, "Factor"]             <- input$factor
      valores$riesgos[idx, "DescripcionRiesgo"]  <- input$descripcion_riesgo
      valores$riesgos[idx, "Probabilidad"]       <- input$probabilidad
      valores$riesgos[idx, "Impacto"]            <- input$impacto
      valores$riesgos[idx, "Severidad"]          <- fila$SeveridadNum
      valores$riesgos[idx, "ColorSeveridad"]     <- fila$Color
      valores$riesgos[idx, "AccionesMitigacion"] <- input$acciones_mitigacion
      valores$riesgos[idx, "Estado"]             <- input$estado_riesgo
      valores$riesgos[idx, "Responsable"]        <- input$responsable_riesgo
      valores$riesgos[idx, "OutputNumero"]       <- numero_output
      valores$riesgos[idx, "OutputDescripcion"]  <- descripcion_output
      
      guardar_tabla("riesgos", valores$riesgos)
      modo_edicion_riesgo(FALSE)
      riesgo_editando_id(NULL)
      
      showModal(modalDialog(
        title = "Éxito",
        paste0("Riesgo actualizado y vinculado al Output ", numero_output),
        easyClose = TRUE
      ))
    })
    
    # ─────────────────────────────────────────────
    # ELIMINAR RIESGO
    # ─────────────────────────────────────────────
    observeEvent(input$eliminar_riesgo, {
      fila_sel <- input$tabla_riesgos_rows_selected
      if (length(fila_sel) == 0) {
        showModal(modalDialog(title = "Advertencia",
                              "Seleccione un riesgo de la tabla.",
                              easyClose = TRUE))
        return()
      }
      
      df_filtrado <- valores$riesgos
      filtro <- riesgos_filtro_proyecto()
      if (!is.null(filtro) && nzchar(filtro)) {
        df_filtrado <- df_filtrado %>%
          filter(sapply(as.character(Proyecto), function(p) match_proyecto(p, filtro)))
      }
      
      if (fila_sel > nrow(df_filtrado)) return()
      riesgo <- df_filtrado[fila_sel, ]
      
      session$userData$riesgo_a_eliminar <- riesgo$ID
      
      showModal(modalDialog(
        title = "Confirmar eliminación",
        tags$div(
          tags$p("¿Eliminar el siguiente riesgo?"),
          tags$hr(),
          tags$p(strong("Descripción:"), riesgo$DescripcionRiesgo),
          tags$p(strong("Probabilidad:"), riesgo$Probabilidad),
          tags$p(style = "color: #dc3545; font-weight: bold;",
                 "¡Esta acción no se puede deshacer!")
        ),
        footer = tagList(
          actionButton(ns("confirmar_eliminar_riesgo"), "Sí, eliminar", class = "btn-danger"),
          modalButton("Cancelar")
        )
      ))
    })
    
    observeEvent(input$confirmar_eliminar_riesgo, {
      riesgo_id <- session$userData$riesgo_a_eliminar
      if (is.null(riesgo_id)) { removeModal(); return() }
      
      idx <- which(valores$riesgos$ID == riesgo_id)
      if (length(idx) > 0) {
        valores$riesgos <- valores$riesgos[-idx, , drop = FALSE]
        guardar_tabla("riesgos", valores$riesgos)
      }
      
      session$userData$riesgo_a_eliminar <- NULL
      removeModal()
      showNotification("Riesgo eliminado correctamente", type = "warning")
      
      updateTextInput(session, "descripcion_riesgo", value = "")
      updateSelectInput(session, "probabilidad", selected = "Baja")
      updateSelectInput(session, "impacto", selected = "Bajo")
      updateTextAreaInput(session, "acciones_mitigacion", value = "")
      updateSelectInput(session, "estado_riesgo", selected = "No Iniciado")
      updateTextInput(session, "responsable_riesgo", value = "")
    })
    
    # ─────────────────────────────────────────────
    # CANCELAR / LIMPIAR / GUARDAR
    # ─────────────────────────────────────────────
    observeEvent(input$cancelar_edicion_riesgo, {
      modo_edicion_riesgo(FALSE)
      riesgo_editando_id(NULL)
      showNotification("Edición cancelada", type = "default")
    })
    
    observeEvent(input$limpiar_riesgo, {
      updateSelectInput(session, "factor", selected = "Interno")
      updateTextInput(session, "descripcion_riesgo", value = "")
      updateSelectInput(session, "probabilidad", selected = "Baja")
      updateSelectInput(session, "impacto", selected = "Bajo")
      updateTextAreaInput(session, "acciones_mitigacion", value = "")
      updateSelectInput(session, "estado_riesgo", selected = "No Iniciado")
      updateTextInput(session, "responsable_riesgo", value = "")
      updateSelectInput(session, "riesgo_output", selected = "")
      showNotification("Formulario limpiado", type = "warning")
    })
    
    observeEvent(input$guardar_riesgo, {
      if (nrow(valores$riesgos) > 0) {
        write.csv(valores$riesgos, paste0("riesgos_", Sys.Date(), ".csv"), row.names = FALSE)
        showModal(modalDialog(title = "Éxito",
                              "Matriz guardada",
                              easyClose = TRUE))
      } else {
        showModal(modalDialog(title = "Información",
                              "No hay riesgos registrados",
                              easyClose = TRUE))
      }
    })
    
    observeEvent(input$crear_nuevos_riesgos, {
      riesgos_filtro_proyecto(NULL)
      showNotification("Mostrando todos los riesgos", type = "message")
    })
    
    # ─────────────────────────────────────────────
    # TABLA DE RIESGOS
    # ─────────────────────────────────────────────
    output$tabla_riesgos <- renderDT({
      if (is.null(valores$riesgos) || nrow(valores$riesgos) == 0) {
        return(datatable(
          data.frame(Mensaje = "No hay riesgos registrados"),
          options = list(dom = 't')
        ))
      }
      
      df <- valores$riesgos
      if (!"Proyecto" %in% names(df)) df$Proyecto <- "(Sin proyecto)"
      
      filtro <- riesgos_filtro_proyecto()
      if (!is.null(filtro) && nzchar(filtro)) {
        df <- df %>% filter(sapply(as.character(Proyecto), function(p) match_proyecto(p, filtro)))
      }
      
      if (nrow(df) == 0) {
        return(datatable(
          data.frame(Mensaje = "No hay riesgos registrados para este proyecto"),
          options = list(dom = 't')
        ))
      }
      
      df <- df %>%
        mutate(
          Codigo = sapply(as.character(Proyecto), function(x) {
            cod <- trimws(extraer_codigo(x))
            if (is.na(cod) || !grepl("^PROY-", cod)) "" else cod
          }),
          NombreProyecto = sapply(as.character(Proyecto), get_nombre_proyecto),
          OutputEtiqueta = ifelse(
            is.na(OutputNumero),
            "(Sin Output asignado)",
            paste0("Output ", OutputNumero,
                   ifelse(!is.na(OutputDescripcion) & nzchar(OutputDescripcion),
                          paste0(" - ", OutputDescripcion), ""))
          )
        )
      
      datatable(
        df[, c("Codigo", "NombreProyecto", "OutputEtiqueta",
               "Factor", "DescripcionRiesgo", "Probabilidad", "Impacto",
               "Severidad", "AccionesMitigacion", "Estado", "Responsable")],
        options = list(scrollX = TRUE, pageLength = 5),
        rownames = FALSE,
        colnames = c("Código", "Proyecto", "Output", "Factor", "Descripción",
                     "Probabilidad", "Impacto", "Severidad",
                     "Acciones de Mitigación", "Estado", "Responsable")
      ) %>%
        formatStyle("Severidad",
                    backgroundColor = styleInterval(
                      c(3, 5, 7),
                      c("#28a745", "#ffc107", "#fd7e14", "#dc3545")
                    ),
                    color = "white",
                    fontWeight = "bold") %>%
        formatStyle("OutputEtiqueta",
                    fontWeight = "bold",
                    color = "#003366")
    })
    
    # ─────────────────────────────────────────────
    # HELPER: get_nombre_proyecto y match_proyecto
    # ─────────────────────────────────────────────
    get_nombre_proyecto <- function(codigo_o_texto) {
      if (is.null(codigo_o_texto) || length(codigo_o_texto) == 0 ||
          is.na(codigo_o_texto) || trimws(as.character(codigo_o_texto)) == "") {
        return("(Sin proyecto)")
      }
      
      valor <- trimws(as.character(codigo_o_texto))
      
      if (grepl(" - ", valor, fixed = TRUE)) {
        codigo <- trimws(strsplit(valor, " - ", fixed = TRUE)[[1]][1])
      } else {
        codigo <- valor
      }
      
      if (nrow(valores$proyectos) > 0) {
        codigos_proy <- trimws(as.character(valores$proyectos$Codigo))
        titulos_proy <- trimws(as.character(valores$proyectos$Titulo))
        
        if (nzchar(codigo)) {
          match_idx <- which(codigos_proy == codigo)
          if (length(match_idx) > 0) {
            titulo <- valores$proyectos$Titulo[match_idx[1]]
            if (!is.na(titulo) && nzchar(titulo)) return(as.character(titulo))
          }
        }
        
        match_titulo <- which(titulos_proy == valor)
        if (length(match_titulo) > 0) {
          titulo <- valores$proyectos$Titulo[match_titulo[1]]
          if (!is.na(titulo) && nzchar(titulo)) return(as.character(titulo))
        }
        
        match_parcial <- which(sapply(titulos_proy, function(t) {
          nzchar(t) && grepl(t, valor, fixed = TRUE)
        }))
        if (length(match_parcial) > 0) {
          return(as.character(valores$proyectos$Titulo[match_parcial[1]]))
        }
      }
      
      valor
    }
    
    match_proyecto <- function(proyecto_guardado, proyecto_seleccionado) {
      if (is.null(proyecto_guardado) || length(proyecto_guardado) == 0 ||
          is.na(proyecto_guardado) ||
          is.null(proyecto_seleccionado) || length(proyecto_seleccionado) == 0 ||
          is.na(proyecto_seleccionado)) {
        return(FALSE)
      }
      g <- trimws(as.character(proyecto_guardado))
      s <- trimws(as.character(proyecto_seleccionado))
      if (g == "" || s == "") return(FALSE)
      if (g == s) return(TRUE)
      
      cg <- trimws(as.character(extraer_codigo(g)[1]))
      cs <- trimws(as.character(extraer_codigo(s)[1]))
      if (nzchar(cg) && nzchar(cs) && cg == cs) return(TRUE)
      
      tg <- trimws(extraer_titulo(g))
      ts <- trimws(extraer_titulo(s))
      if (nzchar(tg) && nzchar(ts) && tg == ts) return(TRUE)
      
      FALSE
    }
    
    # ─────────────────────────────────────────────
    # FILTRAR RIESGOS POR PROYECTO
    # ─────────────────────────────────────────────
    observeEvent(valores$proyecto_global, {
      proyecto <- valores$proyecto_global
      if (!is.null(proyecto) && nzchar(proyecto) &&
          !proyecto %in% c("No hay proyectos", "No hay proyectos aprobados")) {
        riesgos_filtro_proyecto(proyecto)
      } else {
        riesgos_filtro_proyecto(NULL)
      }
    }, ignoreInit = FALSE)
    
    # ─────────────────────────────────────────────
    # DEVOLVER AL MÓDULO PADRE
    # ─────────────────────────────────────────────
    return(list(
      modo_edicion_riesgo = modo_edicion_riesgo,
      riesgo_editando_id = riesgo_editando_id
    ))
  })
}