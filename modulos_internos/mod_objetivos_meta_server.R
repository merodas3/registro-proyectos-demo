# ============================================================
# MÓDULO: Objetivos y Meta (Server)
# ============================================================
mod_objetivos_meta_server <- function(id, valores) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # ─────────────────────────────────────────────
    # ESTADOS LOCALES
    # ─────────────────────────────────────────────
    modo_edicion_output <- reactiveVal(FALSE)
    output_editando_id  <- reactiveVal(NULL)
    seccion1_guardada   <- reactiveVal(FALSE)
    
    # ─────────────────────────────────────────────
    # RESUMEN DE OBJETIVOS DE LA PROPUESTA
    # ─────────────────────────────────────────────
    output$objetivos_propuesta_resumen <- renderUI({
      # Objetivos tal como están escritos ahora en la Propuesta (guardados o no)
      og <- if (is.function(session$userData$objetivo_general_propuesta))
        trimws(session$userData$objetivo_general_propuesta() %||% "") else ""
      oes <- if (is.function(session$userData$objetivos_propuesta))
        session$userData$objetivos_propuesta() else character(0)

      if (!nzchar(og) && length(oes) == 0) {
        return(tags$div(
          style = "background-color:#fff3cd; padding:12px; border-radius:5px; border-left:4px solid #ffc107; margin-bottom:15px;",
          icon("info-circle"),
          tags$strong(" No hay objetivos registrados en la Propuesta de Investigación."), tags$br(),
          "Vaya a '2. Propuesta de Investigación' y complete el Objetivo General y los Objetivos Específicos."))
      }

      # Efectos y productos ya vinculados a cada objetivo (proyecto activo)
      df <- valores$outputs_proyecto
      cod <- valores$proyecto_activo
      if (!is.null(df) && nrow(df) > 0 && !is.null(cod) && "Proyecto" %in% names(df))
        df <- df[trimws(as.character(df$Proyecto)) == cod, , drop = FALSE] else df <- data.frame()

      filas <- lapply(seq_along(oes), function(k) {
        d <- if (nrow(df)) df[df$NumeroOE == k, , drop = FALSE] else data.frame()
        efecto <- if (nrow(d)) paste(unique(d$Outcome), collapse = "; ") else ""
        n_prod <- nrow(d)
        tags$tr(
          tags$td(style = "width:5%; font-weight:bold;", paste0("OE ", k)),
          tags$td(style = "width:45%;", oes[k]),
          tags$td(style = "width:35%;", if (nzchar(efecto)) efecto else
            tags$em(style = "color:#c0392b;", "Falta el efecto/beneficio")),
          tags$td(style = "width:15%; text-align:center;",
                  if (n_prod > 0) tags$span(class = "label label-success", n_prod)
                  else tags$span(class = "label label-danger", "0")))
      })

      tags$div(
        style = "background-color:#e8f4f8; padding:15px; border-radius:5px; border-left:5px solid #003366; margin-bottom:20px;",
        tags$h4(icon("clipboard-list"), tags$strong(" Objetivos de la Propuesta de Investigación"),
                style = "margin-top:0; color:#003366;"),
        if (nzchar(og)) tags$p(tags$strong("Objetivo general: "), og) else
          tags$p(tags$em("Falta el objetivo general.")),
        if (length(oes)) tags$table(class = "table table-bordered table-condensed",
          style = "background:#fff;",
          tags$thead(tags$tr(tags$th("N°"), tags$th("Objetivo específico"),
                             tags$th("Efecto/beneficio esperado"), tags$th("Productos/entregables"))),
          tags$tbody(filas))
        else tags$p(tags$em("No hay objetivos específicos registrados en la propuesta.")),
        tags$p(style = "color:#6c757d; font-size:12px; margin-bottom:0;", icon("info-circle"),
               tags$em(" Cada objetivo específico debe tener un efecto/beneficio y al menos un producto/entregable con su medio de verificación.")))
    })
    
    # ─────────────────────────────────────────────
    # SELECTOR DE OBJETIVO ESPECÍFICO (OE)
    # ─────────────────────────────────────────────
    output$oe_select_ui <- renderUI({
      
      objetivos_lista <- c()
      
      # 1) Objetivos que están escritos ahora en la Propuesta (aún sin guardar)
      if (is.function(session$userData$objetivos_propuesta)) {
        objetivos_lista <- session$userData$objetivos_propuesta()
      }
      
      # 2) Fallback: leer del proyecto guardado
      if (length(objetivos_lista) == 0) {
        proyecto_sel <- valores$proyecto_global
        
        if (!is.null(proyecto_sel) && nzchar(proyecto_sel) &&
            !proyecto_sel %in% c("No hay proyectos", "No hay proyectos aprobados")) {
          
          codigo_sel <- trimws(as.character(extraer_codigo(proyecto_sel)[1]))
          titulo_sel <- trimws(extraer_titulo_selector(proyecto_sel))
          
          idx <- integer(0)
          if (!is.na(codigo_sel) && nzchar(codigo_sel) && grepl("^PROY-", codigo_sel)) {
            idx <- which(!is.na(valores$proyectos$Codigo) &
                           trimws(as.character(valores$proyectos$Codigo)) == codigo_sel)
          }
          if (length(idx) == 0 && !is.na(titulo_sel) && nzchar(titulo_sel)) {
            idx <- which(!is.na(valores$proyectos$Titulo) &
                           trimws(as.character(valores$proyectos$Titulo)) == titulo_sel)
          }
          
          if (length(idx) > 0) {
            obj_esp_texto <- valores$proyectos$Prop_ObjetivosEspecificos[idx[1]]
            if (!is.null(obj_esp_texto) && !is.na(obj_esp_texto) && nzchar(trimws(obj_esp_texto))) {
              texto_norm <- gsub("\r\n", "\n", obj_esp_texto)
              texto_norm <- gsub("\r", "\n", texto_norm)
              if (grepl("\n\\s*\n", texto_norm)) {
                partes <- unlist(strsplit(texto_norm, "\n\\s*\n"))
              } else {
                partes <- unlist(strsplit(texto_norm, "\n"))
              }
              partes <- partes[nzchar(trimws(partes))]
              for (parte in partes) {
                txt <- sub("^\\s*[0-9]+\\s*[\\.\\)\\-]\\s*", "", parte)
                txt <- sub("^\\s*[\\-\\*•]\\s*", "", txt)
                txt <- trimws(txt)
                if (nzchar(txt)) objetivos_lista <- c(objetivos_lista, txt)
              }
            } else {
              for (k in 1:5) {
                col <- paste0("ObjetivoEspecifico", k)
                if (col %in% names(valores$proyectos)) {
                  val <- valores$proyectos[[col]][idx[1]]
                  if (!is.na(val) && nzchar(trimws(as.character(val)))) {
                    objetivos_lista <- c(objetivos_lista, trimws(as.character(val)))
                  }
                }
              }
            }
          }
        }
      }
      
      if (length(objetivos_lista) == 0) {
        return(selectInput(
          ns("oe_meta"),
          "Objetivo Específico:",
          choices = c("No hay objetivos específicos. Regístrelos en '2. Propuesta de Investigación', sección 8." = ""),
          width = "100%"
        ))
      }
      
      opciones <- setNames(
        as.character(seq_along(objetivos_lista)),
        paste0("OE ", seq_along(objetivos_lista), ": ",
               ifelse(nchar(objetivos_lista) > 80,
                      paste0(substr(objetivos_lista, 1, 80), "..."),
                      objetivos_lista))
      )
      
      sel_actual <- isolate(input$oe_meta)
      if (is.null(sel_actual) || !nzchar(sel_actual) || !sel_actual %in% unname(opciones)) {
        sel_actual <- unname(opciones)[1]
      }
      
      selectInput(
        ns("oe_meta"),
        "Objetivo Específico:",
        choices  = opciones,
        selected = sel_actual,
        width    = "100%"
      )
    })
    
    # ─────────────────────────────────────────────
    # FORMULARIO DE OUTCOMES/OUTPUTS
    # ─────────────────────────────────────────────
    output$modo_edicion_output_indicador <- renderUI({
      if (isTRUE(modo_edicion_output())) {
        tags$div(class = "edit-mode", style = "padding:10px; margin-bottom:15px; border-radius:5px;",
                 icon("edit"), " MODO EDICIÓN - Editando producto/entregable: ",
                 tags$strong(output_editando_id()))
      }
    })
    
    observeEvent(input$agregar_output_meta, {
      req(valores$proyecto_global)
      proyecto_sel <- valores$proyecto_global
      if (proyecto_sel == "" || proyecto_sel %in% c("No hay proyectos", "No hay proyectos aprobados")) {
        showModal(modalDialog(title = "Error", "Seleccione un proyecto.", easyClose = TRUE))
        return()
      }
      if (is.null(input$oe_meta) || input$oe_meta == "") {
        showModal(modalDialog(title = "Error", "Seleccione un Objetivo Específico.", easyClose = TRUE))
        return()
      }
      if (is.null(input$outcome_meta) || trimws(input$outcome_meta) == "") {
        showModal(modalDialog(title = "Error", "Ingrese el efecto/beneficio esperado.", easyClose = TRUE))
        return()
      }
      if (is.null(input$output_meta) || trimws(input$output_meta) == "") {
        showModal(modalDialog(title = "Error", "Ingrese el producto/entregable.", easyClose = TRUE))
        return()
      }
      
      codigo_sel <- trimws(as.character(extraer_codigo(proyecto_sel)[1]))
      
      if (!is.na(codigo_sel) && nzchar(codigo_sel) && grepl("^PROY-", codigo_sel)) {
        identificador_proyecto <- codigo_sel
      } else {
        identificador_proyecto <- trimws(extraer_titulo_selector(proyecto_sel))
      }
      
      nuevo <- data.frame(
        ID            = generar_id("OUT"),
        Proyecto      = identificador_proyecto,
        NumeroOE      = as.integer(input$oe_meta),
        Outcome       = trimws(input$outcome_meta),
        NumeroOutput  = as.integer(input$numero_output_meta),
        Output        = trimws(input$output_meta),
        MV_Output     = trimws(input$mv_output_meta %||% ""),
        FechaRegistro = as.character(Sys.time()),
        stringsAsFactors = FALSE
      )
      
      actual <- valores$outputs_proyecto
      if (is.null(actual) || nrow(actual) == 0) {
        valores$outputs_proyecto <- nuevo
      } else {
        valores$outputs_proyecto <- rbind(actual, nuevo)
      }
      guardar_tabla("outputs_proyecto", valores$outputs_proyecto)
      showModal(modalDialog(title = "Éxito", "Producto/entregable registrado correctamente.", easyClose = TRUE))
    })
    
    observeEvent(input$actualizar_output_meta, {
      if (!isTRUE(modo_edicion_output()) || is.null(output_editando_id())) {
        showModal(modalDialog(title = "Error", "No hay producto/entregable en edición.", easyClose = TRUE))
        return()
      }
      idx <- which(valores$outputs_proyecto$ID == output_editando_id())
      if (length(idx) == 0) {
        showModal(modalDialog(title = "Error", "No se encontró el producto/entregable.", easyClose = TRUE))
        modo_edicion_output(FALSE); output_editando_id(NULL)
        return()
      }
      proyecto_sel <- valores$proyecto_global
      
      if (is.null(proyecto_sel) || !nzchar(proyecto_sel) ||
          proyecto_sel %in% c("No hay proyectos", "No hay proyectos aprobados")) {
        showModal(modalDialog(title = "Error", "Seleccione un proyecto activo.", easyClose = TRUE))
        return()
      }
      
      codigo_sel <- trimws(as.character(extraer_codigo(proyecto_sel)[1]))
      
      if (!is.na(codigo_sel) && nzchar(codigo_sel) && grepl("^PROY-", codigo_sel)) {
        identificador_proyecto <- codigo_sel
      } else {
        identificador_proyecto <- trimws(extraer_titulo_selector(proyecto_sel))
      }
      
      actual <- valores$outputs_proyecto
      actual[idx, "Proyecto"]      <- identificador_proyecto
      actual[idx, "NumeroOE"]      <- as.integer(input$oe_meta)
      actual[idx, "Outcome"]       <- trimws(input$outcome_meta)
      actual[idx, "NumeroOutput"]  <- as.integer(input$numero_output_meta)
      actual[idx, "Output"]        <- trimws(input$output_meta)
      actual[idx, "MV_Output"]     <- trimws(input$mv_output_meta %||% "")
      valores$outputs_proyecto <- actual
      guardar_tabla("outputs_proyecto", actual)
      modo_edicion_output(FALSE); output_editando_id(NULL)
      showModal(modalDialog(title = "Éxito", "Producto/entregable actualizado.", easyClose = TRUE))
    })
    
    observeEvent(input$eliminar_output_meta, {
      fila_sel <- input$tabla_outputs_meta_rows_selected
      if (length(fila_sel) == 0) {
        showModal(modalDialog(title = "Advertencia", "Seleccione un producto/entregable de la tabla.", easyClose = TRUE))
        return()
      }
      
      # Necesitamos el ID real del Output mostrado (filtrado)
      df_filtrado <- valores$outputs_proyecto
      proyecto_sel <- valores$proyecto_global
      if (!is.null(proyecto_sel) && nzchar(proyecto_sel) &&
          !proyecto_sel %in% c("No hay proyectos", "No hay proyectos aprobados")) {
        codigo_sel <- trimws(as.character(extraer_codigo(proyecto_sel)[1]))
        titulo_sel <- trimws(extraer_titulo_selector(proyecto_sel))
        df_filtrado <- df_filtrado %>%
          filter(
            (!is.na(codigo_sel) & nzchar(codigo_sel) &
               trimws(as.character(Proyecto)) == codigo_sel) |
              (!is.na(titulo_sel) & nzchar(titulo_sel) &
                 trimws(as.character(Proyecto)) == titulo_sel)
          )
      }
      df_filtrado <- df_filtrado %>% arrange(NumeroOE, NumeroOutput)
      
      if (fila_sel > nrow(df_filtrado)) return()
      
      output_id <- df_filtrado$ID[fila_sel]
      
      showModal(modalDialog(
        title = "Confirmar eliminación",
        tags$div(
          tags$p("¿Eliminar el siguiente producto/entregable?"),
          tags$hr(),
          tags$p(strong("OE:"), df_filtrado$NumeroOE[fila_sel]),
          tags$p(strong("Producto/entregable:"), df_filtrado$Output[fila_sel]),
          tags$p(style = "color:#dc3545;font-weight:bold;", "⚠ Esta acción no se puede deshacer.")
        ),
        footer = tagList(
          actionButton(ns("confirmar_eliminar_output_meta"), "Sí, eliminar", class = "btn-danger"),
          modalButton("Cancelar")
        )
      ))
      
      # Guardar ID para el confirm
      session$userData$output_a_eliminar <- output_id
    })
    
    observeEvent(input$confirmar_eliminar_output_meta, {
      output_id <- session$userData$output_a_eliminar
      if (is.null(output_id)) { removeModal(); return() }
      
      idx <- which(valores$outputs_proyecto$ID == output_id)
      if (length(idx) > 0) {
        valores$outputs_proyecto <- valores$outputs_proyecto[-idx, , drop = FALSE]
        guardar_tabla("outputs_proyecto", valores$outputs_proyecto)
      }
      session$userData$output_a_eliminar <- NULL
      removeModal()
      showNotification("Producto/entregable eliminado.", type = "warning")
    })
    
    observeEvent(input$limpiar_output_meta, {
      updateTextInput(session, "outcome_meta", value = "")
      updateNumericInput(session, "numero_output_meta", value = 1)
      updateTextAreaInput(session, "output_meta", value = "")
      updateTextAreaInput(session, "mv_output_meta", value = "")
      modo_edicion_output(FALSE); output_editando_id(NULL)
      showNotification("Formulario limpiado.", type = "default")
    })
    
    observeEvent(input$tabla_outputs_meta_rows_selected, {
      fila_sel <- input$tabla_outputs_meta_rows_selected
      if (length(fila_sel) == 0) return()
      
      df_filtrado <- valores$outputs_proyecto
      proyecto_sel <- valores$proyecto_global
      if (!is.null(proyecto_sel) && nzchar(proyecto_sel) &&
          !proyecto_sel %in% c("No hay proyectos", "No hay proyectos aprobados")) {
        codigo_sel <- trimws(as.character(extraer_codigo(proyecto_sel)[1]))
        titulo_sel <- trimws(extraer_titulo_selector(proyecto_sel))
        df_filtrado <- df_filtrado %>%
          filter(
            (!is.na(codigo_sel) & nzchar(codigo_sel) &
               trimws(as.character(Proyecto)) == codigo_sel) |
              (!is.na(titulo_sel) & nzchar(titulo_sel) &
                 trimws(as.character(Proyecto)) == titulo_sel)
          )
      }
      df_filtrado <- df_filtrado %>% arrange(NumeroOE, NumeroOutput)
      
      if (fila_sel > nrow(df_filtrado)) return()
      
      out <- df_filtrado[fila_sel, , drop = FALSE]
      modo_edicion_output(TRUE)
      output_editando_id(out$ID[1])
      updateSelectInput(session, "oe_meta", selected = as.character(out$NumeroOE[1]))
      updateTextInput(session, "outcome_meta", value = out$Outcome[1] %||% "")
      updateNumericInput(session, "numero_output_meta", value = out$NumeroOutput[1] %||% 1)
      updateTextAreaInput(session, "output_meta", value = out$Output[1] %||% "")
      updateTextAreaInput(session, "mv_output_meta", value = out$MV_Output[1] %||% "")
      showNotification("Producto/entregable cargado para edición", type = "warning")
    })
    
    # ─────────────────────────────────────────────
    # TABLA DE OUTPUTS
    # ─────────────────────────────────────────────
    output$tabla_outputs_meta <- renderDT({
      proyecto_sel <- valores$proyecto_global
      df <- valores$outputs_proyecto
      if (is.null(df) || nrow(df) == 0) {
        return(datatable(data.frame(Mensaje = "No hay productos/entregables registrados"),
                         options = list(dom = 't'), rownames = FALSE))
      }
      if (!is.null(proyecto_sel) && nzchar(proyecto_sel) &&
          !proyecto_sel %in% c("No hay proyectos", "No hay proyectos aprobados")) {
        
        codigo_sel <- trimws(as.character(extraer_codigo(proyecto_sel)[1]))
        titulo_sel <- trimws(extraer_titulo_selector(proyecto_sel))
        
        df <- df %>%
          filter(
            (!is.na(codigo_sel) & nzchar(codigo_sel) &
               trimws(as.character(Proyecto)) == codigo_sel) |
              (!is.na(titulo_sel) & nzchar(titulo_sel) &
                 trimws(as.character(Proyecto)) == titulo_sel)
          )
      }
      
      if (nrow(df) == 0) {
        return(datatable(data.frame(Mensaje = "No hay productos/entregables para este proyecto"),
                         options = list(dom = 't'), rownames = FALSE))
      }
      df_out <- df %>% arrange(NumeroOE, NumeroOutput)
      datatable(
        df_out %>% select(NumeroOE, Outcome, NumeroOutput, Output, MV_Output),
        selection = "single",
        options = list(scrollX = TRUE, pageLength = 10),
        rownames = FALSE,
        colnames = c("N° OE", "Efecto/beneficio", "N° producto", "Producto/entregable", "Medio de verificación del producto")
      )
    })
    
    # ─────────────────────────────────────────────
    # GUARDAR / LIMPIAR SECCIÓN 1
    # ─────────────────────────────────────────────
observeEvent(input$guardar_seccion1, {
      if (!nzchar(trimws(input$meta_total %||% ""))) {
        showNotification("Escriba la Meta Total.", type = "warning"); return()
      }
      seccion1_guardada(TRUE)
      showNotification("Meta Total registrada. Presione 'Guardar Proyecto' para conservar los cambios.",
                       type = "message", duration = 5)
    })
    
    observeEvent(input$limpiar_seccion1, {
      showModal(modalDialog(
        title = "Confirmar limpieza de Sección 1",
        "¿Está seguro de limpiar los datos de la Sección 1?",
        footer = tagList(
          actionButton(ns("confirmar_limpiar_seccion1"), "Sí, limpiar", class = "btn-danger"),
          modalButton("Cancelar")
        )
      ))
    })
    
    observeEvent(input$confirmar_limpiar_seccion1, {
      updateTextAreaInput(session, "meta_total", value = "")
      seccion1_guardada(FALSE)
      removeModal()
      showNotification("Sección 1 limpiada.", type = "warning")
    })
    
    # ─────────────────────────────────────────────
    # RESUMEN DEL PROYECTO
    # ─────────────────────────────────────────────
    output$resumen_proyecto_box <- renderUI({
      if (nrow(valores$proyectos) > 0) {
        tagList(
          br(),
          tags$div(class = "small-box",
                   style = "background-color: #d4edda; border-left: 5px solid #28a745; padding: 10px;",
                   tags$h5("📊 Resumen Actual", style = "margin-top:0; color:#155724;"),
                   tags$p(style = "margin-bottom:5px;",
                          tags$strong("Total:"), nrow(valores$proyectos)),
                   tags$p(style = "margin-bottom:0;",
                          tags$strong("Último registro:"),
                          format(as.POSIXct(valores$proyectos$FechaRegistro[nrow(valores$proyectos)]),
                                 "%d/%m/%Y %H:%M"))
          )
        )
      }
    })
    
    # ─────────────────────────────────────────────
    # DEVOLVER AL MÓDULO PADRE
    # ─────────────────────────────────────────────
    return(list(
      recolectar = function() list(MetaTotal = isolate(input$meta_total) %||% ""),
      cargar = function(p) updateTextAreaInput(session, "meta_total",
                                               value = as.character(valor_col(p, "MetaTotal", ""))),
      limpiar = function() { updateTextAreaInput(session, "meta_total", value = ""); seccion1_guardada(FALSE) },
      modo_edicion_output = modo_edicion_output,
      output_editando_id = output_editando_id,
      seccion1_guardada = seccion1_guardada
    ))
  })
}