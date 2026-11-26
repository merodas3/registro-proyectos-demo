# ============================================================
# MÓDULO: Registro de Gastos (Server) — sub-pestaña 3.3
# ============================================================
mod_gastos_server <- function(id, valores) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # ─────────────────────────────────────────────
    # ESTADOS LOCALES
    # ─────────────────────────────────────────────
    modo_edicion_gasto <- reactiveVal(FALSE)
    gasto_editando_id  <- reactiveVal(NULL)
    
    meses_gasto <- c("ene", "feb", "mar", "abr", "may", "jun",
                     "jul", "ago", "sep", "oct", "nov", "dic")
    
    # ─────────────────────────────────────────────
    # INDICADOR: PROYECTO ACTIVO
    # ─────────────────────────────────────────────
    output$proyecto_activo_gasto_ui <- renderUI({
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
        icon("receipt"),
        tags$strong(" Proyecto activo: "),
        proyecto_sel
      )
    })
    
    output$modo_edicion_gasto_indicador <- renderUI({
      if (isTRUE(modo_edicion_gasto())) {
        tags$div(class = "edit-mode", style = "padding:10px; margin-bottom:15px; border-radius:5px;",
                 icon("edit"), " MODO EDICIÓN - Editando gasto")
      }
    })
    
    # ─────────────────────────────────────────────
    # SELECTOR DINÁMICO DE ACTIVIDAD
    # ─────────────────────────────────────────────
    output$actividad_gasto_ui <- renderUI({
      proyecto_sel <- valores$proyecto_global
      
      if (is.null(proyecto_sel) || length(proyecto_sel) == 0 ||
          !nzchar(proyecto_sel) ||
          proyecto_sel %in% c("No hay proyectos", "No hay proyectos aprobados")) {
        return(selectInput(
          ns("actividad_gasto"),
          "Actividad a la que se liga el gasto:",
          choices = c("Seleccione un proyecto primero" = ""),
          width = "100%"
        ))
      }
      
      if (is.null(valores$cronograma) ||
          !is.data.frame(valores$cronograma) ||
          nrow(valores$cronograma) == 0 ||
          !"DescripcionProyecto" %in% names(valores$cronograma)) {
        return(selectInput(
          ns("actividad_gasto"),
          "Actividad a la que se liga el gasto:",
          choices = c("Este proyecto aún no tiene actividades en el cronograma" = ""),
          width = "100%"
        ))
      }
      
      crono_proyecto <- valores$cronograma %>%
        filter(!is.na(DescripcionProyecto),
               trimws(DescripcionProyecto) == trimws(proyecto_sel)) %>%
        arrange(NumeroOutput, NumeroActividad)
      
      if (nrow(crono_proyecto) == 0) {
        return(selectInput(
          ns("actividad_gasto"),
          "Actividad a la que se liga el gasto:",
          choices = c("No hay actividades para este proyecto. Regístrelas en Cronograma." = ""),
          width = "100%"
        ))
      }
      
      etiquetas <- paste0(
        "Out ", crono_proyecto$NumeroOutput,
        " | Act. ", crono_proyecto$NumeroActividad,
        " - ", crono_proyecto$ActividadesOutput
      )
      opciones <- setNames(crono_proyecto$ID, etiquetas)
      
      sel_actual <- isolate(input$actividad_gasto)
      if (is.null(sel_actual) || !nzchar(sel_actual) ||
          !sel_actual %in% unname(opciones)) {
        sel_actual <- unname(opciones)[1]
      }
      
      selectInput(
        ns("actividad_gasto"),
        "Actividad a la que se liga el gasto:",
        choices  = opciones,
        selected = sel_actual,
        width    = "100%"
      )
    })
    
    # ─────────────────────────────────────────────
    # INFO DEL OUTPUT SELECCIONADO
    # ─────────────────────────────────────────────
    output$info_output_gasto <- renderUI({
      req(input$actividad_gasto)
      if (is.null(input$actividad_gasto) || input$actividad_gasto == "") return(NULL)
      
      act <- valores$cronograma %>% filter(ID == input$actividad_gasto)
      if (nrow(act) == 0) return(NULL)
      
      numero_output <- act$NumeroOutput[1]
      output_desc   <- act$Output[1]
      
      if (is.na(numero_output) || is.null(output_desc) || is.na(output_desc) ||
          trimws(output_desc) == "") {
        return(
          tags$div(
            style = "background-color: #fff3cd; padding: 10px; border-radius: 5px; margin-top: 5px; border-left: 4px solid #ffc107;",
            icon("exclamation-triangle"),
            tags$strong(" Esta actividad no tiene un producto/entregable asociado.")
          )
        )
      }
      
      tags$div(
        style = "background-color: #d4edda; padding: 10px; border-radius: 5px; margin-top: 5px; border-left: 4px solid #28a745;",
        tags$strong(icon("bullseye"), " producto/entregable al que pertenece la actividad:"),
        tags$br(),
        tags$span(style = "font-weight: bold; color: #155724;",
                  paste0("Producto/entregable ", numero_output, ": ")),
        tags$span(style = "color: #155724;", output_desc)
      )
    })
    
    # ─────────────────────────────────────────────
    # INFO DE LA ACTIVIDAD SELECCIONADA
    # ─────────────────────────────────────────────
    output$info_actividad_gasto <- renderUI({
      req(input$actividad_gasto)
      act <- valores$cronograma %>% filter(ID == input$actividad_gasto)
      if (nrow(act) == 0) return(NULL)
      
      fecha_ini <- as.Date(act$FechaInicio[1])
      fecha_fin <- as.Date(act$FechaFin[1])
      
      tags$div(
        style = "background-color: #f8f9fa; padding: 10px; border-radius: 5px; margin-top: 5px; border-left: 4px solid #cc0000;",
        tags$strong("Periodo planificado de la actividad:"),
        paste(format(fecha_ini, "%B %Y"), "-", format(fecha_fin, "%B %Y")),
        tags$br(),
        tags$strong("Presupuesto total planificado:"),
        paste0("$ ", format(round(act$Total_Presupuesto[1], 2),
                            big.mark = ",", decimal.mark = "."))
      )
    })
    
    # ─────────────────────────────────────────────
    # TOTAL PRESUPUESTO EN VIVO
    # ─────────────────────────────────────────────
    output$indicador_total_gasto <- renderUI({
      valores_mes <- sapply(meses_gasto, function(m) {
        v <- input[[paste0(m, "_gasto")]]
        if (is.null(v) || is.na(v)) 0 else v
      })
      total <- sum(valores_mes, na.rm = TRUE)
      color <- if (total > 0) "#28a745" else "#6c757d"
      
      tags$div(
        style = paste0("font-size: 20px; font-weight: bold; color: ", color, ";"),
        paste0("$ ", format(total, big.mark = ",", decimal.mark = ".", nsmall = 2))
      )
    })
    
    # ─────────────────────────────────────────────
    # REGISTRAR GASTO
    # ─────────────────────────────────────────────
    observeEvent(input$agregar_gasto, {
      if (is.null(input$actividad_gasto) || input$actividad_gasto == "") {
        showModal(modalDialog(title = "Error",
                              "Seleccione la actividad a la que pertenece el gasto.",
                              easyClose = TRUE))
        return()
      }
      if (is.null(input$descripcion_gasto) || trimws(input$descripcion_gasto) == "") {
        showModal(modalDialog(title = "Error",
                              "Ingrese la descripción del gasto.",
                              easyClose = TRUE))
        return()
      }
      
      valores_mes <- sapply(meses_gasto, function(m) {
        v <- input[[paste0(m, "_gasto")]]
        if (is.null(v) || is.na(v)) 0 else as.numeric(v)
      })
      
      total_mensual <- sum(valores_mes, na.rm = TRUE)
      
      if (total_mensual <= 0) {
        showModal(modalDialog(
          title = "Error",
          "Debe registrar al menos un monto en la Distribución Mensual del Presupuesto.",
          easyClose = TRUE
        ))
        return()
      }
      
      act_id   <- input$actividad_gasto
      act_cron <- valores$cronograma %>% filter(ID == act_id)
      if (nrow(act_cron) == 0) {
        showModal(modalDialog(title = "Error",
                              "No se encontró la actividad seleccionada.",
                              easyClose = TRUE))
        return()
      }
      
      codigo <- trimws(as.character(act_cron$DescripcionProyecto[1]))
      if (is.na(codigo) || !nzchar(codigo)) codigo <- "(Sin proyecto)"
      
      anio_gasto <- as.integer(input$anio_gasto)
      if (is.na(anio_gasto)) anio_gasto <- as.integer(format(Sys.Date(), "%Y"))
      
      meses_con_monto <- which(valores_mes > 0)
      if (length(meses_con_monto) == 0) {
        showModal(modalDialog(title = "Error", "No hay meses con monto.", easyClose = TRUE))
        return()
      }
      
      id_base <- generar_id("G")
      
      registros_nuevos <- lapply(meses_con_monto, function(m) {
        data.frame(
          ID                     = paste0(id_base, "_", sprintf("%02d", m)),
          Proyecto               = codigo,
          ActividadCronogramaID  = act_id,
          NumeroActividad        = act_cron$NumeroActividad[1],
          DescripcionGasto       = input$descripcion_gasto,
          PresupuestoPlanificado = as.numeric(valores_mes[m]),
          Fecha                  = as.character(as.Date(sprintf("%d-%02d-01", anio_gasto, m))),
          PartidaPresupuestaria  = input$partida_presupuestaria,
          TiposGasto             = input$tipos_gasto,
          FechaRegistro          = as.character(Sys.time()),
          stringsAsFactors       = FALSE
        )
      })
      
      registros_nuevos <- do.call(rbind, registros_nuevos)
      
      if (nrow(valores$gastos) == 0) {
        valores$gastos <- registros_nuevos
      } else {
        valores$gastos <- rbind(valores$gastos, registros_nuevos)
      }
      guardar_tabla("gastos", valores$gastos)
      
      updateTextInput(session, "descripcion_gasto", value = "")
      updateTextInput(session, "partida_presupuestaria", value = "")
      for (m in meses_gasto) {
        updateNumericInput(session, paste0(m, "_gasto"), value = 0)
      }
      
      showModal(modalDialog(
        title = "Éxito",
        paste0("Gasto registrado en ", length(meses_con_monto),
               " mes(es) del año ", anio_gasto,
               " — Total distribuido: $ ",
               format(total_mensual, big.mark = ",", nsmall = 2)),
        easyClose = TRUE
      ))
    })
    
    # ─────────────────────────────────────────────
    # CARGAR GASTO PARA EDITAR
    # ─────────────────────────────────────────────
    observeEvent(input$modo_edicion_gasto, {
      fila_sel <- input$tabla_gastos_rows_selected
      if (length(fila_sel) == 0) {
        showModal(modalDialog(title = "Seleccionar",
                              "Seleccione un gasto de la tabla.", easyClose = TRUE))
        return()
      }
      
      g <- valores$gastos[fila_sel, ]
      modo_edicion_gasto(TRUE)
      gasto_editando_id(g$ID)
      
      updateTextInput(session, "descripcion_gasto", value = g$DescripcionGasto)
      updateSelectInput(session, "anio_gasto",
                        selected = as.integer(format(as.Date(g$Fecha), "%Y")))
      updateTextInput(session, "partida_presupuestaria", value = g$PartidaPresupuestaria)
      updateSelectInput(session, "tipos_gasto", selected = g$TiposGasto)
      
      showNotification("Gasto cargado para edición", type = "warning")
    })
    
    observeEvent(input$actualizar_gasto, {
      if (!isTRUE(modo_edicion_gasto())) return()
      idx <- which(valores$gastos$ID == gasto_editando_id())
      if (length(idx) == 0) return()
      
      valores$gastos[idx, "DescripcionGasto"] <- input$descripcion_gasto
      valores$gastos[idx, "PartidaPresupuestaria"] <- input$partida_presupuestaria
      valores$gastos[idx, "TiposGasto"] <- input$tipos_gasto
      
      fecha_gasto <- as.Date(paste(input$anio_gasto, "01", "01", sep = "-"))
      valores$gastos[idx, "Fecha"] <- as.character(fecha_gasto)
      
      guardar_tabla("gastos", valores$gastos)
      modo_edicion_gasto(FALSE)
      gasto_editando_id(NULL)
      showModal(modalDialog(title = "Éxito", "Gasto actualizado", easyClose = TRUE))
    })
    
    # ─────────────────────────────────────────────
    # ELIMINAR GASTO
    # ─────────────────────────────────────────────
    observeEvent(input$eliminar_gasto, {
      fila_sel <- input$tabla_gastos_rows_selected
      if (length(fila_sel) == 0) return()
      valores$gastos <- valores$gastos[-fila_sel, ]
      guardar_tabla("gastos", valores$gastos)
      showNotification("Gasto eliminado", type = "warning")
    })
    
    observeEvent(input$cancelar_edicion_gasto, {
      modo_edicion_gasto(FALSE)
      gasto_editando_id(NULL)
    })
    
    observeEvent(input$limpiar_gasto, {
      updateTextInput(session, "descripcion_gasto", value = "")
      updateTextInput(session, "partida_presupuestaria", value = "")
      for (m in meses_gasto) {
        updateNumericInput(session, paste0(m, "_gasto"), value = 0)
      }
    })
    
    # ─────────────────────────────────────────────
    # TABLA DE GASTOS
    # ─────────────────────────────────────────────
    output$tabla_gastos <- renderDT({
      
      if (is.null(valores$gastos) ||
          !is.data.frame(valores$gastos) ||
          nrow(valores$gastos) == 0 ||
          !"Proyecto" %in% names(valores$gastos)) {
        return(datatable(
          data.frame(Mensaje = "No hay gastos registrados"),
          options = list(dom = 't'), rownames = FALSE
        ))
      }
      
      gastos_filtrados <- valores$gastos
      
      if (!is.null(valores$proyecto_global) &&
          length(valores$proyecto_global) > 0 &&
          nzchar(valores$proyecto_global) &&
          !valores$proyecto_global %in% c("No hay proyectos", "No hay proyectos aprobados")) {
        codigo_sel <- trimws(as.character(extraer_codigo(valores$proyecto_global)[1]))
        if (nzchar(codigo_sel)) {
          gastos_filtrados <- gastos_filtrados %>%
            filter(trimws(as.character(Proyecto)) == codigo_sel)
        }
      }
      
      if (nrow(gastos_filtrados) == 0) {
        return(datatable(
          data.frame(Mensaje = "No hay gastos registrados para este proyecto"),
          options = list(dom = 't'), rownames = FALSE
        ))
      }
      
      meses_es <- c(
        "Enero", "Febrero", "Marzo", "Abril", "Mayo", "Junio",
        "Julio", "Agosto", "Septiembre", "Octubre", "Noviembre", "Diciembre"
      )
      
      datos <- gastos_filtrados %>%
        mutate(
          Codigo = sapply(as.character(Proyecto), function(x) {
            cod <- trimws(extraer_codigo(x))
            if (is.na(cod) || !grepl("^PROY-", cod)) "" else cod
          }),
          FechaDate = as.Date(Fecha),
          Mes       = meses_es[as.integer(format(FechaDate, "%m"))],
          Anio      = as.integer(format(FechaDate, "%Y")),
          Grupo     = paste0(Codigo, " · Act. ", NumeroActividad)
        ) %>%
        arrange(Codigo, NumeroActividad, FechaDate) %>%
        select(Grupo, NumeroActividad, DescripcionGasto,
               PresupuestoPlanificado, Mes, Anio,
               PartidaPresupuestaria, TiposGasto)
      
      datatable(
        datos,
        selection  = "single",
        extensions = c("RowGroup"),
        options = list(
          scrollX    = TRUE,
          pageLength = 20,
          rowGroup   = list(
            dataSrc = 0,
            startRender = DT::JS(
              "function(rows, group) {
               return $('<tr/>').append('<td colspan=\"7\" style=\"background-color:#fde2e2; font-weight:bold; padding:8px; border-top:2px solid #cc0000;\">' + group + '</td>');
             }"
            )
          ),
          columnDefs = list(list(visible = FALSE, targets = 0))
        ),
        rownames = FALSE,
        colnames = c("Grupo", "N° Actividad", "Descripción Gasto",
                     "Monto ($)", "Mes", "Año",
                     "Partida Presupuestaria", "Tipos de Gasto")
      ) %>%
        formatCurrency("PresupuestoPlanificado",
                       currency = "$", interval = 3, mark = ",", digits = 2)
    })
    
    # ─────────────────────────────────────────────
    # TABLA DISTRIBUCIÓN MENSUAL DE GASTOS
    # ─────────────────────────────────────────────
    output$tabla_distribucion_mensual_gastos <- renderDT({
      
      if (is.null(valores$gastos) ||
          !is.data.frame(valores$gastos) ||
          nrow(valores$gastos) == 0 ||
          !"Proyecto" %in% names(valores$gastos)) {
        return(datatable(
          data.frame(Mensaje = "No hay gastos registrados en el sistema"),
          options = list(dom = 't'), rownames = FALSE
        ))
      }
      
      proyecto_sel <- valores$proyecto_global
      if (is.null(proyecto_sel) || length(proyecto_sel) == 0 ||
          proyecto_sel %in% c("", "No hay proyectos", "No hay proyectos aprobados")) {
        return(datatable(
          data.frame(Mensaje = "Seleccione un proyecto para ver su distribución mensual."),
          options = list(dom = 't'), rownames = FALSE
        ))
      }
      
      crono_proyecto <- valores$cronograma %>%
        filter(trimws(DescripcionProyecto) == trimws(proyecto_sel))
      
      if (nrow(crono_proyecto) == 0) {
        return(datatable(
          data.frame(Mensaje = "No hay actividades registradas para este proyecto."),
          options = list(dom = 't'), rownames = FALSE
        ))
      }
      
      codigo_sel <- trimws(as.character(extraer_codigo(proyecto_sel)[1]))
      gastos_proyecto <- valores$gastos %>%
        filter(trimws(as.character(Proyecto)) == codigo_sel)
      
      if (nrow(gastos_proyecto) == 0) {
        return(datatable(
          data.frame(Mensaje = "No hay gastos registrados para este proyecto."),
          options = list(dom = 't'), rownames = FALSE
        ))
      }
      
      meses_labels <- c("Ene","Feb","Mar","Abr","May","Jun",
                        "Jul","Ago","Sep","Oct","Nov","Dic")
      
      gastos_proyecto <- gastos_proyecto %>%
        mutate(
          FechaDate = suppressWarnings(as.Date(Fecha)),
          Mes_num   = as.integer(format(FechaDate, "%m"))
        )
      
      df_rows <- list()
      
      for (i in seq_len(nrow(crono_proyecto))) {
        act    <- crono_proyecto[i, ]
        act_id <- act$ID
        
        g_act <- gastos_proyecto %>% filter(ActividadCronogramaID == act_id)
        
        fila <- data.frame(
          `N°` = act$NumeroActividad,
          Actividad = act$ActividadesOutput,
          `Presupuesto Total ($)` = round(as.numeric(act$Total_Presupuesto), 2),
          check.names = FALSE,
          stringsAsFactors = FALSE
        )
        
        for (j in 1:12) {
          monto_mes <- sum(g_act$PresupuestoPlanificado[g_act$Mes_num == j], na.rm = TRUE)
          fila[[meses_labels[j]]] <- round(monto_mes, 2)
        }
        
        fila$`Total Gastos ($)` <- round(sum(g_act$PresupuestoPlanificado, na.rm = TRUE), 2)
        
        df_rows[[length(df_rows) + 1]] <- fila
      }
      
      df_act <- do.call(rbind, df_rows)
      
      fila_suma <- data.frame(
        `N°` = NA,
        Actividad = "SUMATORIA",
        `Presupuesto Total ($)` = round(sum(df_act$`Presupuesto Total ($)`, na.rm = TRUE), 2),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
      for (lbl in meses_labels) {
        fila_suma[[lbl]] <- round(sum(df_act[[lbl]], na.rm = TRUE), 2)
      }
      fila_suma$`Total Gastos ($)` <- round(sum(df_act$`Total Gastos ($)`, na.rm = TRUE), 2)
      
      df_final <- rbind(df_act, fila_suma)
      
      datatable(
        df_final,
        options = list(
          scrollX = TRUE, pageLength = 20, dom = 't', ordering = FALSE,
          columnDefs = list(
            list(className = 'dt-center', targets = c(0, 2:(2 + 12 + 1))),
            list(className = 'dt-left',   targets = 1)
          )
        ),
        rownames = FALSE,
        colnames = c("N°", "Actividad", "Presupuesto Total ($)",
                     meses_labels, "Total Gastos ($)")
      ) %>%
        formatCurrency(
          columns = c("Presupuesto Total ($)", meses_labels, "Total Gastos ($)"),
          currency = "$", interval = 3, mark = ",", digits = 2
        ) %>%
        formatStyle(
          columns = "Actividad", target = "row",
          fontWeight = styleEqual("SUMATORIA", "bold"),
          backgroundColor = styleEqual("SUMATORIA", "#d4edda")
        ) %>%
        formatStyle(
          columns = c("Presupuesto Total ($)", meses_labels, "Total Gastos ($)"),
          fontWeight = "bold"
        )
    })
    
    # ─────────────────────────────────────────────
    # VALUE BOXES
    # ─────────────────────────────────────────────
    output$vb_total_presupuesto_actividades <- renderValueBox({
      proyecto_sel <- valores$proyecto_global
      if (is.null(proyecto_sel) || length(proyecto_sel) == 0 ||
          proyecto_sel %in% c("", "No hay proyectos", "No hay proyectos aprobados")) {
        return(valueBox("—", "Presupuesto total en cronograma",
                        icon = icon("clipboard-list"), color = "black"))
      }
      
      crono_proyecto <- valores$cronograma %>%
        filter(trimws(DescripcionProyecto) == trimws(proyecto_sel))
      
      total_ppto <- round(sum(as.numeric(crono_proyecto$Total_Presupuesto), na.rm = TRUE), 2)
      
      valueBox(
        value = paste0("$ ", format(total_ppto, big.mark = ",",
                                    decimal.mark = ".", nsmall = 2)),
        subtitle = "Presupuesto total en cronograma",
        icon = icon("clipboard-list"),
        color = "blue"
      )
    })
    
    output$vb_total_gastos_registrados <- renderValueBox({
      if (is.null(valores$gastos) || nrow(valores$gastos) == 0) {
        return(valueBox("—", "Gastos registrados",
                        icon = icon("money-bill-wave"), color = "black"))
      }
      
      proyecto_sel <- valores$proyecto_global
      if (is.null(proyecto_sel) || length(proyecto_sel) == 0 ||
          proyecto_sel %in% c("", "No hay proyectos", "No hay proyectos aprobados")) {
        return(valueBox("—", "Gastos registrados",
                        icon = icon("money-bill-wave"), color = "black"))
      }
      
      codigo_sel <- trimws(as.character(extraer_codigo(proyecto_sel)[1]))
      gastos_proyecto <- valores$gastos %>%
        filter(trimws(as.character(Proyecto)) == codigo_sel)
      
      total_gastos <- round(sum(as.numeric(gastos_proyecto$PresupuestoPlanificado), na.rm = TRUE), 2)
      
      valueBox(
        value = paste0("$ ", format(total_gastos, big.mark = ",",
                                    decimal.mark = ".", nsmall = 2)),
        subtitle = "Gastos registrados",
        icon = icon("money-bill-wave"),
        color = "green"
      )
    })
    
    output$vb_diferencia_presupuesto <- renderValueBox({
      if (is.null(valores$gastos) || nrow(valores$gastos) == 0 ||
          is.null(valores$cronograma) || nrow(valores$cronograma) == 0) {
        return(valueBox("—", "Diferencia (Cronograma - Gastos)",
                        icon = icon("balance-scale"), color = "black"))
      }
      
      proyecto_sel <- valores$proyecto_global
      if (is.null(proyecto_sel) || length(proyecto_sel) == 0 ||
          proyecto_sel %in% c("", "No hay proyectos", "No hay proyectos aprobados")) {
        return(valueBox("—", "Diferencia (Cronograma - Gastos)",
                        icon = icon("balance-scale"), color = "black"))
      }
      
      codigo_sel <- trimws(as.character(extraer_codigo(proyecto_sel)[1]))
      
      crono_proyecto <- valores$cronograma %>%
        filter(trimws(DescripcionProyecto) == trimws(proyecto_sel))
      gastos_proyecto <- valores$gastos %>%
        filter(trimws(as.character(Proyecto)) == codigo_sel)
      
      total_ppto   <- sum(as.numeric(crono_proyecto$Total_Presupuesto), na.rm = TRUE)
      total_gastos <- sum(as.numeric(gastos_proyecto$PresupuestoPlanificado), na.rm = TRUE)
      diferencia   <- round(total_ppto - total_gastos, 2)
      
      color_vb <- if (abs(diferencia) < 0.01) "green"
      else if (diferencia > 0) "yellow"
      else "red"
      
      valueBox(
        value = paste0("$ ", format(diferencia, big.mark = ",",
                                    decimal.mark = ".", nsmall = 2)),
        subtitle = "Diferencia (Cronograma - Gastos)",
        icon = icon("balance-scale"),
        color = color_vb
      )
    })
    
    # ─────────────────────────────────────────────
    # DEVOLVER AL MÓDULO PADRE
    # ─────────────────────────────────────────────
    return(list(
      modo_edicion_gasto = modo_edicion_gasto,
      gasto_editando_id = gasto_editando_id
    ))
  })
}