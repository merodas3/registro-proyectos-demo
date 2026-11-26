# ============================================================
# MÓDULO: Matriz de Coordinación de Recursos (Server) — sub-pestaña 4.3
# ============================================================
mod_matriz_coordinacion_server <- function(id, valores, ppto_interno_handles, ppto_externo_handles) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # ─────────────────────────────────────────────
    # HELPERS: SUBTOTALES DEL PRESUPUESTO INTERNO
    # ─────────────────────────────────────────────
    obtener_subtotales_rubros <- reactive({
      # Las entradas viven en el módulo de Presupuesto Interno (otro espacio de nombres)
      ent_int <- ppto_interno_handles$entradas
      
      th_ids  <- ppto_interno_handles$th_ids()
      ss_ids  <- ppto_interno_handles$ss_ids()
      ps_ids  <- ppto_interno_handles$ps_ids()
      cap_ids <- ppto_interno_handles$cap_ids()
      eq_ids  <- ppto_interno_handles$eq_ids()
      rb_ids  <- ppto_interno_handles$rb_ids()
      ms_ids  <- ppto_interno_handles$ms_ids()
      pe_ids  <- ppto_interno_handles$pe_ids()
      ot_ids  <- ppto_interno_handles$ot_ids()
      
      # 1. Talento Humano
      th_total <- 0
      for (id_x in th_ids) {
        t <- ent_int[[paste0(id_x, "_tiempo")]]
        c <- ent_int[[paste0(id_x, "_costo_mensual")]]
        if (!is.null(t) && length(t) > 0 && !is.na(t)) {
          th_total <- th_total + (t * (if (!is.null(c) && length(c) > 0 && !is.na(c)) c else 0))
        }
      }
      
      # 2. Subcontratos
      ss_total <- 0
      for (id_x in ss_ids) {
        v <- ent_int[[paste0(id_x, "_precio")]]
        if (!is.null(v) && length(v) > 0 && !is.na(v)) ss_total <- ss_total + v
      }
      
      # 3. Pasajes
      ps_total <- 0
      for (id_x in ps_ids) {
        v <- ent_int[[paste0(id_x, "_costo")]]
        if (!is.null(v) && length(v) > 0 && !is.na(v)) ps_total <- ps_total + v
      }
      
      # 4. Capacitaciones
      cap_total <- 0
      for (id_x in cap_ids) {
        v <- ent_int[[paste0(id_x, "_costo")]]
        if (!is.null(v) && length(v) > 0 && !is.na(v)) cap_total <- cap_total + v
      }
      
      # 5. Equipos
      eq_total <- 0
      for (id_x in eq_ids) {
        cant <- ent_int[[paste0(id_x, "_cantidad")]]
        prec <- ent_int[[paste0(id_x, "_precio")]]
        cant <- if (!is.null(cant) && length(cant) > 0 && !is.na(cant)) cant else 0
        prec <- if (!is.null(prec) && length(prec) > 0 && !is.na(prec)) prec else 0
        eq_total <- eq_total + (cant * prec)
      }
      
      # 6. Recursos Bibliográficos
      rb_total <- 0
      for (id_x in rb_ids) {
        cant <- ent_int[[paste0(id_x, "_cantidad")]]
        prec <- ent_int[[paste0(id_x, "_precio")]]
        cant <- if (!is.null(cant) && length(cant) > 0 && !is.na(cant)) cant else 0
        prec <- if (!is.null(prec) && length(prec) > 0 && !is.na(prec)) prec else 0
        rb_total <- rb_total + (cant * prec)
      }
      
      # 7. Materiales
      ms_total <- 0
      for (id_x in ms_ids) {
        cant <- ent_int[[paste0(id_x, "_cantidad")]]
        prec <- ent_int[[paste0(id_x, "_precio")]]
        cant <- if (!is.null(cant) && length(cant) > 0 && !is.na(cant)) cant else 0
        prec <- if (!is.null(prec) && length(prec) > 0 && !is.na(prec)) prec else 0
        ms_total <- ms_total + (cant * prec)
      }
      
      # 8. Publicaciones
      pe_total <- 0
      for (id_x in pe_ids) {
        v <- ent_int[[paste0(id_x, "_precio")]]
        if (!is.null(v) && length(v) > 0 && !is.na(v)) pe_total <- pe_total + v
      }
      
      # 10. Propiedad intelectual (bases v6)
      pi_total <- 0
      for (id_x in tryCatch(ppto_interno_handles$pi_ids(), error = function(e) character(0))) {
        v <- ent_int[[paste0(id_x, "_precio")]]
        if (!is.null(v) && length(v) > 0 && !is.na(v)) pi_total <- pi_total + v
      }

      # 9. Otros
      ot_total <- 0
      for (id_x in ot_ids) {
        v <- ent_int[[paste0(id_x, "_precio")]]
        if (!is.null(v) && length(v) > 0 && !is.na(v)) ot_total <- ot_total + v
      }
      
      list(
        "Talento Humano - Contrataciones"    = th_total,
        "Subcontratos y servicios"           = ss_total,
        "Pasajes y subsistencias"            = ps_total,
        "Capacitaciones"                     = cap_total,
        "Equipos"                            = eq_total,
        "Recursos Bibliográficos - Software" = rb_total,
        "Materiales y Suministros"           = ms_total,
        "Publicaciones"                      = pe_total,
        "Otro tipo de gastos"                = ot_total,
        "Propiedad intelectual"              = pi_total
      )
    })
    
    # ─────────────────────────────────────────────
    # HELPERS: APORTES EXTERNOS
    # ─────────────────────────────────────────────
    obtener_aportes_externos <- reactive({
      ent_ext <- ppto_externo_handles$entradas
      ids <- ppto_externo_handles$inst_ids()
      if (length(ids) == 0) {
        return(data.frame(
          Nombre = character(0),
          AporteEfectivo = numeric(0),
          AporteValorado = numeric(0),
          stringsAsFactors = FALSE
        ))
      }
      
      filas <- list()
      for (id_x in ids) {
        nombre <- ent_ext[[paste0(id_x, "_nombre")]]
        ae <- ent_ext[[paste0(id_x, "_aporte_efectivo")]]
        av <- ent_ext[[paste0(id_x, "_aporte_valorado")]]
        
        nombre <- if (!is.null(nombre) && length(nombre) > 0 && !is.na(nombre)) nombre else "(Sin nombre)"
        ae     <- if (!is.null(ae) && length(ae) > 0 && !is.na(ae)) as.numeric(ae) else 0
        av     <- if (!is.null(av) && length(av) > 0 && !is.na(av)) as.numeric(av) else 0
        
        filas[[length(filas) + 1]] <- data.frame(
          Nombre = nombre,
          AporteEfectivo = ae,
          AporteValorado = av,
          stringsAsFactors = FALSE
        )
      }
      do.call(rbind, filas)
    })
    
    # ─────────────────────────────────────────────
    # DATOS DE LA MATRIZ (reactivo)
    # ─────────────────────────────────────────────
    matriz_excel_data <- reactive({
      
      subtotales <- obtener_subtotales_rubros()
      externos   <- obtener_aportes_externos()
      
      filas <- list()
      num <- 0
      
      # ---- APORTE EXTERNO ----
      if (nrow(externos) > 0) {
        for (i in seq_len(nrow(externos))) {
          num <- num + 1
          filas[[length(filas) + 1]] <- data.frame(
            Categoria = if (i == 1) "APORTE EXTERNO" else "",
            No = num,
            Rubro = paste0("Fondos Externos (fuente) - ", externos$Nombre[i]),
            AporteEfectivo = externos$AporteEfectivo[i],
            AporteValorado = externos$AporteValorado[i],
            stringsAsFactors = FALSE
          )
        }
      } else {
        num <- num + 1
        filas[[length(filas) + 1]] <- data.frame(
          Categoria = "APORTE EXTERNO",
          No = num,
          Rubro = "Fondos Externos - (Sin contraparte registrada)",
          AporteEfectivo = 0,
          AporteValorado = 0,
          stringsAsFactors = FALSE
        )
      }
      
      # ---- APORTE UCACUE ----
      # Talento humano docente (horas asignadas): aporte VALORADO (Dirección de Talento Humano)
      num <- num + 1
      filas[[length(filas) + 1]] <- data.frame(
        Categoria = "APORTE UCACUE", No = num,
        Rubro = "Talento Humano Docente (horas asignadas)",
        AporteEfectivo = 0,
        AporteValorado = tryCatch(ppto_interno_handles$total_td(), error = function(e) 0),
        stringsAsFactors = FALSE
      )
      # Demás rubros: aporte EFECTIVO financiado por la Dirección de Investigación
      rubros_nombres <- names(subtotales)
      for (i in seq_along(rubros_nombres)) {
        num <- num + 1
        filas[[length(filas) + 1]] <- data.frame(
          Categoria = "",
          No = num,
          Rubro = rubros_nombres[i],
          AporteEfectivo = subtotales[[rubros_nombres[i]]],
          AporteValorado = 0,
          stringsAsFactors = FALSE
        )
      }
      
      df <- do.call(rbind, filas)
      
      # Totales
      df$Total <- df$AporteEfectivo + df$AporteValorado
      total_general <- sum(df$Total, na.rm = TRUE)
      
      df$Porcentaje <- if (total_general > 0) {
        round((df$Total / total_general) * 100, 2)
      } else {
        0
      }
      
      # Fila de total
      fila_total <- data.frame(
        Categoria = "Total",
        No = "",
        Rubro = "",
        AporteEfectivo = sum(df$AporteEfectivo, na.rm = TRUE),
        AporteValorado = sum(df$AporteValorado, na.rm = TRUE),
        Total = sum(df$Total, na.rm = TRUE),
        Porcentaje = 100,
        stringsAsFactors = FALSE
      )
      
      df_final <- rbind(df, fila_total)
      
      # Atributos para los value boxes
      attr(df_final, "total_efectivo") <- sum(df$AporteEfectivo, na.rm = TRUE)
      attr(df_final, "total_valorado") <- sum(df$AporteValorado, na.rm = TRUE)
      attr(df_final, "total_general")  <- total_general
      
      # Totales por categoría
      idx_ext <- which(df$Categoria == "APORTE EXTERNO" |
                         (df$Categoria == "" & grepl("Fondos Externos", df$Rubro, fixed = TRUE)))
      idx_uc  <- which(df$Categoria == "APORTE UCACUE" |
                         (df$Categoria == "" & !grepl("Fondos Externos", df$Rubro, fixed = TRUE) & df$No != ""))
      
      total_externo <- if (length(idx_ext) > 0) {
        sum(as.numeric(df$Total[idx_ext]), na.rm = TRUE)
      } else 0
      
      total_uc <- if (length(idx_uc) > 0) {
        sum(as.numeric(df$Total[idx_uc]), na.rm = TRUE)
      } else 0
      
      attr(df_final, "total_externo") <- total_externo
      attr(df_final, "total_uc")      <- total_uc
      
      df_final
    })
    
    # ─────────────────────────────────────────────
    # TABLA MATRIZ
    # ─────────────────────────────────────────────
    output$tabla_matriz_excel <- renderDT({
      df <- matriz_excel_data()
      
      if (is.null(df) || nrow(df) == 0) {
        return(datatable(
          data.frame(Mensaje = "No hay datos"),
          options = list(dom = 't'),
          rownames = FALSE
        ))
      }
      
      df_show <- df %>%
        select(Categoria, No, Rubro, AporteEfectivo, AporteValorado, Porcentaje, Total)
      
      datatable(
        df_show,
        options = list(
          dom = 't',
          pageLength = 30,
          ordering = FALSE,
          columnDefs = list(
            list(className = 'dt-center', targets = c(0, 1, 5)),
            list(className = 'dt-right',  targets = c(3, 4, 6))
          )
        ),
        rownames = FALSE,
        colnames = c("Categoría", "No.", "RUBROS",
                     "APORTE EFECTIVO ($)", "APORTE VALORADO ($)",
                     "PORCENTAJE (%)", "TOTAL PRESUPUESTO ($)")
      ) %>%
        formatCurrency(c("AporteEfectivo", "AporteValorado", "Total"),
                       currency = "$", interval = 3, mark = ",", digits = 2) %>%
        formatString(columns = "Porcentaje", suffix = " %") %>%
        formatStyle("Categoria",
                    target = "row",
                    fontWeight = styleEqual(
                      c("APORTE EXTERNO", "APORTE UCACUE", "Total"),
                      c("bold", "bold", "bold")
                    ),
                    backgroundColor = styleEqual(
                      c("APORTE EXTERNO", "APORTE UCACUE", "Total"),
                      c("#dbeafe", "#fef3c7", "#d4edda")
                    ))
    })
    
    # ─────────────────────────────────────────────
    # VALUE BOXES
    # ─────────────────────────────────────────────
    output$vb_aporte_externo <- renderValueBox({
      df <- matriz_excel_data()
      total <- if (is.null(df)) 0 else (attr(df, "total_externo") %||% 0)
      valueBox(
        value = paste0("$ ", format(round(total, 2), big.mark = ",", nsmall = 2)),
        subtitle = "APORTE EXTERNO",
        icon = icon("handshake"),
        color = "green"
      )
    })
    
    output$vb_aporte_uc <- renderValueBox({
      df <- matriz_excel_data()
      total <- if (is.null(df)) 0 else (attr(df, "total_uc") %||% 0)
      valueBox(
        value = paste0("$ ", format(round(total, 2), big.mark = ",", nsmall = 2)),
        subtitle = "APORTE UCACUE",
        icon = icon("university"),
        color = "blue"
      )
    })
    
    output$vb_total_efectivo <- renderValueBox({
      df <- matriz_excel_data()
      total <- if (is.null(df)) 0 else (attr(df, "total_efectivo") %||% 0)
      valueBox(
        value = paste0("$ ", format(round(total, 2), big.mark = ",", nsmall = 2)),
        subtitle = "TOTAL APORTE EFECTIVO",
        icon = icon("money-bill-wave"),
        color = "yellow"
      )
    })
    
    output$vb_total_general_matriz <- renderValueBox({
      df <- matriz_excel_data()
      total <- if (is.null(df)) 0 else (attr(df, "total_general") %||% 0)
      valueBox(
        value = paste0("$ ", format(round(total, 2), big.mark = ",", nsmall = 2)),
        subtitle = "TOTAL PRESUPUESTO",
        icon = icon("dollar-sign"),
        color = "red"
      )
    })
    
    # ─────────────────────────────────────────────
    # ACTUALIZAR MATRIZ
    # ─────────────────────────────────────────────
    observeEvent(input$actualizar_matriz, {
      showNotification("Matriz actualizada con los datos actuales.",
                       type = "message")
    })
    
    # ─────────────────────────────────────────────
    # GUARDAR FIRMAS
    # ─────────────────────────────────────────────
    observeEvent(input$guardar_matriz_firmas, {
      proyecto_sel <- valores$proyecto_global
      
      if (!is.null(proyecto_sel) && nzchar(proyecto_sel) &&
          !proyecto_sel %in% c("No hay proyectos", "No hay proyectos aprobados")) {
        codigo_sel <- trimws(as.character(extraer_codigo(proyecto_sel)[1]))
        idx <- which(trimws(as.character(valores$proyectos$Codigo)) == codigo_sel)
        
        if (length(idx) > 0) {
          if (!"MatrizCedulaDirector" %in% names(valores$proyectos)) {
            valores$proyectos$MatrizCedulaDirector <- ""
          }
          if (!"MatrizNombreDirector" %in% names(valores$proyectos)) {
            valores$proyectos$MatrizNombreDirector <- ""
          }
          valores$proyectos$MatrizCedulaDirector[idx[1]] <- input$matriz_cedula_director %||% ""
          valores$proyectos$MatrizNombreDirector[idx[1]] <- input$matriz_nombre_director %||% ""
          guardar_tabla("proyectos", valores$proyectos)
          
          showNotification("Firmas guardadas correctamente.", type = "message")
        }
      } else {
        showNotification("Seleccione un proyecto activo para guardar las firmas.",
                         type = "warning")
      }
    })
    
    # ─────────────────────────────────────────────
    # DESCARGAR MATRIZ (Excel ANEXO III)
    # ─────────────────────────────────────────────
    output$descargar_matriz <- downloadHandler(
      filename = function() {
        paste0("matriz_coordinacion_", Sys.Date(), ".xlsx")
      },
      content = function(file) {
        wb <- openxlsx::createWorkbook()
        openxlsx::addWorksheet(wb, "Matriz Coordinación")
        
        # ---- Encabezados ----
        openxlsx::writeData(wb, "Matriz Coordinación",
                            "Jefatura de Investigación",
                            startRow = 1, startCol = 1)
        openxlsx::writeData(wb, "Matriz Coordinación",
                            "ANEXO III",
                            startRow = 2, startCol = 1)
        openxlsx::writeData(wb, "Matriz Coordinación",
                            "3. PRESUPUESTO POR FUENTE DE FINANCIAMIENTO",
                            startRow = 2, startCol = 4)
        
        # ---- Encabezados de columnas ----
        openxlsx::writeData(wb, "Matriz Coordinación", "No.", startRow = 4, startCol = 2)
        openxlsx::writeData(wb, "Matriz Coordinación", "RUBROS", startRow = 4, startCol = 3)
        openxlsx::writeData(wb, "Matriz Coordinación", "APORTE EFECTIVO", startRow = 4, startCol = 4)
        openxlsx::writeData(wb, "Matriz Coordinación", "APORTE VALORADO", startRow = 4, startCol = 7)
        openxlsx::writeData(wb, "Matriz Coordinación", "PORCENTAJE", startRow = 4, startCol = 10)
        openxlsx::writeData(wb, "Matriz Coordinación", "TOTAL PRESUPUESTO", startRow = 4, startCol = 13)
        
        # ---- Datos ----
        df <- matriz_excel_data()
        df_export <- df %>%
          select(Categoria, No, Rubro, AporteEfectivo, AporteValorado, Porcentaje, Total)
        openxlsx::writeData(wb, "Matriz Coordinación", df_export,
                            startRow = 6, startCol = 1, colNames = FALSE)
        
        # ---- Firmas ----
        n <- nrow(df_export) + 8
        openxlsx::writeData(wb, "Matriz Coordinación", "CEDULA DIRECTOR",
                            startRow = n, startCol = 4)
        openxlsx::writeData(wb, "Matriz Coordinación",
                            input$matriz_cedula_director %||% "",
                            startRow = n, startCol = 5)
        openxlsx::writeData(wb, "Matriz Coordinación", "NOMBRE DIRECTOR",
                            startRow = n + 1, startCol = 4)
        openxlsx::writeData(wb, "Matriz Coordinación",
                            input$matriz_nombre_director %||% "",
                            startRow = n + 1, startCol = 5)
        openxlsx::writeData(wb, "Matriz Coordinación", "FIRMA DIRECTOR",
                            startRow = n + 2, startCol = 4)
        openxlsx::writeData(wb, "Matriz Coordinación", "____________________________",
                            startRow = n + 2, startCol = 5)
        
        # ---- Estilos ----
        estilo_header <- openxlsx::createStyle(
          textDecoration = "bold", halign = "center", valign = "center",
          fgFill = "#d6e4f0", border = "TopBottomLeftRight"
        )
        openxlsx::addStyle(wb, "Matriz Coordinación", estilo_header,
                           rows = 4, cols = 2:13, gridExpand = TRUE)
        
        estilo_datos <- openxlsx::createStyle(border = "TopBottomLeftRight",
                                              halign = "center")
        openxlsx::addStyle(wb, "Matriz Coordinación", estilo_datos,
                           rows = 6:(5 + nrow(df_export)), cols = 2:13,
                           gridExpand = TRUE)
        
        estilo_moneda <- openxlsx::createStyle(numFmt = '"$"#,##0.00')
        openxlsx::addStyle(wb, "Matriz Coordinación", estilo_moneda,
                           rows = 6:(5 + nrow(df_export)), cols = c(4, 7, 13),
                           gridExpand = TRUE)
        
        estilo_pct <- openxlsx::createStyle(numFmt = '0.00" %"')
        openxlsx::addStyle(wb, "Matriz Coordinación", estilo_pct,
                           rows = 6:(5 + nrow(df_export)), cols = 10,
                           gridExpand = TRUE)
        
        openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
      }
    )
    
    # ─────────────────────────────────────────────
    # CARGAR FIRMAS DESDE PROYECTO
    # ─────────────────────────────────────────────
    observeEvent(valores$proyecto_global, {
      proyecto_sel <- valores$proyecto_global
      if (is.null(proyecto_sel) || !nzchar(proyecto_sel) ||
          proyecto_sel %in% c("No hay proyectos", "No hay proyectos aprobados")) {
        return()
      }
      
      codigo_sel <- trimws(as.character(extraer_codigo(proyecto_sel)[1]))
      idx <- which(trimws(as.character(valores$proyectos$Codigo)) == codigo_sel)
      if (length(idx) == 0) return()
      
      p <- valores$proyectos[idx[1], , drop = FALSE]
      
      if ("MatrizCedulaDirector" %in% names(p) &&
          !is.na(p$MatrizCedulaDirector[1])) {
        updateTextInput(session, "matriz_cedula_director",
                        value = p$MatrizCedulaDirector[1])
      }
      if ("MatrizNombreDirector" %in% names(p) &&
          !is.na(p$MatrizNombreDirector[1])) {
        updateTextInput(session, "matriz_nombre_director",
                        value = p$MatrizNombreDirector[1])
      }
    }, ignoreInit = FALSE)
    
    # ─────────────────────────────────────────────
    # DEVOLVER AL MÓDULO PADRE
    # ─────────────────────────────────────────────
    return(list(
      matriz_excel_data = matriz_excel_data
    ))
  })
}