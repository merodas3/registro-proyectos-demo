# ============================================================
# MÓDULO: Monitoreo (Server)
# ============================================================
mod_monitoreo_server <- function(id, valores) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # ─────────────────────────────────────────────
    # ESTADOS LOCALES
    # ─────────────────────────────────────────────
    seguimiento_display <- reactiveVal(NULL)
    id_seguimiento_a_eliminar <- reactiveVal(NULL)
    
    meses_nombres <- c("Enero", "Febrero", "Marzo", "Abril", "Mayo", "Junio",
                       "Julio", "Agosto", "Septiembre", "Octubre", "Noviembre", "Diciembre")
    
    # ─────────────────────────────────────────────
    # HELPERS
    # ─────────────────────────────────────────────
    calcular_cumplimiento <- function(planificado, ejecutado) {
      if (is.na(planificado) || is.na(ejecutado)) return(NA_real_)
      if (planificado == 0) {
        if (ejecutado == 0) return(100)
        return(0)
      }
      return((ejecutado / planificado) * 100)
    }
    
    determinar_texto <- function(porcentaje) {
      if (is.na(porcentaje)) return("No Aplica")
      if (porcentaje >= 75) return("Cumplido")
      else if (porcentaje >= 50) return("Parcialmente Cumplido")
      else return("Incumplido")
    }
    
    determinar_color <- function(porcentaje) {
      if (is.na(porcentaje)) return("#6c757d")
      if (porcentaje >= 75) return("#28a745")
      else if (porcentaje >= 50) return("#ffc107")
      else return("#dc3545")
    }
    
    match_proyecto <- function(proyecto_guardado, proyecto_seleccionado) {
      if (is.null(proyecto_guardado) || length(proyecto_guardado) == 0 ||
          is.na(proyecto_guardado) ||
          is.null(proyecto_seleccionado) || length(proyecto_seleccionado) == 0 ||
          is.na(proyecto_seleccionado)) return(FALSE)
      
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
    # ACTUALIZAR SELECTOR DE PROYECTOS
    # ─────────────────────────────────────────────
    observe({
      req(valores$proyectos)
      
      proyectos_validos <- valores$proyectos[
        !is.na(valores$proyectos$Estado) & valores$proyectos$Estado == "Aprobado", ,  # solo aprobados
        drop = FALSE
      ]
      
      codigos  <- trimws(as.character(proyectos_validos$Codigo))
      titulos  <- trimws(as.character(proyectos_validos$Titulo))
      
      choices <- if (nrow(proyectos_validos) > 0) {
        ifelse(!is.na(codigos) & nzchar(codigos),
               paste0(codigos, " - ", titulos),
               titulos)
      } else {
        "No hay proyectos aprobados"
      }
      
      updateSelectInput(session, "proyecto_seguimiento", choices = choices)
      updateSelectInput(session, "proyecto_verificacion", choices = choices)
    })
    
    observe({
      req(valores$proyectos)
      
      proyectos_validos <- valores$proyectos[
        !is.na(valores$proyectos$Estado) & valores$proyectos$Estado == "Aprobado", ,  # solo aprobados
        drop = FALSE
      ]
      
      if (nrow(proyectos_validos) == 0) {
        updateSelectInput(session, "proyecto_indicadores",
                          choices = c("No hay proyectos aprobados" = ""))
        return()
      }
      
      opciones <- setNames(
        paste0(proyectos_validos$Codigo, " - ", proyectos_validos$Titulo),
        paste0(proyectos_validos$Codigo, " - ", proyectos_validos$Titulo)
      )
      
      sel_actual <- isolate(input$proyecto_indicadores)
      if (is.null(sel_actual) || !nzchar(sel_actual) ||
          !sel_actual %in% unname(opciones)) {
        sel_actual <- unname(opciones)[1]
      }
      
      updateSelectInput(session, "proyecto_indicadores",
                        choices = opciones, selected = sel_actual)
    })
    
    # ─────────────────────────────────────────────
    # INDICADORES DE CUMPLIMIENTO EN VIVO
    # ─────────────────────────────────────────────
    output$indicador_gestion <- renderUI({
      planificado <- ifelse(is.null(input$gestion_planificado) ||
                              is.na(input$gestion_planificado),
                            0, input$gestion_planificado)
      ejecutado <- ifelse(is.null(input$gestion_ejecutado) ||
                            is.na(input$gestion_ejecutado),
                          0, input$gestion_ejecutado)
      
      if (planificado == 0) {
        tags$div(style = "background-color: #6c757d; color: white; padding: 10px; border-radius: 5px; text-align: center; font-weight: bold;",
                 "No Aplica (sin planificación)")
      } else {
        porcentaje <- calcular_cumplimiento(planificado, ejecutado)
        color <- determinar_color(porcentaje)
        texto <- determinar_texto(porcentaje)
        tags$div(
          style = paste0("background-color:", color,
                         "; color: white; padding: 10px; border-radius: 5px;",
                         "text-align: center; font-weight: bold;"),
          paste0(texto, " (", round(porcentaje, 1),
                 "%) - Ejecutado: ", round(ejecutado, 1),
                 "% / Planificado: ", round(planificado, 1), "%")
        )
      }
    })
    
    output$indicador_presupuesto <- renderUI({
      planificado <- ifelse(is.null(input$presupuesto_planificado_mes) ||
                              is.na(input$presupuesto_planificado_mes),
                            0, input$presupuesto_planificado_mes)
      ejecutado <- ifelse(is.null(input$presupuesto_ejecutado_mes) ||
                            is.na(input$presupuesto_ejecutado_mes),
                          0, input$presupuesto_ejecutado_mes)
      
      if (planificado == 0) {
        tags$div(style = "background-color: #6c757d; color: white; padding: 10px; border-radius: 5px; text-align: center; font-weight: bold;",
                 "No Aplica (sin presupuesto planificado)")
      } else {
        porcentaje <- (ejecutado / planificado) * 100
        color  <- determinar_color(porcentaje)
        texto  <- determinar_texto(porcentaje)
        tags$div(
          style = paste0("background-color:", color,
                         "; color: white; padding: 10px; border-radius: 5px;",
                         "text-align: center; font-weight: bold;"),
          paste0(texto, " (", round(porcentaje, 1),
                 "%) - Ejecutado: $",
                 format(round(ejecutado, 2), big.mark = ",", decimal.mark = "."),
                 " / Planificado: $",
                 format(round(planificado, 2), big.mark = ",", decimal.mark = "."))
        )
      }
    })
    
    output$detalle_gastos_mes <- renderUI({
      total <- ifelse(is.null(input$presupuesto_planificado_mes) ||
                        is.na(input$presupuesto_planificado_mes),
                      0, input$presupuesto_planificado_mes)
      tags$div(
        style = "background-color: #f8f9fa; padding: 10px; border-radius: 5px; border-left: 4px solid #28a745;",
        tags$strong("Presupuesto planificado registrado en el mes:"),
        paste0("$ ", format(round(total, 2), big.mark = ",", decimal.mark = "."))
      )
    })
    
    # ─────────────────────────────────────────────
    # CARGAR ACTIVIDADES PARA SEGUIMIENTO
    # ─────────────────────────────────────────────
    observeEvent(input$cargar_actividad, {
      if (is.null(input$proyecto_seguimiento) ||
          input$proyecto_seguimiento == "No hay proyectos" ||
          input$proyecto_seguimiento == "") {
        showModal(modalDialog(title = "Error",
                              "Seleccione un proyecto.", easyClose = TRUE))
        return()
      }
      
      if (nrow(valores$cronograma) == 0) {
        showModal(modalDialog(title = "Información",
                              "No hay actividades en el cronograma.",
                              easyClose = TRUE))
        return()
      }
      
      titulo_buscar <- extraer_titulo(input$proyecto_seguimiento)
      cronograma_proyecto <- valores$cronograma %>%
        filter(grepl(tolower(titulo_buscar),
                     tolower(DescripcionProyecto), fixed = TRUE))
      
      if (nrow(cronograma_proyecto) == 0) {
        showModal(modalDialog(title = "Información",
                              paste("No hay actividades para",
                                    input$proyecto_seguimiento),
                              easyClose = TRUE))
        updateSelectInput(session, "actividad_seguimiento",
                          choices = "No hay actividades")
        return()
      }
      
      mes_num <- match(input$mes_seguimiento, meses_nombres)
      if (is.na(mes_num)) {
        showModal(modalDialog(title = "Error",
                              "Mes no válido.", easyClose = TRUE))
        return()
      }
      
      col_gestion <- switch(
        as.character(mes_num),
        "1"="Ene_Gestion","2"="Feb_Gestion","3"="Mar_Gestion","4"="Abr_Gestion",
        "5"="May_Gestion","6"="Jun_Gestion","7"="Jul_Gestion","8"="Ago_Gestion",
        "9"="Sep_Gestion","10"="Oct_Gestion","11"="Nov_Gestion","12"="Dic_Gestion"
      )
      
      actividades_mes <- cronograma_proyecto %>%
        filter(!is.na(!!sym(col_gestion)) & !!sym(col_gestion) > 0)
      
      if (nrow(actividades_mes) == 0) {
        actividades_mes <- cronograma_proyecto
        showNotification(
          paste("No hay distribución para", input$mes_seguimiento,
                ". Mostrando todas."),
          type = "warning"
        )
      }
      
      if (nrow(actividades_mes) > 0) {
        choices <- paste(actividades_mes$NumeroActividad,
                         "-", actividades_mes$ActividadesOutput)
        session$userData$actividades_filtradas <- actividades_mes
        session$userData$choices_actividades <- choices
        
        updateSelectInput(session, "actividad_seguimiento",
                          choices = c("Seleccione una actividad...", choices))
        updateNumericInput(session, "gestion_ejecutado", value = 0)
        updateNumericInput(session, "presupuesto_planificado_mes", value = 0)
        updateNumericInput(session, "presupuesto_ejecutado_mes", value = 0)
        
        showNotification(paste("Cargadas", nrow(actividades_mes), "actividades."),
                         type = "message")
      } else {
        updateSelectInput(session, "actividad_seguimiento",
                          choices = "No hay actividades para estos filtros")
        showNotification("No se encontraron actividades.", type = "warning")
      }
    })
    
    observeEvent(input$actividad_seguimiento, {
      if (is.null(input$actividad_seguimiento) ||
          input$actividad_seguimiento == "" ||
          input$actividad_seguimiento == "Seleccione una actividad..." ||
          input$actividad_seguimiento == "No hay actividades" ||
          input$actividad_seguimiento == "No hay actividades para estos filtros") {
        return()
      }
      
      if (!is.null(session$userData$choices_actividades) &&
          !is.null(session$userData$actividades_filtradas)) {
        idx <- which(session$userData$choices_actividades == input$actividad_seguimiento)
        if (length(idx) > 0 && idx <= nrow(session$userData$actividades_filtradas)) {
          act <- session$userData$actividades_filtradas[idx, ]
          
          mes_num <- match(input$mes_seguimiento, meses_nombres)
          if (!is.na(mes_num)) {
            plan_mes <- sum(valores$gastos$PresupuestoPlanificado[
              valores$gastos$ActividadCronogramaID == act$ID &
                month(as.Date(valores$gastos$Fecha)) == mes_num &
                year(as.Date(valores$gastos$Fecha)) == input$anio_seguimiento
            ], na.rm = TRUE)
            
            updateNumericInput(session, "presupuesto_planificado_mes",
                               value = plan_mes)
            updateNumericInput(session, "presupuesto_ejecutado_mes", value = 0)
            
            col_gestion <- switch(
              as.character(mes_num),
              "1"="Ene_Gestion","2"="Feb_Gestion","3"="Mar_Gestion",
              "4"="Abr_Gestion","5"="May_Gestion","6"="Jun_Gestion",
              "7"="Jul_Gestion","8"="Ago_Gestion","9"="Sep_Gestion",
              "10"="Oct_Gestion","11"="Nov_Gestion","12"="Dic_Gestion"
            )
            gestion_plan <- ifelse(!is.na(act[[col_gestion]]),
                                   act[[col_gestion]], 0)
            updateNumericInput(session, "gestion_planificado",
                               value = gestion_plan)
          }
        }
      }
    })
    
    # ─────────────────────────────────────────────
    # GUARDAR SEGUIMIENTO
    # ─────────────────────────────────────────────
    observeEvent(input$guardar_seguimiento, {
      if (is.null(input$actividad_seguimiento) ||
          input$actividad_seguimiento == "" ||
          input$actividad_seguimiento == "Seleccione una actividad..." ||
          input$actividad_seguimiento == "No hay actividades" ||
          input$actividad_seguimiento == "No hay actividades para estos filtros") {
        showModal(modalDialog(title = "Error",
                              "Seleccione una actividad.", easyClose = TRUE))
        return()
      }
      
      gestion_plan <- ifelse(is.null(input$gestion_planificado) ||
                               is.na(input$gestion_planificado),
                             0, input$gestion_planificado)
      gestion_ejec <- ifelse(is.null(input$gestion_ejecutado) ||
                               is.na(input$gestion_ejecutado),
                             0, input$gestion_ejecutado)
      
      proyecto_referencia <- trimws(as.character(input$proyecto_seguimiento))
      if (is.na(proyecto_referencia) || !nzchar(proyecto_referencia)) {
        proyecto_referencia <- "(Sin proyecto)"
      }
      
      porc_gestion <- calcular_cumplimiento(gestion_plan, gestion_ejec)
      
      presup_plan <- ifelse(is.null(input$presupuesto_planificado_mes) ||
                              is.na(input$presupuesto_planificado_mes),
                            0, input$presupuesto_planificado_mes)
      presup_ejec <- ifelse(is.null(input$presupuesto_ejecutado_mes) ||
                              is.na(input$presupuesto_ejecutado_mes),
                            0, input$presupuesto_ejecutado_mes)
      porc_presupuesto <- if (presup_plan > 0) {
        (presup_ejec / presup_plan) * 100
      } else {
        NA
      }
      
      nuevo <- data.frame(
        ID = generar_id("S"),
        Proyecto = proyecto_referencia,
        Actividad = input$actividad_seguimiento,
        Mes = input$mes_seguimiento,
        Anio = input$anio_seguimiento,
        Planificado = gestion_plan,
        Ejecutado = gestion_ejec,
        Devengado = presup_plan,
        PresupuestoEjecutado = presup_ejec,
        GestionPorcentaje = porc_gestion,
        GestionEstado = determinar_texto(porc_gestion),
        PresupuestoPorcentaje = porc_presupuesto,
        PresupuestoEstado = determinar_texto(porc_presupuesto),
        FechaRegistro = as.character(Sys.time()),
        stringsAsFactors = FALSE
      )
      
      if (nrow(valores$seguimiento) == 0) {
        valores$seguimiento <- nuevo
      } else {
        valores$seguimiento <- dplyr::bind_rows(valores$seguimiento, nuevo)
      }
      
      tryCatch({
        guardar_tabla("seguimiento", valores$seguimiento)
      }, error = function(e) {
        showNotification(paste("Error al guardar:", e$message), type = "error")
      })
      
      updateNumericInput(session, "gestion_ejecutado", value = 0)
      
      showModal(modalDialog(
        title = "Éxito",
        paste("Seguimiento guardado. Total registros:",
              nrow(valores$seguimiento)),
        easyClose = TRUE
      ))
    })
    
    observeEvent(input$actualizar_seguimiento_btn, {
      showModal(modalDialog(
        title = "Actualizar Seguimiento",
        tags$div(
          tags$p("La tabla muestra un ", tags$strong("resumen agregado por mes"), "."),
          tags$p("Para actualizar un registro concreto:"),
          tags$ol(
            tags$li("Seleccione el proyecto en el dropdown."),
            tags$li("Pulse ", tags$strong("'Cargar Actividad'"),
                    " y seleccione la actividad y el mes."),
            tags$li("Ingrese los nuevos valores."),
            tags$li("Pulse ", tags$strong("'Guardar Seguimiento'"), ".")
          )
        ),
        easyClose = TRUE,
        footer = modalButton("Entendido")
      ))
    })
    
    observeEvent(input$eliminar_seguimiento_btn, {
      fila_sel <- input$tabla_seguimiento_rows_selected
      if (length(fila_sel) == 0) {
        showModal(modalDialog(title = "Advertencia",
                              "Seleccione un mes del historial.",
                              easyClose = TRUE))
        return()
      }
      
      display_df <- seguimiento_display()
      if (is.null(display_df) || nrow(display_df) == 0 ||
          fila_sel > nrow(display_df)) {
        showModal(modalDialog(title = "Error",
                              "No se pudo identificar el registro.",
                              easyClose = TRUE))
        return()
      }
      
      mes_sel  <- as.character(display_df$Mes[fila_sel])
      anio_sel <- as.numeric(display_df$Anio[fila_sel])
      proyecto_sel <- input$proyecto_seguimiento
      
      id_seguimiento_a_eliminar(list(
        mes = mes_sel, anio = anio_sel, proyecto = proyecto_sel
      ))
      
      showModal(modalDialog(
        title = "Confirmar eliminación",
        tags$div(
          tags$p("¿Eliminar TODOS los registros de seguimiento del siguiente mes?"),
          tags$hr(),
          tags$p(strong("Proyecto:"), proyecto_sel),
          tags$p(strong("Mes / Año:"), paste(mes_sel, anio_sel)),
          tags$p(style = "color: #dc3545; font-weight: bold;",
                 "⚠ Se borrarán todos los registros de ese mes.")
        ),
        footer = tagList(
          actionButton(ns("confirmar_eliminar_seguimiento"), "Sí, eliminar",
                       class = "btn-danger"),
          modalButton("Cancelar")
        )
      ))
    })
    
    observeEvent(input$confirmar_eliminar_seguimiento, {
      info <- id_seguimiento_a_eliminar()
      
      if (is.null(info) || is.null(info$mes) || is.null(info$anio)) {
        removeModal()
        showNotification("No se pudo identificar el mes.", type = "error")
        return()
      }
      
      if (nrow(valores$seguimiento) == 0) {
        removeModal()
        id_seguimiento_a_eliminar(NULL)
        return()
      }
      
      idx <- which(
        as.character(valores$seguimiento$Mes) == as.character(info$mes) &
          as.numeric(valores$seguimiento$Anio) == as.numeric(info$anio) &
          sapply(valores$seguimiento$Proyecto,
                 function(p) match_proyecto(p, info$proyecto))
      )
      
      if (length(idx) == 0) {
        removeModal()
        id_seguimiento_a_eliminar(NULL)
        showNotification("No se encontraron registros.", type = "warning")
        return()
      }
      
      valores$seguimiento <- valores$seguimiento[-idx, , drop = FALSE]
      guardar_tabla("seguimiento", valores$seguimiento)
      
      id_seguimiento_a_eliminar(NULL)
      removeModal()
      showNotification(
        paste0("Se eliminaron ", length(idx), " registro(s) de ",
               info$mes, " ", info$anio, "."),
        type = "message"
      )
    })
    
    observeEvent(input$limpiar_seguimiento, {
      updateNumericInput(session, "gestion_planificado", value = 0)
      updateNumericInput(session, "gestion_ejecutado", value = 0)
      updateNumericInput(session, "presupuesto_planificado_mes", value = 0)
      updateNumericInput(session, "presupuesto_ejecutado_mes", value = 0)
      showNotification("Formulario limpiado", type = "default")
    })
    
    # ─────────────────────────────────────────────
    # TABLA DE SEGUIMIENTO (resumen mensual)
    # ─────────────────────────────────────────────
    output$tabla_seguimiento <- renderDT({
      req(nrow(valores$seguimiento) > 0)
      
      proyecto_sel <- input$proyecto_seguimiento
      seguimiento_filtrado <- valores$seguimiento
      
      if (!is.null(proyecto_sel) && length(proyecto_sel) > 0 &&
          nzchar(proyecto_sel) &&
          !proyecto_sel %in% c("No hay proyectos", "No hay proyectos aprobados")) {
        seguimiento_filtrado <- valores$seguimiento %>%
          filter(sapply(Proyecto,
                        function(p) match_proyecto(p, proyecto_sel)))
      }
      
      if (nrow(seguimiento_filtrado) == 0) {
        return(datatable(
          data.frame(Mensaje = "No hay registros de seguimiento para este proyecto"),
          options = list(dom = 't'), rownames = FALSE
        ))
      }
      
      seguimiento_con_peso <- seguimiento_filtrado %>%
        mutate(NumeroActividad = as.numeric(gsub("^([0-9]+).*", "\\1", Actividad))) %>%
        left_join(
          valores$cronograma %>%
            mutate(CodigoProyecto = extraer_codigo(DescripcionProyecto)) %>%
            select(CodigoProyecto, NumeroActividad, PesoActividad),
          by = c("Proyecto" = "CodigoProyecto",
                 "NumeroActividad" = "NumeroActividad")
        ) %>%
        mutate(PesoActividad = ifelse(is.na(PesoActividad), 1, PesoActividad))
      
      data_filtered <- seguimiento_con_peso %>% filter(!is.na(GestionPorcentaje))
      
      if (nrow(data_filtered) == 0) {
        seguimiento_display(NULL)
        return(datatable(
          data.frame(Mensaje = "No hay registros con gestión válida"),
          options = list(dom = 't'), rownames = FALSE
        ))
      }
      
      resumen_mensual <- data_filtered %>%
        group_by(Anio, Mes) %>%
        summarise(
          GestionPonderada = sum(GestionPorcentaje * PesoActividad,
                                 na.rm = TRUE) /
            sum(PesoActividad, na.rm = TRUE),
          PlanificadoPromedio = mean(Planificado, na.rm = TRUE),
          EjecutadoPromedio = mean(Ejecutado, na.rm = TRUE),
          PresupuestoPlanificado = sum(Devengado, na.rm = TRUE),
          PresupuestoEjecutado   = sum(PresupuestoEjecutado, na.rm = TRUE),
          .groups = "drop"
        ) %>%
        mutate(
          GestionPonderada = GestionPonderada / 100,
          PlanificadoPromedio = PlanificadoPromedio / 100,
          EjecutadoPromedio = EjecutadoPromedio / 100,
          PresupuestoPorcentaje = ifelse(PresupuestoPlanificado > 0,
                                         PresupuestoEjecutado /
                                           PresupuestoPlanificado,
                                         NA),
          EstadoGestion = case_when(
            GestionPonderada >= 0.75 ~ "Cumplido",
            GestionPonderada >= 0.5  ~ "Parcialmente Cumplido",
            GestionPonderada > 0     ~ "Incumplido",
            TRUE ~ "No Aplica"
          ),
          EstadoPresupuesto = case_when(
            is.na(PresupuestoPorcentaje) ~ "No Aplica",
            PresupuestoPorcentaje >= 0.75 ~ "Cumplido",
            PresupuestoPorcentaje >= 0.5  ~ "Parcialmente Cumplido",
            PresupuestoPorcentaje > 0     ~ "Incumplido",
            TRUE ~ "No Aplica"
          )
        ) %>%
        arrange(Anio, match(Mes, meses_nombres))
      
      seguimiento_display(resumen_mensual)
      
      datatable(
        resumen_mensual %>%
          select(Mes, Anio, PlanificadoPromedio, EjecutadoPromedio,
                 GestionPonderada, EstadoGestion,
                 PresupuestoPlanificado, PresupuestoEjecutado,
                 PresupuestoPorcentaje, EstadoPresupuesto),
        options = list(scrollX = TRUE, pageLength = 10, dom = 'Bfrtip',
                       buttons = c('copy', 'csv', 'excel')),
        rownames = FALSE,
        colnames = c("Mes", "Año", "Planif. Gest. (%)", "Ejec. Gest. (%)",
                     "Cumpl. Gestión (%)", "Estado Gestión",
                     "Presup. Planif. ($)", "Presup. Ejec. ($)",
                     "Cumpl. Presup. (%)", "Estado Presupuesto")
      ) %>%
        formatPercentage(c("PlanificadoPromedio", "EjecutadoPromedio",
                           "GestionPonderada", "PresupuestoPorcentaje"), 1) %>%
        formatCurrency(c("PresupuestoPlanificado", "PresupuestoEjecutado"),
                       currency = "$", interval = 3, mark = ",", digits = 2) %>%
        formatStyle("EstadoGestion",
                    backgroundColor = styleEqual(
                      c("Cumplido", "Parcialmente Cumplido",
                        "Incumplido", "No Aplica"),
                      c("#28a745", "#ffc107", "#dc3545", "#6c757d")),
                    color = "white", fontWeight = "bold") %>%
        formatStyle("EstadoPresupuesto",
                    backgroundColor = styleEqual(
                      c("Cumplido", "Parcialmente Cumplido",
                        "Incumplido", "No Aplica"),
                      c("#28a745", "#ffc107", "#dc3545", "#6c757d")),
                    color = "white", fontWeight = "bold")
    })
    
    # ─────────────────────────────────────────────
    # GRÁFICOS
    # ─────────────────────────────────────────────
    output$grafico_cumplimiento <- renderPlot({
      req(nrow(valores$seguimiento) > 0)
      
      proyecto_sel <- input$proyecto_seguimiento
      seguimiento_filtrado <- valores$seguimiento
      
      if (!is.null(proyecto_sel) && length(proyecto_sel) > 0 &&
          nzchar(proyecto_sel) &&
          !proyecto_sel %in% c("No hay proyectos", "No hay proyectos aprobados")) {
        seguimiento_filtrado <- valores$seguimiento %>%
          filter(sapply(Proyecto,
                        function(p) match_proyecto(p, proyecto_sel)))
      }
      
      if (nrow(seguimiento_filtrado) == 0) {
        plot.new()
        title(main = "No hay datos de seguimiento")
        return()
      }
      
      seguimiento_con_peso <- seguimiento_filtrado %>%
        mutate(NumeroActividad = as.numeric(gsub("^([0-9]+).*", "\\1", Actividad))) %>%
        left_join(
          valores$cronograma %>%
            mutate(CodigoProyecto = extraer_codigo(DescripcionProyecto)) %>%
            select(CodigoProyecto, NumeroActividad, PesoActividad),
          by = c("Proyecto" = "CodigoProyecto",
                 "NumeroActividad" = "NumeroActividad")
        ) %>%
        mutate(PesoActividad = ifelse(is.na(PesoActividad), 1, PesoActividad))
      
      data <- seguimiento_con_peso %>%
        filter(!is.na(GestionPorcentaje) & !is.na(Mes) & !is.na(Anio)) %>%
        group_by(Anio, Mes) %>%
        summarise(
          GestionPonderada = sum(GestionPorcentaje * PesoActividad,
                                 na.rm = TRUE) /
            sum(PesoActividad, na.rm = TRUE),
          .groups = "drop"
        ) %>%
        arrange(Anio, match(Mes, meses_nombres))
      
      if (nrow(data) == 0) {
        plot.new()
        title(main = "No hay datos de cumplimiento")
        return()
      }
      
      colores <- ifelse(data$GestionPonderada >= 75, "#28a745",
                        ifelse(data$GestionPonderada >= 50, "#ffc107",
                               ifelse(data$GestionPonderada > 0,
                                      "#dc3545", "#6c757d")))
      etiquetas <- paste(data$Mes, data$Anio)
      
      barplot(data$GestionPonderada,
              names.arg = etiquetas,
              col = colores,
              main = "Cumplimiento de Gestión por Mes (ponderado por peso)",
              ylab = "Porcentaje de Cumplimiento (%)",
              ylim = c(0, 100),
              las = 2,
              cex.names = 0.7)
      abline(h = 50, lty = 2, col = "red", lwd = 2)
      abline(h = 75, lty = 2, col = "green", lwd = 2)
      legend("topright",
             legend = c("Incumplido (<50%)", "Parcial (50-75%)",
                        "Cumplido (>75%)"),
             fill = c("#dc3545", "#ffc107", "#28a745"), cex = 0.7)
    })
    
    output$grafico_gastos <- renderPlot({
      req(nrow(valores$seguimiento) > 0)
      
      proyecto_sel <- input$proyecto_seguimiento
      seguimiento_filtrado <- valores$seguimiento
      
      if (!is.null(proyecto_sel) && length(proyecto_sel) > 0 &&
          nzchar(proyecto_sel) &&
          !proyecto_sel %in% c("No hay proyectos", "No hay proyectos aprobados")) {
        seguimiento_filtrado <- valores$seguimiento %>%
          filter(sapply(Proyecto,
                        function(p) match_proyecto(p, proyecto_sel)))
      }
      
      if (nrow(seguimiento_filtrado) == 0) {
        plot.new()
        title(main = "No hay datos de seguimiento")
        return()
      }
      
      data <- seguimiento_filtrado %>%
        group_by(Anio, Mes) %>%
        summarise(
          TotalGastos = sum(Devengado, na.rm = TRUE),
          .groups = "drop"
        ) %>%
        arrange(Anio, match(Mes, meses_nombres))
      
      if (nrow(data) == 0) {
        plot.new()
        title(main = "No hay datos de gastos")
        return()
      }
      
      etiquetas <- paste(data$Mes, data$Anio)
      barplot(data$TotalGastos,
              names.arg = etiquetas,
              col = "#17a2b8",
              main = "Gastos Totales por Mes (suma de devengados)",
              ylab = "Monto ($)",
              las = 2,
              cex.names = 0.7)
    })
    
    # ─────────────────────────────────────────────
    # PORCENTAJES DE CUMPLIMIENTO (tabla transpuesta)
    # ─────────────────────────────────────────────
    observe({
      req(nrow(valores$seguimiento) > 0)
      
      codigos_con_seg <- unique(as.character(valores$seguimiento$Proyecto))
      codigos_con_seg <- codigos_con_seg[!is.na(codigos_con_seg) &
                                           nzchar(codigos_con_seg)]
      
      if (length(codigos_con_seg) == 0) {
        updateSelectInput(session, "filtro_proyecto_porcentajes",
                          choices = c("TODOS LOS PROYECTOS" = "TODOS"),
                          selected = "TODOS")
        return()
      }
      
      etiquetas <- sapply(codigos_con_seg, function(cod) {
        p <- valores$proyectos[
          trimws(as.character(valores$proyectos$Codigo)) == trimws(cod), ,
          drop = FALSE
        ]
        if (nrow(p) > 0) {
          paste0(trimws(cod), " - ", p$Titulo[1])
        } else {
          cod
        }
      })
      
      opciones <- setNames(codigos_con_seg, etiquetas)
      
      sel_actual <- isolate(input$filtro_proyecto_porcentajes)
      if (is.null(sel_actual) || !nzchar(sel_actual) ||
          !sel_actual %in% c("TODOS", codigos_con_seg)) {
        sel_actual <- "TODOS"
      }
      
      updateSelectInput(session, "filtro_proyecto_porcentajes",
                        choices = c("TODOS LOS PROYECTOS" = "TODOS", opciones),
                        selected = sel_actual)
    })
    
    output$info_filtro_porcentajes <- renderUI({
      n_seg  <- nrow(valores$seguimiento)
      n_proy <- if (n_seg > 0) {
        length(unique(valores$seguimiento$Proyecto))
      } else 0
      
      tags$div(
        style = "background-color:#f8f9fa; padding:8px; border-radius:5px; margin-top:25px; border-left:4px solid #003366;",
        icon("database"),
        tags$strong(" Base de cálculo: "),
        paste0(n_seg, " registro(s) de seguimiento de ", n_proy, " proyecto(s).")
      )
    })
    
    porcentajes_data <- reactive({
      seg <- valores$seguimiento
      if (is.null(seg) || nrow(seg) == 0) return(NULL)
      
      proyecto_sel <- input$filtro_proyecto_porcentajes
      if (!is.null(proyecto_sel) && nzchar(proyecto_sel) && proyecto_sel != "TODOS") {
        seg <- seg %>%
          filter(trimws(as.character(Proyecto)) == trimws(proyecto_sel))
      }
      
      if (nrow(seg) == 0) return(NULL)
      
      seg_peso <- seg %>%
        mutate(NumeroActividad = as.numeric(gsub("^([0-9]+).*", "\\1", Actividad))) %>%
        left_join(
          valores$cronograma %>%
            mutate(CodigoProyecto = trimws(extraer_codigo(DescripcionProyecto))) %>%
            select(CodigoProyecto, NumeroActividad, PesoActividad),
          by = c("Proyecto" = "CodigoProyecto",
                 "NumeroActividad" = "NumeroActividad")
        ) %>%
        mutate(PesoActividad = ifelse(is.na(PesoActividad) | PesoActividad == 0,
                                      1, PesoActividad))
      
      resumen <- seg_peso %>%
        group_by(Anio, Mes) %>%
        summarise(
          PlanificadoPond = sum(Planificado * PesoActividad, na.rm = TRUE) /
            sum(PesoActividad, na.rm = TRUE),
          EjecutadoPond   = sum(Ejecutado   * PesoActividad, na.rm = TRUE) /
            sum(PesoActividad, na.rm = TRUE),
          N_Registros     = n(),
          N_Proyectos     = n_distinct(Proyecto),
          .groups = "drop"
        ) %>%
        mutate(
          PlanificadoPond = PlanificadoPond / 100,
          EjecutadoPond   = EjecutadoPond   / 100,
          MesOrden        = match(Mes, meses_nombres)
        ) %>%
        arrange(Anio, MesOrden)
      
      if (nrow(resumen) == 0) return(NULL)
      
      total_plan <- sum(resumen$PlanificadoPond, na.rm = TRUE)
      total_ejec <- sum(resumen$EjecutadoPond,   na.rm = TRUE)
      n_meses    <- nrow(resumen)
      
      resumen$`% Planificado` <- if (total_plan == 0) 0 else
        (resumen$PlanificadoPond / total_plan) * 100
      
      resumen$`% Ejecutado` <- if (total_plan == 0) 0 else
        (resumen$EjecutadoPond / total_plan) * 100
      
      resumen$`% Ejecutado Mensual` <- ifelse(
        resumen$PlanificadoPond == 0, 0,
        (resumen$EjecutadoPond / resumen$PlanificadoPond) * 100
      )
      
      resumen$`% Ejecutado Acumulado` <- vapply(seq_len(n_meses), function(i) {
        sp <- sum(resumen$PlanificadoPond[1:i], na.rm = TRUE)
        se <- sum(resumen$EjecutadoPond[1:i],   na.rm = TRUE)
        if (sp == 0) 0 else (se / sp) * 100
      }, numeric(1))
      
      # Periodo de monitoreo (bases v6, sección 14: informes cuatrimestrales).
      # Con un proyecto seleccionado, los periodos se cuentan desde su fecha de
      # inicio (meses 1-4, 5-8, ...); con todos los proyectos, por año calendario.
      resumen$`% Ejecutado Periodo` <- NA_real_
      per <- periodo_monitoreo(resumen$Anio, resumen$MesOrden,
                               inicio_proyecto(valores$proyectos, input$filtro_proyecto_porcentajes))
      for (q in unique(per[!is.na(per)])) {
        idx <- which(per == q)
        sp <- sum(resumen$PlanificadoPond[idx], na.rm = TRUE)
        se <- sum(resumen$EjecutadoPond[idx],   na.rm = TRUE)
        resumen$`% Ejecutado Periodo`[max(idx)] <- if (sp == 0) 0 else (se / sp) * 100
      }
      
      resumen$`% Ejecutado Semestral` <- NA_real_
      for (s in 1:2) {
        idx <- which(resumen$MesOrden %in% ((s - 1) * 6 + 1):(s * 6))
        if (length(idx) > 0) {
          sp <- sum(resumen$PlanificadoPond[idx], na.rm = TRUE)
          se <- sum(resumen$EjecutadoPond[idx],   na.rm = TRUE)
          ultimo <- max(idx)
          resumen$`% Ejecutado Semestral`[ultimo] <- if (sp == 0) 0 else
            (se / sp) * 100
        }
      }
      
      pe_anual <- if (total_plan == 0) 0 else (total_ejec / total_plan) * 100
      prom_plan <- mean(resumen$PlanificadoPond, na.rm = TRUE) * 100
      prom_ejec <- mean(resumen$EjecutadoPond,   na.rm = TRUE) * 100
      
      fila_total <- data.frame(
        Anio = NA_integer_, Mes = "TOTAL ANUAL",
        PlanificadoPond = prom_plan / 100,
        EjecutadoPond   = prom_ejec / 100,
        N_Registros = sum(resumen$N_Registros),
        N_Proyectos = max(resumen$N_Proyectos),
        MesOrden = NA_integer_,
        `% Planificado` = 100,
        `% Ejecutado` = pe_anual,
        `% Ejecutado Mensual` = pe_anual,
        `% Ejecutado Acumulado` = pe_anual,
        `% Ejecutado Periodo` = NA_real_,
        `% Ejecutado Semestral` = NA_real_,
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
      fila_total <- fila_total[, names(resumen), drop = FALSE]
      
      resumen_final <- rbind(resumen, fila_total)
      
      attr(resumen_final, "prom_plan")   <- prom_plan
      attr(resumen_final, "prom_ejec")   <- prom_ejec
      attr(resumen_final, "pe_anual")    <- pe_anual
      attr(resumen_final, "n_proyectos") <- max(resumen$N_Proyectos, na.rm = TRUE)
      attr(resumen_final, "n_meses")     <- n_meses
      
      resumen_final
    })
    
    output$tabla_porcentajes_cumplimiento <- renderDT({
      df <- porcentajes_data()
      
      if (is.null(df) || nrow(df) == 0) {
        return(datatable(
          data.frame(Mensaje = "No hay registros de seguimiento para el filtro seleccionado"),
          options = list(dom = 't'), rownames = FALSE
        ))
      }
      
      df_show <- df %>%
        mutate(Etiqueta = ifelse(is.na(Anio), Mes, paste0(Mes, " ", Anio))) %>%
        select(Etiqueta,
               `% Planificado`, `% Ejecutado`, `% Ejecutado Mensual`,
               `% Ejecutado Acumulado`, `% Ejecutado Periodo`,
               `% Ejecutado Semestral`)
      
      df_t <- as.data.frame(t(df_show[, -1]), stringsAsFactors = FALSE)
      colnames(df_t) <- df_show$Etiqueta
      df_t <- cbind(Métrica = rownames(df_t), df_t)
      rownames(df_t) <- NULL
      df_t$Métrica[df_t$Métrica == "% Ejecutado Periodo"] <- paste0("% Ejecutado ", ADJ_PERIODO)
      
      metricas <- c("% Planificado", "% Ejecutado", "% Ejecutado Mensual",
                    "% Ejecutado Acumulado", paste0("% Ejecutado ", ADJ_PERIODO),
                    "% Ejecutado Semestral")
      colores <- c("#d6e4f0", "#fbd9b8", "#d9ead3",
                   "#fff2cc", "#f4cccc", "#e4d9f0")
      
      dt <- datatable(
        df_t,
        options = list(scrollX = TRUE, pageLength = 15, dom = 't',
                       ordering = FALSE),
        rownames = FALSE,
        colnames = c("Métrica", df_show$Etiqueta)
      ) %>%
        formatRound(columns = 2:ncol(df_t), digits = 2) %>%
        formatStyle(columns = "Métrica", target = "row",
                    backgroundColor = styleEqual(metricas, colores))
      
      total_col <- which(df_show$Etiqueta == "TOTAL ANUAL")
      if (length(total_col) > 0) {
        dt <- dt %>%
          formatStyle(columns = total_col + 1, fontWeight = "bold")
      }
      
      dt
    })
    
    output$vb_total_plan <- renderValueBox({
      df <- porcentajes_data()
      pp <- if (is.null(df)) 0 else (attr(df, "prom_plan") %||% 0)
      nm <- if (is.null(df)) 0 else (attr(df, "n_meses")  %||% 0)
      valueBox(
        value    = paste0(round(pp, 2), " %"),
        subtitle = paste0("Promedio Planificado Mensual (", nm, " mes/es)"),
        icon     = icon("clipboard-list"),
        color    = "blue"
      )
    })
    
    output$vb_total_ejec <- renderValueBox({
      df <- porcentajes_data()
      pe <- if (is.null(df)) 0 else (attr(df, "prom_ejec") %||% 0)
      nm <- if (is.null(df)) 0 else (attr(df, "n_meses")  %||% 0)
      valueBox(
        value    = paste0(round(pe, 2), " %"),
        subtitle = paste0("Promedio Ejecutado Mensual (", nm, " mes/es)"),
        icon     = icon("check-circle"),
        color    = "aqua"
      )
    })
    
    output$vb_pe_anual <- renderValueBox({
      df     <- porcentajes_data()
      pe     <- if (is.null(df)) 0 else (attr(df, "pe_anual")    %||% 0)
      n_proy <- if (is.null(df)) 0 else (attr(df, "n_proyectos") %||% 0)
      color_vb <- if (pe >= 75) "green" else if (pe >= 50) "yellow" else "red"
      valueBox(
        value    = paste0(round(pe, 2), " %"),
        subtitle = paste0("Porcentaje Ejecutado Anual (", n_proy, " proyecto(s))"),
        icon     = icon("chart-line"),
        color    = color_vb
      )
    })
    
    # ─────────────────────────────────────────────
    # PRESUPUESTO PLANIFICADO vs EJECUTADO
    # ─────────────────────────────────────────────
    observe({
      req(nrow(valores$seguimiento) > 0)
      
      codigos_con_seg <- unique(as.character(valores$seguimiento$Proyecto))
      codigos_con_seg <- codigos_con_seg[!is.na(codigos_con_seg) &
                                           nzchar(codigos_con_seg)]
      
      if (length(codigos_con_seg) == 0) {
        updateSelectInput(session, "filtro_proyecto_ppto",
                          choices = c("TODOS LOS PROYECTOS" = "TODOS"),
                          selected = "TODOS")
        return()
      }
      
      etiquetas <- sapply(codigos_con_seg, function(cod) {
        p <- valores$proyectos[
          trimws(as.character(valores$proyectos$Codigo)) == trimws(cod), ,
          drop = FALSE
        ]
        if (nrow(p) > 0) {
          paste0(trimws(cod), " - ", p$Titulo[1])
        } else {
          cod
        }
      })
      
      opciones <- setNames(codigos_con_seg, etiquetas)
      
      sel_actual <- isolate(input$filtro_proyecto_ppto)
      if (is.null(sel_actual) || !nzchar(sel_actual) ||
          !sel_actual %in% c("TODOS", codigos_con_seg)) {
        sel_actual <- "TODOS"
      }
      
      updateSelectInput(session, "filtro_proyecto_ppto",
                        choices = c("TODOS LOS PROYECTOS" = "TODOS", opciones),
                        selected = sel_actual)
    })
    
    output$info_filtro_ppto <- renderUI({
      n_seg  <- nrow(valores$seguimiento)
      n_proy <- if (n_seg > 0) {
        length(unique(valores$seguimiento$Proyecto))
      } else 0
      
      tags$div(
        style = "background-color:#f8f9fa; padding:8px; border-radius:5px; margin-top:25px; border-left:4px solid #28a745;",
        icon("dollar-sign"),
        tags$strong(" Base de cálculo: "),
        paste0(n_seg, " registro(s) de seguimiento de ", n_proy, " proyecto(s).")
      )
    })
    
    ppto_data <- reactive({
      seg <- valores$seguimiento
      if (is.null(seg) || nrow(seg) == 0) return(NULL)
      
      proyecto_sel <- input$filtro_proyecto_ppto
      if (!is.null(proyecto_sel) && nzchar(proyecto_sel) && proyecto_sel != "TODOS") {
        seg <- seg %>%
          filter(trimws(as.character(Proyecto)) == trimws(proyecto_sel))
      }
      
      if (nrow(seg) == 0) return(NULL)
      
      seg <- seg %>%
        mutate(
          PptoPlan = suppressWarnings(as.numeric(Devengado)),
          PptoEjec = suppressWarnings(as.numeric(PresupuestoEjecutado))
        ) %>%
        mutate(
          PptoPlan = ifelse(is.na(PptoPlan), 0, PptoPlan),
          PptoEjec = ifelse(is.na(PptoEjec), 0, PptoEjec)
        )
      
      seg <- seg %>% filter(PptoPlan > 0 | PptoEjec > 0)
      if (nrow(seg) == 0) return(NULL)
      
      resumen <- seg %>%
        group_by(Anio, Mes) %>%
        summarise(
          PptoPlan = sum(PptoPlan, na.rm = TRUE),
          PptoEjec = sum(PptoEjec, na.rm = TRUE),
          N_Registros = n(),
          N_Proyectos = n_distinct(Proyecto),
          .groups = "drop"
        ) %>%
        mutate(MesOrden = match(Mes, meses_nombres)) %>%
        arrange(Anio, MesOrden)
      
      if (nrow(resumen) == 0) return(NULL)
      
      total_plan <- sum(resumen$PptoPlan, na.rm = TRUE)
      total_ejec <- sum(resumen$PptoEjec, na.rm = TRUE)
      n <- nrow(resumen)
      
      resumen$`% Ppto. Planificado` <- if (total_plan == 0) 0 else
        (resumen$PptoPlan / total_plan) * 100
      
      resumen$`% Ppto. Ejecutado` <- if (total_plan == 0) 0 else
        (resumen$PptoEjec / total_plan) * 100
      
      resumen$`% Ejecutado Mensual` <- ifelse(
        resumen$PptoPlan == 0, 0,
        (resumen$PptoEjec / resumen$PptoPlan) * 100
      )
      
      resumen$`% Ejecutado Acumulado` <- vapply(seq_len(n), function(i) {
        sp <- sum(resumen$PptoPlan[1:i], na.rm = TRUE)
        se <- sum(resumen$PptoEjec[1:i], na.rm = TRUE)
        if (sp == 0) 0 else (se / sp) * 100
      }, numeric(1))
      
      # Periodo de monitoreo (bases v6, sección 14: informes cuatrimestrales).
      # Con un proyecto seleccionado, los periodos se cuentan desde su fecha de
      # inicio (meses 1-4, 5-8, ...); con todos los proyectos, por año calendario.
      resumen$`% Ejecutado Periodo` <- NA_real_
      per <- periodo_monitoreo(resumen$Anio, resumen$MesOrden,
                               inicio_proyecto(valores$proyectos, input$filtro_proyecto_ppto))
      for (q in unique(per[!is.na(per)])) {
        idx <- which(per == q)
        sp <- sum(resumen$PptoPlan[idx], na.rm = TRUE)
        se <- sum(resumen$PptoEjec[idx],   na.rm = TRUE)
        resumen$`% Ejecutado Periodo`[max(idx)] <- if (sp == 0) 0 else (se / sp) * 100
      }
      
      resumen$`% Ejecutado Semestral` <- NA_real_
      for (s in 1:2) {
        idx <- which(resumen$MesOrden %in% ((s - 1) * 6 + 1):(s * 6))
        if (length(idx) > 0) {
          sp <- sum(resumen$PptoPlan[idx], na.rm = TRUE)
          se <- sum(resumen$PptoEjec[idx], na.rm = TRUE)
          ultimo <- max(idx)
          resumen$`% Ejecutado Semestral`[ultimo] <- if (sp == 0) 0 else
            (se / sp) * 100
        }
      }
      
      pe_anual <- if (total_plan == 0) 0 else (total_ejec / total_plan) * 100
      
      fila_total <- data.frame(
        Anio = NA_integer_, Mes = "TOTAL ANUAL",
        PptoPlan = total_plan,
        PptoEjec = total_ejec,
        N_Registros = sum(resumen$N_Registros),
        N_Proyectos = max(resumen$N_Proyectos),
        MesOrden = NA_integer_,
        `% Ppto. Planificado` = 100,
        `% Ppto. Ejecutado` = pe_anual,
        `% Ejecutado Mensual` = pe_anual,
        `% Ejecutado Acumulado` = pe_anual,
        `% Ejecutado Periodo` = NA_real_,
        `% Ejecutado Semestral` = NA_real_,
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
      fila_total <- fila_total[, names(resumen), drop = FALSE]
      
      resumen_final <- rbind(resumen, fila_total)
      
      attr(resumen_final, "total_plan")  <- total_plan
      attr(resumen_final, "total_ejec")  <- total_ejec
      attr(resumen_final, "pe_anual")    <- pe_anual
      attr(resumen_final, "n_proyectos") <- max(resumen$N_Proyectos, na.rm = TRUE)
      attr(resumen_final, "n_meses")     <- n
      
      resumen_final
    })
    
    output$tabla_ppto_plan_vs_ejec <- renderDT({
      df <- ppto_data()
      
      if (is.null(df) || nrow(df) == 0) {
        return(datatable(
          data.frame(Mensaje = "No hay registros de presupuesto para el filtro seleccionado"),
          options = list(dom = 't'), rownames = FALSE
        ))
      }
      
      df_show <- df %>%
        mutate(Etiqueta = ifelse(is.na(Anio), Mes, paste0(Mes, " ", Anio))) %>%
        select(Etiqueta, PptoPlan, PptoEjec,
               `% Ppto. Planificado`, `% Ppto. Ejecutado`,
               `% Ejecutado Mensual`, `% Ejecutado Acumulado`,
               `% Ejecutado Periodo`, `% Ejecutado Semestral`)
      
      datatable(
        df_show,
        options = list(scrollX = TRUE, pageLength = 15, dom = 't',
                       ordering = FALSE),
        rownames = FALSE,
        colnames = c("Mes",
                     "Ppto. Planif. ($)", "Ppto. Ejec. ($)",
                     "% Ppto. Planif.", "% Ppto. Ejec.",
                     "% Ejec. Mensual", "% Ejec. Acumulado",
                     paste0("% Ejec. ", ADJ_PERIODO), "% Ejec. Semestral")
      ) %>%
        formatCurrency(c("PptoPlan", "PptoEjec"),
                       currency = "$", interval = 3, mark = ",", digits = 2) %>%
        formatRound(columns = 4:9, digits = 2) %>%
        formatStyle("Etiqueta", target = "row",
                    fontWeight = styleEqual("TOTAL ANUAL", "bold"),
                    backgroundColor = styleEqual("TOTAL ANUAL", "#d4edda"))
    })
    
    output$vb_ppto_plan_anual <- renderValueBox({
      df <- ppto_data()
      tp <- if (is.null(df)) 0 else (attr(df, "total_plan") %||% 0)
      valueBox(
        value    = paste0("$ ", format(round(tp, 2), big.mark = ",", decimal.mark = ".")),
        subtitle = "Presupuesto Planificado Total",
        icon     = icon("clipboard-list"),
        color    = "blue"
      )
    })
    
    output$vb_ppto_ejec_anual <- renderValueBox({
      df <- ppto_data()
      te <- if (is.null(df)) 0 else (attr(df, "total_ejec") %||% 0)
      valueBox(
        value    = paste0("$ ", format(round(te, 2), big.mark = ",", decimal.mark = ".")),
        subtitle = "Presupuesto Ejecutado Total",
        icon     = icon("check-circle"),
        color    = "aqua"
      )
    })
    
    output$vb_ppto_pe_anual <- renderValueBox({
      df     <- ppto_data()
      pe     <- if (is.null(df)) 0 else (attr(df, "pe_anual")    %||% 0)
      n_proy <- if (is.null(df)) 0 else (attr(df, "n_proyectos") %||% 0)
      color_vb <- if (pe >= 75) "green" else if (pe >= 50) "yellow" else "red"
      valueBox(
        value    = paste0(round(pe, 2), " %"),
        subtitle = paste0("Ejecución Presupuestaria Anual (", n_proy, " proyecto(s))"),
        icon     = icon("chart-line"),
        color    = color_vb
      )
    })
    
    # =======================================================
    # 4.2 REPORTE DE INDICADORES
    # =======================================================
    
    # ─────────────────────────────────────────────
    # HELPER: construir tabla de indicador
    # ─────────────────────────────────────────────
    construir_tabla_indicador <- function(fila) {
      
      calc_pct <- function(plan, ejec) {
        plan <- suppressWarnings(as.numeric(plan))
        ejec <- suppressWarnings(as.numeric(ejec))
        if (is.na(plan)) plan <- 0
        if (is.na(ejec)) ejec <- 0
        
        if (plan == 0 && ejec == 0) return(list(txt = "N/A", val = NA_real_))
        if (plan == 0 && ejec >  0) return(list(txt = "∞",   val = Inf))
        val <- (ejec / plan) * 100
        list(txt = paste0(format(round(val, 2), nsmall = 2), " %"), val = val)
      }
      
      color_pct <- function(val) {
        if (is.na(val))       return("#E9ECEF")
        if (is.infinite(val)) return("#C00000")
        if (val >= 90)        return("#28A745")
        if (val >= 50)        return("#FFC107")
        return("#DC3545")
      }
      
      fmt_num <- function(x) {
        x <- suppressWarnings(as.numeric(x))
        if (is.na(x)) x <- 0
        format(round(x, 2), nsmall = 2, scientific = FALSE)
      }
      
      t_plan <- c(fila$T1_Plan, fila$T2_Plan, fila$T3_Plan, fila$T4_Plan)
      t_ejec <- c(fila$T1_Ejec, fila$T2_Ejec, fila$T3_Ejec, fila$T4_Ejec)
      t_obs  <- c(fila$T1_Obs,  fila$T2_Obs,  fila$T3_Obs,  fila$T4_Obs)
      # Solo los periodos vigentes (3 cuatrimestres por año con meses_por_periodo = 4)
      np <- N_PERIODOS_ANIO
      t_plan <- suppressWarnings(as.numeric(t_plan))[seq_len(np)]
      t_ejec <- suppressWarnings(as.numeric(t_ejec))[seq_len(np)]
      t_obs  <- t_obs[seq_len(np)]
      
      total_plan <- sum(t_plan, na.rm = TRUE)
      total_ejec <- sum(t_ejec, na.rm = TRUE)
      
      prog_texto <- if (total_plan == 0 && total_ejec == 0) {
        "Sin programación registrada"
      } else if (total_plan > 0 && abs(total_ejec - total_plan) < 0.01) {
        "Programación correcta"
      } else if (total_ejec > total_plan) {
        "Ejecutado supera al planificado"
      } else if (total_ejec == 0) {
        "Ejecución pendiente"
      } else {
        "En proceso"
      }
      
      th_style <- "background-color:#d6e4f0;border:1px solid #000;padding:8px;text-align:center;font-weight:bold;"
      td_c     <- "border:1px solid #000;padding:8px;text-align:center;"
      td_b     <- "border:1px solid #000;padding:8px;text-align:center;font-weight:bold;"
      td_l     <- "border:1px solid #000;padding:8px;text-align:left;"
      
      periodos <- etiquetas_periodos()
      
      filas <- lapply(seq_len(np), function(i) {
        p     <- calc_pct(t_plan[i], t_ejec[i])
        color <- color_pct(p$val)
        txt_color <- if (is.na(p$val)) {
          "black"
        } else if (is.infinite(p$val) || p$val >= 50) {
          "white"
        } else {
          "black"
        }
        
        tags$tr(
          tags$td(style = td_b, periodos[i]),
          tags$td(style = td_c, fmt_num(t_plan[i])),
          tags$td(style = td_c, fmt_num(t_ejec[i])),
          tags$td(
            style = paste0(td_c, "background-color:", color, ";",
                           "color:", txt_color, ";font-weight:bold;"),
            p$txt
          ),
          tags$td(style = td_l, ifelse(is.na(t_obs[i]), "", t_obs[i]))
        )
      })
      
      p_tot     <- calc_pct(total_plan, total_ejec)
      color_tot <- color_pct(p_tot$val)
      txt_color_tot <- if (is.na(p_tot$val)) {
        "black"
      } else if (is.infinite(p_tot$val) || p_tot$val >= 50) {
        "white"
      } else {
        "black"
      }
      
      filas[[np + 1]] <- tags$tr(
        style = "background-color:#d6e4f0;font-weight:bold;",
        tags$td(style = td_b, "TOTAL ANUAL"),
        tags$td(style = td_b, fmt_num(total_plan)),
        tags$td(style = td_b, fmt_num(total_ejec)),
        tags$td(style = paste0(td_b, "background-color:", color_tot, ";",
                               "color:", txt_color_tot, ";"),
                p_tot$txt),
        tags$td(style = td_b, prog_texto)
      )
      
      tags$div(
        style = "margin-bottom: 40px;",
        
        tags$div(
          style = "background-color:#030303;color:white;padding:12px;text-align:center;font-weight:bold;font-size:16px;border:2px solid #000;border-bottom:none;",
          paste0("PERIODIZACIÓN ", toupper(ADJ_PERIODO), " PARA MONITOREO Y CUMPLIMIENTO DE INDICADORES")
        ),
        
        tags$div(
          style = "text-align:center;padding:8px;background-color:#b5b5b5;border-left:2px solid #000;border-right:2px solid #000;",
          tags$strong("Indicador: "), fila$Indicador, " | ",
          tags$strong("Proyecto: "),  fila$Proyecto,  " | ",
          tags$strong("Año: "),       fila$Anio
        ),
        
        tags$table(
          style = "width:100%;border-collapse:collapse;border:2px solid #000;",
          tags$thead(
            tags$tr(
              tags$th(style = th_style, "Periodo"),
              tags$th(style = th_style, "Valor Planificado"),
              tags$th(style = th_style, "Valor Ejecutado"),
              tags$th(style = th_style, "% Cumplimiento"),
              tags$th(style = th_style, "Observaciones")
            )
          ),
          tags$tbody(filas)
        ),
        
        tags$div(
          style = "background-color:#030303;color:white;padding:6px;font-size:11px;border:2px solid #000;border-top:none;",
          "Nota: Esta matriz genera la información necesaria para reportar al SIGAD de la Secretaría Técnica Planifica Ecuador"
        ),
        
        tags$div(
          style = "margin-top:8px;font-size:11px;color:#333;",
          tags$strong("Cumplimiento: "),
          tags$span(style = "background-color:#28A745;color:white;padding:2px 8px;border-radius:3px;margin-right:6px;", "≥ 90 % Cumplido"),
          tags$span(style = "background-color:#FFC107;color:black;padding:2px 8px;border-radius:3px;margin-right:6px;", "50-89 % Parcial"),
          tags$span(style = "background-color:#DC3545;color:white;padding:2px 8px;border-radius:3px;margin-right:6px;", "< 50 % Incumplido"),
          tags$span(style = "background-color:#E9ECEF;color:black;padding:2px 8px;border-radius:3px;margin-right:6px;", "N/A Sin planificación"),
          tags$span(style = "background-color:#EE3B3B;color:white;padding:2px 8px;border-radius:3px;", "∞ Ejecutó sin planificar")
        )
      )
    }
    
    # ─────────────────────────────────────────────
    # SELECTOR DE INDICADOR
    # ─────────────────────────────────────────────
    output$proyecto_indicadores_ui <- renderUI({
      proyectos_validos <- valores$proyectos[
        !is.na(valores$proyectos$Estado) & valores$proyectos$Estado == "Aprobado", ,  # solo aprobados
        drop = FALSE
      ]
      
      if (nrow(proyectos_validos) == 0) {
        return(selectInput(ns("proyecto_indicadores"), "Seleccionar Proyecto:",
                           choices = c("No hay proyectos aprobados" = ""),
                           width = "100%"))
      }
      
      opciones <- setNames(
        paste0(proyectos_validos$Codigo, " - ", proyectos_validos$Titulo),
        paste0(proyectos_validos$Codigo, " - ", proyectos_validos$Titulo)
      )
      
      sel_actual <- isolate(input$proyecto_indicadores)
      if (is.null(sel_actual) || !nzchar(sel_actual) ||
          !sel_actual %in% unname(opciones)) {
        sel_actual <- unname(opciones)[1]
      }
      
      selectInput(ns("proyecto_indicadores"), "Seleccionar Proyecto:",
                  choices  = opciones,
                  selected = sel_actual,
                  width    = "100%")
    })
    
    output$indicador_reporte_sel_ui <- renderUI({
      proyecto_sel <- input$proyecto_indicadores
      
      if (is.null(proyecto_sel) || length(proyecto_sel) == 0 ||
          !nzchar(proyecto_sel) ||
          proyecto_sel %in% c("No hay proyectos aprobados",
                              "Aún no hay indicadores registrados")) {
        return(selectInput(ns("indicador_reporte_sel"), "Seleccionar Indicador:",
                           choices = c("Seleccione un proyecto" = ""),
                           width = "100%"))
      }
      
      nombre_proyecto <- extraer_titulo_selector(proyecto_sel)
      
      if (is.na(nombre_proyecto) || !nzchar(nombre_proyecto) ||
          nombre_proyecto == "-") {
        return(selectInput(ns("indicador_reporte_sel"), "Seleccionar Indicador:",
                           choices = c("Proyecto sin nombre válido" = ""),
                           width = "100%"))
      }
      
      inds <- valores$indicadores %>%
        filter(trimws(as.character(Proyecto)) == trimws(nombre_proyecto)) %>%
        arrange(desc(as.character(FechaRegistro)))
      
      if (nrow(inds) == 0) {
        return(selectInput(ns("indicador_reporte_sel"), "Seleccionar Indicador:",
                           choices = c("No hay indicadores registrados para este proyecto" = ""),
                           width = "100%"))
      }
      
      choices <- setNames(inds$ID, inds$Indicador)
      
      sel_actual <- isolate(input$indicador_reporte_sel)
      if (is.null(sel_actual) || !nzchar(sel_actual) ||
          !sel_actual %in% unname(choices)) {
        sel_actual <- unname(choices)[1]
      }
      
      selectInput(ns("indicador_reporte_sel"), "Seleccionar Indicador:",
                  choices  = choices,
                  selected = sel_actual,
                  width    = "100%")
    })
    
    output$valores_plan_indicador_ui <- renderUI({
      req(input$indicador_reporte_sel)
      
      idx <- which(valores$indicadores$ID == input$indicador_reporte_sel)
      if (length(idx) == 0) return(NULL)
      
      ind <- valores$indicadores[idx, , drop = FALSE]
      
      t_plan <- c(
        as.numeric(ind$T1_Plan[1]) %||% 0,
        as.numeric(ind$T2_Plan[1]) %||% 0,
        as.numeric(ind$T3_Plan[1]) %||% 0,
        as.numeric(ind$T4_Plan[1]) %||% 0
      )
      
      tagList(
        tags$h4(paste("Valores planificados por", tolower(NOMBRE_PERIODO), "(solo lectura)")),
        fluidRow(lapply(seq_len(N_PERIODOS_ANIO), function(k) column(12 %/% N_PERIODOS_ANIO, tags$div(
          style = "background:#eef2ff; padding:12px; border-radius:6px; text-align:center; border-left:4px solid #003366;",
          tags$strong(abrev_periodo(k), " planificado"), tags$br(),
          tags$span(style = "font-size:20px; color:#003366; font-weight:bold;",
                    format(t_plan[k], nsmall = 2))))))
      )
    })
    
    # ─────────────────────────────────────────────
    # PRECARGAR VALORES EJECUTADOS
    # ─────────────────────────────────────────────
    observeEvent(list(input$indicador_reporte_sel, input$proyecto_indicadores), {
      req(input$indicador_reporte_sel)
      
      if (is.null(input$indicador_reporte_sel) ||
          !nzchar(input$indicador_reporte_sel) ||
          input$indicador_reporte_sel == "") {
        return()
      }
      
      idx <- which(valores$indicadores$ID == input$indicador_reporte_sel)
      if (length(idx) == 0) return()
      
      ind <- valores$indicadores[idx, , drop = FALSE]
      
      updateNumericInput(session, "t1_ejec_rep",
                         value = as.numeric(ind$T1_Ejec[1]) %||% 0)
      updateNumericInput(session, "t2_ejec_rep",
                         value = as.numeric(ind$T2_Ejec[1]) %||% 0)
      updateNumericInput(session, "t3_ejec_rep",
                         value = as.numeric(ind$T3_Ejec[1]) %||% 0)
      updateNumericInput(session, "t4_ejec_rep",
                         value = as.numeric(ind$T4_Ejec[1]) %||% 0)
      
      updateTextAreaInput(session, "t1_obs_rep", value = ind$T1_Obs[1] %||% "")
      updateTextAreaInput(session, "t2_obs_rep", value = ind$T2_Obs[1] %||% "")
      updateTextAreaInput(session, "t3_obs_rep", value = ind$T3_Obs[1] %||% "")
      updateTextAreaInput(session, "t4_obs_rep", value = ind$T4_Obs[1] %||% "")
    })
    
    # ─────────────────────────────────────────────
    # GUARDAR REPORTE
    # ─────────────────────────────────────────────
    observeEvent(input$guardar_reporte_indicador, {
      req(input$indicador_reporte_sel)
      
      if (is.null(input$indicador_reporte_sel) ||
          !nzchar(input$indicador_reporte_sel)) {
        showModal(modalDialog(title = "Error",
                              "Seleccione un indicador.", easyClose = TRUE))
        return()
      }
      
      idx <- which(valores$indicadores$ID == input$indicador_reporte_sel)
      if (length(idx) == 0) {
        showModal(modalDialog(title = "Error",
                              "Indicador no encontrado.", easyClose = TRUE))
        return()
      }
      
      valores$indicadores[idx, "T1_Ejec"] <- as.numeric(input$t1_ejec_rep) %||% 0
      valores$indicadores[idx, "T2_Ejec"] <- as.numeric(input$t2_ejec_rep) %||% 0
      valores$indicadores[idx, "T3_Ejec"] <- as.numeric(input$t3_ejec_rep) %||% 0
      valores$indicadores[idx, "T4_Ejec"] <- as.numeric(input$t4_ejec_rep) %||% 0
      valores$indicadores[idx, "T1_Obs"]  <- input$t1_obs_rep %||% ""
      valores$indicadores[idx, "T2_Obs"]  <- input$t2_obs_rep %||% ""
      valores$indicadores[idx, "T3_Obs"]  <- input$t3_obs_rep %||% ""
      valores$indicadores[idx, "T4_Obs"]  <- input$t4_obs_rep %||% ""
      
      guardar_tabla("indicadores", valores$indicadores)
      
      output$tabla_indicadores_resumen <- output$tabla_indicadores_resumen
      output$reporte_indicadores_ui   <- output$reporte_indicadores_ui
      
      showModal(modalDialog(
        title = "Éxito",
        paste0("Reporte guardado para el indicador: ",
               valores$indicadores$Indicador[idx]),
        easyClose = TRUE
      ))
    })
    
    observeEvent(input$limpiar_reporte_indicador, {
      updateNumericInput(session, "t1_ejec_rep", value = 0)
      updateNumericInput(session, "t2_ejec_rep", value = 0)
      updateNumericInput(session, "t3_ejec_rep", value = 0)
      updateNumericInput(session, "t4_ejec_rep", value = 0)
      updateTextAreaInput(session, "t1_obs_rep", value = "")
      updateTextAreaInput(session, "t2_obs_rep", value = "")
      updateTextAreaInput(session, "t3_obs_rep", value = "")
      updateTextAreaInput(session, "t4_obs_rep", value = "")
      showNotification("Formulario limpiado.", type = "default")
    })
    
    # ─────────────────────────────────────────────
    # TABLA RESUMEN DE INDICADORES
    # ─────────────────────────────────────────────
    output$tabla_indicadores_resumen <- renderDT({
      df <- valores$indicadores
      if (is.null(df) || nrow(df) == 0) {
        return(datatable(
          data.frame(Mensaje = "No hay indicadores registrados"),
          options = list(dom = 't'), rownames = FALSE
        ))
      }
      
      proyecto_sel <- input$proyecto_indicadores
      if (!is.null(proyecto_sel) && length(proyecto_sel) > 0 &&
          nzchar(proyecto_sel) &&
          !proyecto_sel %in% c("No hay proyectos",
                               "No hay proyectos aprobados")) {
        nombre_sel <- extraer_titulo_selector(proyecto_sel)
        if (!is.na(nombre_sel) && nzchar(nombre_sel)) {
          df <- df %>% filter(trimws(as.character(Proyecto)) == trimws(nombre_sel))
        }
      }
      
      if (nrow(df) == 0) {
        return(datatable(
          data.frame(Mensaje = "No hay indicadores para este proyecto"),
          options = list(dom = 't'), rownames = FALSE
        ))
      }
      
      df_out <- df %>%
        mutate(
          Total_Plan = T1_Plan + T2_Plan + T3_Plan + T4_Plan,
          Total_Ejec = T1_Ejec + T2_Ejec + T3_Ejec + T4_Ejec,
          `% Cumpl.` = dplyr::case_when(
            Total_Plan == 0 & Total_Ejec == 0 ~ NA_real_,
            Total_Plan == 0 & Total_Ejec >  0 ~ Inf,
            TRUE ~ (Total_Ejec / Total_Plan) * 100
          ),
          Estado = dplyr::case_when(
            is.na(`% Cumpl.`)       ~ "N/A",
            is.infinite(`% Cumpl.`) ~ "Sin planificación",
            `% Cumpl.` >= 90        ~ "Cumplido",
            `% Cumpl.` >= 50        ~ "Parcial",
            TRUE                    ~ "Incumplido"
          )
        ) %>%
        select(Proyecto, Indicador, Periodo, Responsable, Anio,
               Total_Plan, Total_Ejec, `% Cumpl.`, Estado)
      
      datatable(
        df_out,
        selection = "single",
        options = list(scrollX = TRUE, pageLength = 5),
        rownames = FALSE,
        colnames = c("Proyecto", "Indicador", "Período", "Responsable", "Año",
                     "Total Planificado", "Total Ejecutado",
                     "% Cumplimiento", "Estado")
      ) %>%
        formatStyle("Estado",
                    backgroundColor = styleEqual(
                      c("Cumplido", "Parcial", "Incumplido",
                        "N/A", "Sin planificación"),
                      c("#28A745", "#FFC107", "#DC3545", "#E9ECEF", "#C00000")),
                    color = styleEqual(
                      c("Cumplido", "Parcial", "Incumplido",
                        "N/A", "Sin planificación"),
                      c("white", "black", "white", "black", "white")),
                    fontWeight = "bold") %>%
        formatRound(c("Total_Plan", "Total_Ejec"), 2) %>%
        formatRound("% Cumpl.", 2)
    })
    
    # ─────────────────────────────────────────────
    # REPORTE HTML DE INDICADORES
    # ─────────────────────────────────────────────
    output$reporte_indicadores_ui <- renderUI({
      df <- valores$indicadores
      if (is.null(df) || nrow(df) == 0) {
        return(tags$div(
          style = "background-color:#f8f9fa;padding:20px;text-align:center;color:#6c757d;border-radius:5px;",
          icon("info-circle"), " No hay indicadores registrados aún."
        ))
      }
      
      proyecto_sel <- input$proyecto_indicadores
      if (!is.null(proyecto_sel) && length(proyecto_sel) > 0 &&
          nzchar(proyecto_sel) &&
          !proyecto_sel %in% c("No hay proyectos",
                               "No hay proyectos aprobados")) {
        nombre_sel <- extraer_titulo_selector(proyecto_sel)
        if (!is.na(nombre_sel) && nzchar(nombre_sel)) {
          df <- df %>% filter(trimws(as.character(Proyecto)) == trimws(nombre_sel))
        }
      }
      
      if (nrow(df) == 0) {
        return(tags$div(
          style = "background-color:#f8f9fa;padding:20px;text-align:center;color:#6c757d;border-radius:5px;",
          icon("info-circle"), " No hay indicadores para este proyecto."
        ))
      }
      
      df <- df %>% arrange(desc(as.character(FechaRegistro)))
      
      tagList(lapply(seq_len(nrow(df)), function(i) {
        construir_tabla_indicador(df[i, , drop = FALSE])
      }))
    })
    
    # =======================================================
    # 4.3 MEDIOS DE VERIFICACIÓN
    # =======================================================
    
    observeEvent({
      list(input$proyecto_verificacion,
           input$mes_verificacion,
           input$anio_verificacion)
    }, {
      if (is.null(input$proyecto_verificacion) ||
          input$proyecto_verificacion == "" ||
          input$proyecto_verificacion %in% c("No hay proyectos",
                                             "No hay proyectos aprobados")) {
        return()
      }
      if (is.null(input$mes_verificacion) ||
          is.null(input$anio_verificacion)) {
        return()
      }
      
      if (nrow(valores$cronograma) == 0) {
        updateSelectInput(session, "actividad_verificacion",
                          choices = "No hay actividades registradas")
        return()
      }
      
      titulo_buscar <- extraer_titulo(input$proyecto_verificacion)
      if (is.null(titulo_buscar) || is.na(titulo_buscar) ||
          trimws(titulo_buscar) == "") return()
      
      titulo_buscar <- trimws(titulo_buscar)
      
      cronograma_proyecto <- valores$cronograma %>%
        filter(!is.na(DescripcionProyecto),
               grepl(titulo_buscar, DescripcionProyecto, fixed = TRUE))
      
      if (nrow(cronograma_proyecto) == 0) {
        updateSelectInput(session, "actividad_verificacion",
                          choices = "No hay actividades para este proyecto")
        return()
      }
      
      mes_num <- match(input$mes_verificacion, meses_nombres)
      if (is.na(mes_num)) return()
      
      col_gestion <- switch(
        as.character(mes_num),
        "1"="Ene_Gestion","2"="Feb_Gestion","3"="Mar_Gestion","4"="Abr_Gestion",
        "5"="May_Gestion","6"="Jun_Gestion","7"="Jul_Gestion","8"="Ago_Gestion",
        "9"="Sep_Gestion","10"="Oct_Gestion","11"="Nov_Gestion","12"="Dic_Gestion"
      )
      
      actividades_mes <- cronograma_proyecto %>%
        filter(!is.na(.data[[col_gestion]]), .data[[col_gestion]] > 0)
      
      if (nrow(actividades_mes) == 0) {
        actividades_mes <- cronograma_proyecto
        showNotification(
          paste("No hay distribución para", input$mes_verificacion,
                ". Se muestran todas."),
          type = "warning"
        )
      }
      
      choices <- paste(actividades_mes$NumeroActividad,
                       "-", actividades_mes$ActividadesOutput)
      
      session$userData$actividades_verificacion_filtradas <- actividades_mes
      session$userData$choices_verificacion <- choices
      
      updateSelectInput(session, "actividad_verificacion",
                        choices = c("Seleccione una actividad...", choices),
                        selected = "Seleccione una actividad...")
    })
    
    observeEvent(input$guardar_verificacion, {
      # Valores requeridos
      if (is.null(input$actividad_verificacion) ||
          input$actividad_verificacion == "" ||
          input$actividad_verificacion == "Seleccione una actividad..." ||
          input$actividad_verificacion == "No hay actividades para este proyecto" ||
          input$actividad_verificacion == "No hay actividades registradas") {
        showModal(modalDialog(title = "Error",
                              "Seleccione una actividad válida.",
                              easyClose = TRUE))
        return()
      }
      
      if (is.null(input$cargar_documento) &&
          (is.null(input$enlace_externo) || input$enlace_externo == "")) {
        showModal(modalDialog(title = "Error",
                              "Debe cargar un archivo o proporcionar un enlace externo.",
                              easyClose = TRUE))
        return()
      }
      
      codigo <- extraer_codigo(input$proyecto_verificacion)
      act_sel <- input$actividad_verificacion
      num_act <- as.numeric(gsub("^([0-9]+).*", "\\1", act_sel))
      
      act_cron <- valores$cronograma %>%
        filter(NumeroActividad == num_act &
                 grepl(codigo, DescripcionProyecto, ignore.case = TRUE))
      
      if (nrow(act_cron) == 0) {
        showModal(modalDialog(title = "Error",
                              "No se encontró la actividad en el cronograma.",
                              easyClose = TRUE))
        return()
      }
      
      id_actividad_cron <- act_cron$ID[1]
      
      archivo_nombre <- NA
      archivo_ruta <- NA
      if (!is.null(input$cargar_documento)) {
        archivo <- input$cargar_documento
        extension <- tools::file_ext(archivo$name)
        nombre_base <- paste0(codigo, "_",
                              format(Sys.time(), "%Y%m%d%H%M%S"), "_", num_act)
        archivo_nombre <- paste0(nombre_base, ".", extension)
        archivo_ruta <- file.path("documentos_verificacion", archivo_nombre)
        file.copy(archivo$datapath, archivo_ruta, overwrite = TRUE)
      }
      
      nuevo <- data.frame(
        ID = generar_id("MV"),
        Proyecto = codigo,
        ActividadCronogramaID = id_actividad_cron,
        NumeroActividad = num_act,
        Mes = input$mes_verificacion,
        Anio = input$anio_verificacion,
        TipoDocumento = input$tipo_documento,
        NombreDocumento = input$nombre_documento,
        Descripcion = input$descripcion_documento,
        ArchivoRuta = archivo_ruta,
        ArchivoNombre = archivo_nombre,
        EnlaceExterno = ifelse(is.null(input$enlace_externo) ||
                                 input$enlace_externo == "",
                               NA, input$enlace_externo),
        FechaRegistro = as.character(Sys.time()),
        stringsAsFactors = FALSE
      )
      
      if (nrow(valores$medios_verificacion) == 0) {
        valores$medios_verificacion <- nuevo
      } else {
        valores$medios_verificacion <- rbind(valores$medios_verificacion, nuevo)
      }
      guardar_tabla("medios_verificacion", valores$medios_verificacion)
      
      showModal(modalDialog(title = "Éxito",
                            "Medio de verificación guardado correctamente.",
                            easyClose = TRUE))
    })
    
    observeEvent(input$actualizar_verificacion, {
      fila_sel <- input$tabla_verificacion_rows_selected
      if (length(fila_sel) == 0) {
        showModal(modalDialog(title = "Seleccionar",
                              "Seleccione un registro de la tabla.",
                              easyClose = TRUE))
        return()
      }
      
      # Nota: este modo edición es simplificado. Puede ampliarse si lo requieres.
      reg <- valores$medios_verificacion[fila_sel, ]
      
      updateSelectInput(session, "tipo_documento", selected = reg$TipoDocumento)
      updateTextInput(session, "nombre_documento", value = reg$NombreDocumento)
      updateTextAreaInput(session, "descripcion_documento", value = reg$Descripcion)
      updateTextInput(session, "enlace_externo",
                      value = ifelse(is.na(reg$EnlaceExterno), "",
                                     reg$EnlaceExterno))
      
      showNotification("Registro cargado. Modifique y presione 'Guardar' para crear uno nuevo.",
                       type = "warning")
    })
    
    observeEvent(input$eliminar_verificacion, {
      fila_sel <- input$tabla_verificacion_rows_selected
      if (length(fila_sel) == 0) {
        showModal(modalDialog(title = "Advertencia",
                              "Seleccione un registro.", easyClose = TRUE))
        return()
      }
      showModal(modalDialog(
        title = "Confirmar eliminación",
        "¿Eliminar este medio de verificación?",
        footer = tagList(
          actionButton(ns("confirmar_eliminar_verificacion"),
                       "Sí, eliminar", class = "btn-danger"),
          modalButton("Cancelar")
        )
      ))
    })
    
    observeEvent(input$confirmar_eliminar_verificacion, {
      fila_sel <- input$tabla_verificacion_rows_selected
      if (length(fila_sel) > 0) {
        reg <- valores$medios_verificacion[fila_sel, ]
        if (!is.na(reg$ArchivoRuta) && file.exists(reg$ArchivoRuta)) {
          file.remove(reg$ArchivoRuta)
        }
        valores$medios_verificacion <- valores$medios_verificacion[-fila_sel, ]
        guardar_tabla("medios_verificacion", valores$medios_verificacion)
        removeModal()
        showNotification("Registro eliminado.", type = "warning")
      }
    })
    
    observeEvent(input$limpiar_verificacion, {
      updateSelectInput(session, "tipo_documento", selected = "PDF")
      updateTextInput(session, "nombre_documento", value = "")
      updateTextAreaInput(session, "descripcion_documento", value = "")
      updateTextInput(session, "enlace_externo", value = "")
      shinyjs::reset("cargar_documento")
      showNotification("Formulario limpiado.", type = "warning")
    })
    
    observeEvent(input$ver_documento, {
      fila_sel <- input$tabla_verificacion_rows_selected
      if (length(fila_sel) == 0) {
        showModal(modalDialog(title = "Advertencia",
                              "Seleccione un registro.", easyClose = TRUE))
        return()
      }
      
      reg <- valores$medios_verificacion[fila_sel, ]
      
      if (!is.na(reg$EnlaceExterno) && reg$EnlaceExterno != "") {
        showModal(modalDialog(
          title = "Enlace externo",
          tags$a(href = reg$EnlaceExterno, target = "_blank",
                 "Abrir enlace en nueva pestaña"),
          easyClose = TRUE
        ))
      } else if (!is.na(reg$ArchivoRuta) && file.exists(reg$ArchivoRuta)) {
        showModal(modalDialog(
          title = "Archivo",
          tags$a(href = reg$ArchivoRuta, target = "_blank",
                 "Abrir documento"),
          easyClose = TRUE
        ))
      } else {
        showModal(modalDialog(title = "Error",
                              "No se encontró el documento.",
                              easyClose = TRUE))
      }
    })
    
    output$tabla_verificacion <- renderDT({
      if (nrow(valores$medios_verificacion) == 0) {
        return(datatable(
          data.frame(Mensaje = "No hay medios de verificación registrados"),
          options = list(dom = "t"), rownames = FALSE
        ))
      }
      
      medios_filtrados <- valores$medios_verificacion
      if (!is.null(input$proyecto_verificacion) &&
          nzchar(input$proyecto_verificacion) &&
          !input$proyecto_verificacion %in% c("No hay proyectos",
                                              "No hay proyectos aprobados")) {
        codigo_sel <- trimws(as.character(extraer_codigo(input$proyecto_verificacion)[1]))
        medios_filtrados <- medios_filtrados %>%
          filter(trimws(as.character(Proyecto)) == codigo_sel)
      }
      
      datos <- medios_filtrados %>%
        left_join(
          valores$cronograma %>%
            select(ID, DescripcionProyecto, ActividadesOutput),
          by = c("ActividadCronogramaID" = "ID")
        ) %>%
        mutate(
          Codigo = sapply(as.character(Proyecto), function(x) {
            cod <- trimws(extraer_codigo(x))
            if (is.na(cod) || !grepl("^PROY-", cod)) "" else cod
          }),
          NombreProyecto = sapply(as.character(DescripcionProyecto), function(x) {
            if (is.na(x) || trimws(x) == "") return("(Sin proyecto)")
            titulo <- extraer_titulo(x)
            if (!is.na(titulo) && trimws(titulo) != "") return(trimws(titulo))
            trimws(x)
          }),
          ActividadDesc = ifelse(
            is.na(ActividadesOutput) | trimws(ActividadesOutput) == "",
            paste("Actividad", NumeroActividad),
            ActividadesOutput
          )
        ) %>%
        select(Codigo, NombreProyecto, NumeroActividad, ActividadDesc,
               Mes, Anio, TipoDocumento, NombreDocumento, Descripcion,
               EnlaceExterno, ArchivoNombre)
      
      datatable(
        datos,
        colnames = c("Código", "Proyecto", "N.º Actividad", "Actividad",
                     "Mes", "Año", "Tipo de Documento", "Nombre del Documento",
                     "Descripción", "Enlace Externo", "Archivo"),
        options = list(scrollX = TRUE, pageLength = 5, autoWidth = TRUE),
        rownames = FALSE
      )
    })
    
    output$vista_previa_documento <- renderUI({
      fila_sel <- input$tabla_verificacion_rows_selected
      if (length(fila_sel) == 0) {
        return(tags$div(
          style = "color:#6c757d; font-style:italic; padding:20px; text-align:center;",
          "Seleccione un registro de la tabla para ver la vista previa."
        ))
      }
      
      reg <- valores$medios_verificacion[fila_sel, ]
      
      if (!is.na(reg$EnlaceExterno) && reg$EnlaceExterno != "") {
        tags$div(
          style = "background-color:#f8f9fa; padding:15px; border-radius:5px;",
          tags$strong("Enlace externo: "),
          tags$a(href = reg$EnlaceExterno, target = "_blank",
                 reg$EnlaceExterno, style = "word-break:break-all;")
        )
      } else if (!is.na(reg$ArchivoRuta) && file.exists(reg$ArchivoRuta)) {
        tags$div(
          style = "background-color:#f8f9fa; padding:15px; border-radius:5px;",
          tags$strong("Archivo local: "),
          tags$span(reg$ArchivoNombre),
          tags$br(), tags$br(),
          tags$a(href = reg$ArchivoRuta, target = "_blank",
                 "Abrir documento", class = "btn btn-primary btn-sm")
        )
      } else {
        tags$div(style = "color:#dc3545;", "No hay documento asociado.")
      }
    })
    
    # =======================================================
    # 4.4 ALERTAS Y VENCIMIENTOS
    # =======================================================
    
    output$alertas_criticas <- renderInfoBox({
      vencidos <- sum(as.Date(valores$proyectos$FechaFin) < Sys.Date(),
                      na.rm = TRUE)
      infoBox("Alertas Críticas", vencidos,
              icon = icon("exclamation-triangle"), color = "red")
    })
    
    output$vencimientos_proximos <- renderInfoBox({
      proximos <- sum(
        as.Date(valores$proyectos$FechaFin) >= Sys.Date() &
          as.Date(valores$proyectos$FechaFin) <= Sys.Date() + 30,
        na.rm = TRUE
      )
      infoBox("Vencimientos Próximos (30 días)", proximos,
              icon = icon("clock"), color = "yellow")
    })
    
    output$tareas_atrasadas <- renderInfoBox({
      if (nrow(valores$cronograma) == 0) {
        return(infoBox("Tareas Atrasadas", 0,
                       icon = icon("tasks"), color = "red"))
      }
      
      seguimiento_con_id <- valores$seguimiento %>%
        mutate(
          CodigoProyecto = Proyecto,
          NumeroActividad = as.numeric(gsub("^([0-9]+).*", "\\1", Actividad))
        )
      
      crono_con_seguimiento <- valores$cronograma %>%
        mutate(CodigoProyecto = extraer_codigo(DescripcionProyecto)) %>%
        select(ID, CodigoProyecto, NumeroActividad, FechaFin) %>%
        left_join(
          seguimiento_con_id %>%
            select(Proyecto, NumeroActividad, GestionPorcentaje),
          by = c("CodigoProyecto" = "Proyecto", "NumeroActividad")
        ) %>%
        group_by(ID) %>%
        summarise(
          FechaFin = first(FechaFin),
          MaxGestion = max(GestionPorcentaje, na.rm = TRUE),
          .groups = "drop"
        ) %>%
        mutate(MaxGestion = ifelse(is.infinite(MaxGestion),
                                   NA_real_, MaxGestion))
      
      atrasadas <- crono_con_seguimiento %>%
        filter(
          as.Date(FechaFin) < Sys.Date(),
          (is.na(MaxGestion) | MaxGestion < 100)
        ) %>%
        nrow()
      
      infoBox("Tareas Atrasadas", atrasadas,
              icon = icon("tasks"), color = "red")
    })
    
    output$tabla_fechas_limite <- renderDT({
      if (nrow(valores$proyectos) == 0) {
        return(datatable(
          data.frame(Mensaje = "Sin proyectos"),
          options = list(dom = 't')
        ))
      }
      
      datos <- valores$proyectos %>%
        filter(as.Date(FechaFin) >= Sys.Date() &
                 as.Date(FechaFin) <= Sys.Date() + 15) %>%
        select(Codigo, Titulo, Director, FechaFin)
      
      datatable(datos, options = list(pageLength = 5), rownames = FALSE) %>%
        formatDate("FechaFin", method = "toLocaleDateString")
    })
    
    output$tabla_tareas_atrasadas <- renderDT({
      if (nrow(valores$cronograma) == 0) {
        return(datatable(
          data.frame(Mensaje = "Sin actividades"),
          options = list(dom = 't')
        ))
      }
      
      seguimiento_con_id <- valores$seguimiento %>%
        mutate(
          CodigoProyecto = Proyecto,
          NumeroActividad = as.numeric(gsub("^([0-9]+).*", "\\1", Actividad))
        )
      
      crono_con_seguimiento <- valores$cronograma %>%
        mutate(CodigoProyecto = extraer_codigo(DescripcionProyecto)) %>%
        select(ID, CodigoProyecto, NumeroActividad, FechaFin,
               DescripcionProyecto, ActividadesOutput, Responsables) %>%
        left_join(
          seguimiento_con_id %>%
            select(CodigoProyecto, NumeroActividad, GestionPorcentaje),
          by = c("CodigoProyecto", "NumeroActividad")
        ) %>%
        group_by(ID) %>%
        summarise(
          CodigoProyecto = first(CodigoProyecto),
          DescripcionProyecto = first(DescripcionProyecto),
          ActividadesOutput = first(ActividadesOutput),
          FechaFin = first(FechaFin),
          Responsables = first(Responsables),
          MaxGestion = max(GestionPorcentaje, na.rm = TRUE),
          .groups = "drop"
        ) %>%
        mutate(MaxGestion = ifelse(is.infinite(MaxGestion),
                                   NA_real_, MaxGestion))
      
      atrasadas <- crono_con_seguimiento %>%
        filter(
          as.Date(FechaFin) < Sys.Date(),
          (is.na(MaxGestion) | MaxGestion < 100)
        ) %>%
        select(DescripcionProyecto, ActividadesOutput, FechaFin,
               Responsables, MaxGestion)
      
      if (nrow(atrasadas) == 0) {
        return(datatable(
          data.frame(Mensaje = "No hay tareas atrasadas"),
          options = list(dom = 't')
        ))
      }
      
      datatable(
        atrasadas,
        options = list(pageLength = 5, scrollX = TRUE),
        rownames = FALSE,
        colnames = c("Proyecto", "Actividad", "Fecha Fin Planificada",
                     "Responsables", "Máx. Ejecución (%)")
      )
    })
    
    output$panel_alertas <- renderUI({
      alertas <- list()
      
      if (nrow(valores$proyectos) > 0) {
        vencidos <- valores$proyectos[
          as.Date(valores$proyectos$FechaFin) < Sys.Date(), ]
        if (nrow(vencidos) > 0) {
          alertas <- c(alertas,
                       tags$div(class = "alert alert-danger",
                                tags$strong("Proyectos vencidos:"),
                                tags$ul(lapply(vencidos$Codigo,
                                               function(x) tags$li(x)))))
        }
      }
      
      if (nrow(valores$cronograma) > 0) {
        atrasadas <- valores$cronograma[
          as.Date(valores$cronograma$FechaFin) < Sys.Date(), ]
        if (nrow(atrasadas) > 0) {
          alertas <- c(alertas,
                       tags$div(class = "alert alert-warning",
                                tags$strong("Actividades atrasadas:"),
                                tags$ul(lapply(atrasadas$ActividadesOutput,
                                               function(x) tags$li(x)))))
        }
      }
      
      if (length(alertas) == 0) {
        tags$div(class = "alert alert-success", "No hay alertas activas.")
      } else {
        tagList(alertas)
      }
    })
    # ─────────────────────────────────────────────
    # DEVOLVER AL MÓDULO PADRE
    # ─────────────────────────────────────────────
    return(list(
      seguimiento_display = seguimiento_display
    ))
  })
}