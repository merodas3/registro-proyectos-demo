# ============================================================
# MÓDULO: Panel consolidado de la Dirección (Server) — versión 4
# ============================================================
mod_panel_direccion_server <- function(id, valores, usuario) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    if (!tiene_permiso(usuario, "panel")) return(invisible(NULL))   # doble control

    base <- reactive(consolidar_proyectos(valores$proyectos, valores$seguimiento, valores$cronograma))

    observe({
      b <- base()
      conv <- sort(unique(c(CONVOCATORIA_VIGENTE, b$Convocatoria)))
      anios <- sort(unique(c(b$AnioPostulacion, b$AnioInicio)), decreasing = TRUE)
      updateSelectInput(session, "f_convocatoria", choices = c("Todas", conv),
                        selected = isolate(input$f_convocatoria) %||% "Todas")
      updateSelectInput(session, "f_anio", choices = c("Todos", anios[!is.na(anios)]),
                        selected = isolate(input$f_anio) %||% "Todos")
    })

    datos <- reactive(filtrar_panel(base(), input$f_convocatoria, input$f_facultad,
                                    input$f_anio, input$f_tipo_anio))

    vb <- function(valor, texto, ic, color) valueBox(valor, texto, icon = icon(ic), color = color)
    output$vb_total      <- renderValueBox(vb(nrow(datos()), "Proyectos", "folder-open", "blue"))
    output$vb_aprobados  <- renderValueBox(vb(sum(datos()$Estado == "Aprobado", na.rm = TRUE), "Aprobados", "check", "green"))
    output$vb_pendientes <- renderValueBox(vb(sum(datos()$Estado == "Pendiente", na.rm = TRUE), "Pendientes", "hourglass-half", "yellow"))
    output$vb_rechazados <- renderValueBox(vb(sum(datos()$Estado == "Rechazado", na.rm = TRUE), "Rechazados", "times", "red"))
    output$vb_avance <- renderValueBox({
      a <- datos()$AvanceGestion[datos()$Estado == "Aprobado"]
      vb(if (all(is.na(a))) "—" else paste0(round(mean(a, na.rm = TRUE), 1), " %"),
         "Avance de gestión promedio", "tasks", "purple")
    })
    output$vb_ppto <- renderValueBox({
      d <- datos()[datos()$Estado == "Aprobado", , drop = FALSE]
      pl <- sum(d$PptoPlanificado); ej <- sum(d$PptoEjecutado)
      vb(if (pl > 0) paste0(round(ej / pl * 100, 1), " %") else "—", "Ejecución presupuestaria", "dollar-sign", "teal")
    })

    output$graf_facultad <- renderPlotly({
      d <- datos(); req(nrow(d) > 0)
      t <- as.data.frame(table(Facultad = sub("^Facultad de ", "", d$Facultad), Estado = d$Estado))
      t <- t[t$Freq > 0, , drop = FALSE]
      plot_ly(t, x = ~Freq, y = ~Facultad, color = ~Estado, type = "bar", orientation = "h",
              colors = c(Aprobado = "#28a745", Pendiente = "#ffc107", Rechazado = "#dc3545")) %>%
        layout(barmode = "stack", xaxis = list(title = "Proyectos"), yaxis = list(title = ""),
               margin = list(l = 10), legend = list(orientation = "h"))
    })
    output$graf_avance <- renderPlotly({
      d <- datos(); d <- d[d$Estado == "Aprobado", , drop = FALSE]; req(nrow(d) > 0)
      plot_ly(d, x = ~Codigo, y = ~AvanceGestion, type = "bar", name = "Avance de gestión (%)") %>%
        add_trace(y = ~EjecucionPpto, name = "Ejecución presupuestaria (%)") %>%
        layout(barmode = "group", yaxis = list(title = "%", range = c(0, 110)), xaxis = list(title = ""),
               legend = list(orientation = "h"))
    })

    # Prelación (bases v6, sección 13)
    prel <- reactive({
      d <- datos(); if (nrow(d) == 0) return(data.frame())
      p <- valores$proyectos[valores$proyectos$Codigo %in% d$Codigo, , drop = FALSE]
      p <- p[is.na(p$Estado) | p$Estado != "Rechazado" | !is.na(suppressWarnings(as.numeric(p$PuntajeFinal %||% NA))), , drop = FALSE]
      prelacion(p)
    })
    output$resumen_prelacion <- renderUI({
      pr <- prel(); pres <- cfg("evaluacion", "presupuesto_disponible_usd")
      tags$p(sprintf("Umbral: %s/100. Proyectos que lo superan: %d. %s", umbral_aprobacion(),
                     sum(isTRUE_v(pr$SuperaUmbral)),
                     if (is.null(pres)) "Presupuesto disponible no definido (evaluacion: presupuesto_disponible_usd)."
                     else paste("Presupuesto disponible:", formato_usd(pres))))
    })
    output$tabla_prelacion <- renderDT({
      pr <- prel(); req(nrow(pr) > 0)
      d <- data.frame(Orden = pr$Orden, Codigo = pr$Codigo, Titulo = pr$Titulo, Estado = pr$Estado,
                      Puntaje = pr$PuntajeFinal,
                      Umbral = ifelse(is.na(pr$SuperaUmbral), "Sin evaluar", ifelse(pr$SuperaUmbral, "Supera", "No alcanza")),
                      Monto = pr$Monto, Acumulado = pr$MontoAcumulado,
                      Presupuesto = ifelse(is.na(pr$DentroPresupuesto), "—", ifelse(pr$DentroPresupuesto, "Dentro", "Fuera")),
                      stringsAsFactors = FALSE)
      datatable(d, rownames = FALSE, options = list(pageLength = 10, ordering = FALSE, scrollX = TRUE),
                colnames = c("Orden", "Código", "Título", "Estado", "Puntaje", "Umbral", "Monto solicitado",
                             "Monto acumulado", "Presupuesto")) %>%
        formatCurrency(c("Monto", "Acumulado"), "$") %>%
        formatStyle("Umbral", color = styleEqual(c("Supera", "No alcanza"), c("#28a745", "#dc3545")),
                    fontWeight = "bold")
    })

    tabla_mostrar <- reactive({
      d <- datos()
      d[, c("Codigo", "Titulo", "Convocatoria", "Facultad", "Categoria", "Estado", "PuntajeFinal",
            "AnioPostulacion", "AnioInicio", "MontoUC", "AvanceGestion", "PptoPlanificado",
            "PptoEjecutado", "EjecucionPpto", "Semaforo"), drop = FALSE]
    })
    output$tabla_panel <- renderDT({
      d <- tabla_mostrar(); req(nrow(d) > 0)
      datatable(d, rownames = FALSE, options = list(pageLength = 15, scrollX = TRUE),
                colnames = c("Código", "Título", "Convocatoria", "Facultad", "Categoría", "Estado", "Puntaje",
                             "Año postulación", "Año inicio", "Monto UCACUE", "Avance gestión (%)",
                             "Ppto. planificado", "Ppto. ejecutado", "Ejecución ppto. (%)", "Semáforo")) %>%
        formatCurrency(c("MontoUC", "PptoPlanificado", "PptoEjecutado"), "$") %>%
        formatStyle("Semaforo", backgroundColor = styleEqual(c("Verde", "Amarillo", "Rojo"),
                                                              c("#d4edda", "#fff3cd", "#f8d7da")))
    })
    output$descargar_panel <- downloadHandler(
      filename = function() paste0("panel_direccion_", Sys.Date(), ".xlsx"),
      content = function(file) {
        writexl::write_xlsx(list(Panel = tabla_mostrar(),
                                 Prelacion = if (nrow(prel())) prel()[, intersect(c("Orden", "Codigo", "Titulo", "Estado", "PuntajeFinal", "Monto", "MontoAcumulado", "DentroPresupuesto"), names(prel()))] else data.frame(Mensaje = "Sin datos")),
                            path = file)
      })
  })
}
