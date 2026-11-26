# ============================================================
# MÓDULO: Protección de datos (Server) — versión 4
# ============================================================
mod_proteccion_datos_server <- function(id, valores, usuario) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    if (!tiene_permiso(usuario, "proteccion_datos")) return(invisible(NULL))
    refrescar <- reactiveVal(0)
    # Este módulo lee directamente el almacén (todos los proyectos), no la vista de la sesión
    todas <- reactive({ refrescar(); valores$proyectos
      setNames(lapply(TABLAS_PROYECTO, almacen_leer), TABLAS_PROYECTO) })

    output$tabla_titulares <- renderDT(datatable(
      TITULARES, rownames = FALSE, options = list(dom = "t", ordering = FALSE, scrollX = TRUE),
      colnames = c("Titular", "Datos que se recogen", "Dónde se guardan", "Categoría")))
    output$tabla_conteo <- renderDT(datatable(contar_titulares(todas()$proyectos), rownames = FALSE,
                                              options = list(dom = "t", ordering = FALSE)))
    output$descargar_registro <- downloadHandler(
      filename = function() paste0("registro_titulares_", Sys.Date(), ".xlsx"),
      content = function(file) {
        plazos <- data.frame(
          Concepto = c("Base de legitimación", "Conservación de proyectos finalizados",
                       "Conservación de proyectos no aprobados", "Tratamiento al vencer el plazo",
                       "Seudonimización", "Contraseñas"),
          Valor = c(cfg("proteccion_datos", "base_legitimacion", default = "Cumplimiento de una obligación legal"),
                    paste(cfg("proteccion_datos", "anios_conservacion_tras_cierre", default = 5), "años desde la fecha de fin (referencial)"),
                    if (is.null(cfg("proteccion_datos", "anios_conservacion_no_aprobados"))) "Por definir con Protección de Datos"
                    else paste(cfg("proteccion_datos", "anios_conservacion_no_aprobados"), "años desde el registro"),
                    "Seudonimización de los datos identificativos; se conservan los resultados de investigación",
                    "HMAC-SHA256 con clave secreta institucional (variable PROINV_CLAVE_SEUDONIMO)",
                    "Solo hash bcrypt-pbkdf con sal; nunca en claro"), stringsAsFactors = FALSE)
        writexl::write_xlsx(list(Titulares = TITULARES, Registros = contar_titulares(todas()$proyectos),
                                 Plazos = plazos), path = file)
        registrar_bitacora("descargar_registro_titulares")
      })

    output$descargar_seudonimizado <- downloadHandler(
      filename = function() paste0("datos_seudonimizados_", Sys.Date(), ".xlsx"),
      content = function(file) {
        t <- seudonimizar_tablas(todas())
        hojas <- lapply(t, function(df) if (is.null(df) || nrow(df) == 0) data.frame(Mensaje = "Sin datos") else df)
        names(hojas) <- substr(names(hojas), 1, 31)
        writexl::write_xlsx(hojas, path = file)
        registrar_bitacora("exportar_seudonimizado")
      })

    a_depurar <- reactive(proyectos_para_depurar(todas()$proyectos))
    output$texto_plazos <- renderUI(tags$p(sprintf(
      "Proyectos finalizados: se seudonimizan %s años después de su fecha de fin. Proyectos no aprobados: %s. La depuración reemplaza en los datos guardados los datos identificativos por códigos y no se puede deshacer.",
      cfg("proteccion_datos", "anios_conservacion_tras_cierre", default = 5),
      if (is.null(cfg("proteccion_datos", "anios_conservacion_no_aprobados"))) "plazo por definir con Protección de Datos (no se depuran)"
      else paste(cfg("proteccion_datos", "anios_conservacion_no_aprobados"), "años después de su registro"))))
    output$tabla_depurar <- renderDT({
      d <- a_depurar()
      if (nrow(d) == 0) return(datatable(data.frame(Mensaje = "No hay proyectos con el plazo vencido."),
                                         rownames = FALSE, options = list(dom = "t")))
      datatable(d[, intersect(c("Codigo", "Titulo", "Estado", "FechaFin", "VenceConservacion"), names(d))],
                rownames = FALSE, options = list(dom = "tp", pageLength = 5))
    })
    output$boton_depurar <- renderUI({
      if (nrow(a_depurar()) == 0) return(NULL)
      actionButton(ns("depurar"), paste("Depurar", nrow(a_depurar()), "proyecto(s)"), class = "btn-danger", icon = icon("user-secret"))
    })
    observeEvent(input$depurar, {
      showModal(modalDialog(title = "Confirmar depuración",
        "Se reemplazarán los datos identificativos de los proyectos listados por códigos. Esta acción no se puede deshacer.",
        footer = tagList(actionButton(ns("ok_depurar"), "Sí, depurar", class = "btn-danger"), modalButton("Cancelar"))))
    })
    observeEvent(input$ok_depurar, {
      removeModal()
      cods <- a_depurar()$Codigo
      t <- todas()
      parte <- list()
      for (nm in names(t)) parte[[nm]] <- if (nrow(t[[nm]]) > 0) t[[nm]][claves_proyecto(nm, t[[nm]]) %in% cods, , drop = FALSE] else t[[nm]]
      seud <- tryCatch(seudonimizar_tablas(parte), error = function(e) e)
      if (inherits(seud, "error")) { showNotification(conditionMessage(seud), type = "error", duration = 10); return() }
      for (nm in names(t)) {
        resto <- if (nrow(t[[nm]]) > 0) t[[nm]][!claves_proyecto(nm, t[[nm]]) %in% cods, , drop = FALSE] else t[[nm]]
        nuevo <- seud[[nm]]
        if (nm == "proyectos" && nrow(nuevo) > 0) nuevo$Depurado <- as.character(Sys.Date())
        almacen_escribir(nm, unir_tablas(resto, nuevo))
      }
      registrar_bitacora("depuracion", paste(cods, collapse = ", "))
      refrescar(refrescar() + 1)
      showModal(modalDialog(title = "Depuración aplicada",
        paste("Se seudonimizaron", length(cods), "proyecto(s). Los cambios se verán al volver a ingresar."), easyClose = TRUE))
    })
    output$tabla_bitacora <- renderDT({
      refrescar(); b <- almacen_leer("bitacora"); req(nrow(b) > 0)
      datatable(b[rev(seq_len(nrow(b))), , drop = FALSE], rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE))
    })
  })
}
