# ============================================================
# MÓDULO: Gestionar Proyectos (Server)
# ============================================================
mod_proyectos_server <- function(id, valores, usuario, ruta_pdf_generado = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    puede <- function(permiso) tiene_permiso(usuario, permiso)
    es_direccion <- puede("aprobar")

    # ─────────────────────────────────────────────
    # BOTONES SEGÚN EL ROL
    # ─────────────────────────────────────────────
    output$botones_accion <- renderUI({
      b <- function(idb, txt, clase, ic) column(2, actionButton(ns(idb), txt, class = paste(clase, "btn-margin"),
                                                                icon = icon(ic), width = "100%"))
      fluidRow(
        if (es_direccion) b("registrar_evaluacion_btn", "Registrar evaluación", "btn-info", "star-half-alt"),
        if (es_direccion) b("aprobar_proyecto", "Aprobar", "btn-success", "check"),
        if (es_direccion) b("rechazar_proyecto", "Rechazar", "btn-danger", "times"),
        b("editar_proyecto_btn", "Editar", "btn-warning", "edit"),
        b("eliminar_proyecto_btn", "Eliminar", "btn-danger", "trash"),
        b("ver_detalles_proyecto", "Ver detalles", "btn-primary", "search"),
        if (es_direccion) b("asignar_usuario_btn", "Asignar postulante", "btn-default", "user-tag")
      )
    })
    
    # ─────────────────────────────────────────────
    # ACTUALIZAR SELECTOR DE PROYECTOS PARA PDF
    # ─────────────────────────────────────────────
    observe({
      req(valores$proyectos)
      
      proyectos_validos <- valores$proyectos[
        is.na(valores$proyectos$Estado) | valores$proyectos$Estado != "Rechazado", ,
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
      
      updateSelectInput(session, "proyecto_pdf", choices = choices)
    })
    
    # ─────────────────────────────────────────────
    # TABLA DE PROYECTOS
    # ─────────────────────────────────────────────
    output$tabla_proyectos <- renderDT({
      req(nrow(valores$proyectos) > 0)
      datos <- valores$proyectos
      
      if (!is.null(input$buscar_proyectos) && input$buscar_proyectos != "") {
        datos <- datos %>%
          filter(grepl(escapar_regex(input$buscar_proyectos), Codigo, ignore.case = TRUE) |
                   grepl(escapar_regex(input$buscar_proyectos), Titulo, ignore.case = TRUE) |
                   grepl(escapar_regex(input$buscar_proyectos), Responsable, ignore.case = TRUE) |
                   grepl(escapar_regex(input$buscar_proyectos), Director, ignore.case = TRUE))
      }
      if (!is.null(input$filtro_area) && input$filtro_area != "Todas") {
        datos <- datos %>% filter(Area == input$filtro_area)
      }
      if (!is.null(input$filtro_estado) && input$filtro_estado != "Todos") {
        datos <- datos %>% filter(Estado == input$filtro_estado)
      }
      datos <- ordenar_por_puntaje(datos)
      
      for (col in c("Completo", "PuntajeFinal", "Usuario")) if (!col %in% names(datos)) datos[[col]] <- NA
      datos$PuntajeFinal <- suppressWarnings(as.numeric(datos$PuntajeFinal))
      datos <- datos %>%
        select(Codigo, Titulo, Director, Area, Estado, PuntajeFinal, Completo,
               FechaInicio, FechaFin, DuracionMeses, Usuario)
      
      datatable(
        datos,
        selection = "single",
        options = list(scrollX = TRUE, pageLength = 10, ordering = FALSE),
        rownames = FALSE,
        colnames = c("Código", "Título", "Director", "Facultad", "Estado",
                     paste0("Puntaje (umbral ", umbral_aprobacion(), ")"), "Completo",
                     "Inicio", "Fin", "Meses", "Usuario")
      ) %>% formatStyle("PuntajeFinal",
                        color = styleInterval(umbral_aprobacion() - 0.001, c("#dc3545", "#28a745")),
                        fontWeight = "bold")
    })
    
    # ─────────────────────────────────────────────
    # INFO DE APROBACIÓN
    # ─────────────────────────────────────────────
    output$info_aprobacion_proyectos <- renderUI({
      if (nrow(valores$proyectos) == 0) return(NULL)
      
      pendientes <- sum(valores$proyectos$Estado == "Pendiente", na.rm = TRUE)
      
      if (pendientes > 0) {
        tags$div(
          style = "background-color: #fff3cd; color: #856404; padding: 12px; border-radius: 5px; border-left: 5px solid #ffc107; margin-bottom: 10px;",
          icon("exclamation-triangle"), tags$strong(" Atención: "),
          paste0("Hay ", pendientes, " proyecto(s) pendiente(s) de aprobación. "),
          "Seleccione un proyecto en la tabla y presione ",
          tags$strong("'Aprobar Seleccionado'"),
          " para asignarle un código (PROY-XXXX) y habilitar su monitoreo."
        )
      } else {
        tags$div(
          style = "background-color: #d4edda; color: #155724; padding: 12px; border-radius: 5px; border-left: 5px solid #28a745; margin-bottom: 10px;",
          icon("check-circle"), tags$strong(" No hay proyectos pendientes de aprobación.")
        )
      }
    })
    
    # ─────────────────────────────────────────────
    # APROBAR PROYECTO
    # ─────────────────────────────────────────────
    observeEvent(input$aprobar_proyecto, {
      fila_sel <- input$tabla_proyectos_rows_selected
      if (length(fila_sel) == 0) {
        showModal(modalDialog(title = "Seleccionar",
                              "Seleccione un proyecto.", easyClose = TRUE))
        return()
      }
      
      # Necesitamos el proyecto real (la tabla puede estar filtrada)
      proyecto <- obtener_proyecto_filtrado(fila_sel)
      if (is.null(proyecto)) return()
      
      if (!es_direccion) return()
      if (proyecto$Estado == "Aprobado") {
        showModal(modalDialog(title = "Información",
                              "El proyecto ya está aprobado.",
                              easyClose = TRUE))
        return()
      }
      motivo <- motivo_no_aprobable(if ("PuntajeFinal" %in% names(proyecto)) proyecto$PuntajeFinal else NA)
      if (nzchar(motivo)) {
        showModal(modalDialog(title = "No se puede aprobar", motivo,
                              tags$p("Bases v6, sección 13: solo se adjudican las propuestas con 80 o más sobre 100, en orden de mayor a menor puntaje."),
                              easyClose = TRUE))
        return()
      }
      
      pend <- if ("Pendientes" %in% names(proyecto)) as.character(proyecto$Pendientes) else ""
      pend <- if (is.na(pend) || !nzchar(pend)) character(0) else strsplit(pend, " | ", fixed = TRUE)[[1]]
      showModal(modalDialog(
        title = "Confirmar aprobación",
        tags$div(
          tags$h4("¿Aprobar el siguiente proyecto?"),
          tags$hr(),
          tags$p(strong("Código provisional:"), proyecto$Codigo),
          tags$p(strong("Título:"), proyecto$Titulo),
          tags$p(strong("Director:"), proyecto$Director),
          tags$p(strong("Puntaje final de la evaluación por pares:"), proyecto$PuntajeFinal),
          if (length(pend)) tags$div(class = "alert alert-warning",
            tags$strong("Atención: la postulación tiene elementos pendientes:"),
            tags$ul(lapply(pend, tags$li)))
        ),
        footer = tagList(
          actionButton(ns("confirmar_aprobar"), "Sí, aprobar",
                       class = "btn-success"),
          modalButton("Cancelar")
        )
      ))
    })
    
    observeEvent(input$confirmar_aprobar, {
      fila_sel <- input$tabla_proyectos_rows_selected
      if (length(fila_sel) == 0) { removeModal(); return() }
      
      proyecto <- obtener_proyecto_filtrado(fila_sel)
      if (is.null(proyecto) || !es_direccion) { removeModal(); return() }
      if (nzchar(motivo_no_aprobable(proyecto$PuntajeFinal %||% NA))) { removeModal(); return() }
      
      # Asignar código definitivo (solo cuenta códigos definitivos PROY-0001, no PROY-P0001)
      codigos <- as.character(valores$proyectos$Codigo)
      todos <- unique(c(codigos, codigos_almacenados()))
      nums <- suppressWarnings(as.integer(sub("^PROY-", "", todos[grepl("^PROY-[0-9]+$", todos)])))
      nuevo_num <- if (length(nums) == 0 || all(is.na(nums))) 1 else max(nums, na.rm = TRUE) + 1
      codigo_nuevo <- sprintf("PROY-%04d", nuevo_num)
      codigo_anterior <- trimws(as.character(proyecto$Codigo))

      idx <- which(trimws(codigos) == codigo_anterior)
      if (length(idx) != 1 || !nzchar(codigo_anterior)) {
        removeModal()
        showModal(modalDialog(title = "Error",
                              "No se pudo identificar un único proyecto con ese código.", easyClose = TRUE))
        return()
      }

      df_p <- valores$proyectos
      for (col in c("FechaAprobacion", "CodigoProvisional")) if (!col %in% names(df_p)) df_p[[col]] <- NA
      df_p$Estado[idx] <- "Aprobado"
      df_p$Codigo[idx] <- codigo_nuevo
      df_p$CodigoProvisional[idx] <- codigo_anterior
      df_p$FechaAprobacion[idx] <- as.character(Sys.time())
      valores$proyectos <- df_p
      guardar_tabla("proyectos", valores$proyectos)
      registrar_bitacora("aprobar", paste(codigo_anterior, "->", codigo_nuevo, "puntaje", proyecto$PuntajeFinal))

      # Cambiar el código provisional por el definitivo en todas las tablas relacionadas
      patron <- paste0(escapar_regex(codigo_anterior), "(?![0-9])")
      tablas <- c(cronograma = "cronograma.rds", riesgos = "riesgos.rds", gastos = "gastos.rds",
                  seguimiento = "seguimiento.rds", medios_verificacion = "medios_verificacion.rds",
                  indicadores = "indicadores.rds", outputs_proyecto = "outputs_proyecto.rds",
                  ppto_interno = "ppto_interno.rds")
      for (t in names(tablas)) {
        df <- valores[[t]]
        if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) next
        cols <- intersect(names(df), c("Proyecto", "DescripcionProyecto", "CodigoProyecto"))
        if (length(cols) == 0) next
        for (cc in cols) {
          x <- as.character(df[[cc]])
          df[[cc]] <- ifelse(is.na(x), x, gsub(patron, codigo_nuevo, x, perl = TRUE))
        }
        valores[[t]] <- df
        guardar_tabla(t, df)
      }

      # Carpeta de documentos de la postulación
      d_ant <- file.path("documentos_postulacion", gsub("[^A-Za-z0-9_-]", "_", codigo_anterior))
      d_new <- file.path("documentos_postulacion", codigo_nuevo)
      if (dir.exists(d_ant) && !dir.exists(d_new)) file.rename(d_ant, d_new)

      removeModal()
      showModal(modalDialog(
        title = "Éxito",
        paste("Proyecto aprobado con código", codigo_nuevo,
              ". Las referencias existentes fueron actualizadas."),
        easyClose = TRUE
      ))
    })
    
    # ─────────────────────────────────────────────
    # RECHAZAR PROYECTO
    # ─────────────────────────────────────────────
    observeEvent(input$rechazar_proyecto, {
      fila_sel <- input$tabla_proyectos_rows_selected
      if (length(fila_sel) == 0) {
        showModal(modalDialog(title = "Seleccionar",
                              "Seleccione un proyecto.", easyClose = TRUE))
        return()
      }
      
      proyecto <- obtener_proyecto_filtrado(fila_sel)
      if (is.null(proyecto)) return()
      
      if (!es_direccion) return()
      if (proyecto$Estado == "Rechazado") {
        showModal(modalDialog(title = "Información",
                              "El proyecto ya está rechazado.",
                              easyClose = TRUE))
        return()
      }
      
      showModal(modalDialog(
        title = "Confirmar rechazo",
        tags$div(
          tags$h4("¿Rechazar el siguiente proyecto?"),
          tags$hr(),
          tags$p(strong("Título:"), proyecto$Titulo),
          tags$p(strong("Puntaje final:"), proyecto$PuntajeFinal %||% "sin registrar")
        ),
        footer = tagList(
          actionButton(ns("confirmar_rechazar"), "Sí, rechazar",
                       class = "btn-danger"),
          modalButton("Cancelar")
        )
      ))
    })
    
    observeEvent(input$confirmar_rechazar, {
      fila_sel <- input$tabla_proyectos_rows_selected
      if (length(fila_sel) == 0) { removeModal(); return() }
      
      proyecto <- obtener_proyecto_filtrado(fila_sel)
      if (is.null(proyecto)) { removeModal(); return() }
      
      idx <- which(trimws(as.character(valores$proyectos$Codigo)) ==
                     trimws(as.character(proyecto$Codigo)))
      
      if (length(idx) == 0 || !es_direccion) { removeModal(); return() }
      
      valores$proyectos[idx, "Estado"] <- "Rechazado"
      guardar_tabla("proyectos", valores$proyectos)
      registrar_bitacora("rechazar", proyecto$Codigo)
      
      removeModal()
      showModal(modalDialog(title = "Éxito",
                            "Proyecto rechazado",
                            easyClose = TRUE))
    })
    
    # ─────────────────────────────────────────────
    # EDITAR PROYECTO
    # ─────────────────────────────────────────────
    observeEvent(input$editar_proyecto_btn, {
      fila_sel <- input$tabla_proyectos_rows_selected
      if (length(fila_sel) == 0) {
        showModal(modalDialog(title = "Seleccionar",
                              "Seleccione un proyecto.", easyClose = TRUE))
        return()
      }
      
      proyecto <- obtener_proyecto_filtrado(fila_sel)
      if (is.null(proyecto)) return()
      
      # El módulo de Registro carga el proyecto al recibir esta solicitud
      valores$solicitud_cargar <- as.character(proyecto$Codigo)
      updateTabItems(session$rootScope(), "sidebarMenu", "registro")

      showNotification(
        paste("Editando:", proyecto$Codigo,
              "— realice los cambios y presione 'Guardar Proyecto'."),
        type = "warning", duration = 6
      )
    })
    
    # ─────────────────────────────────────────────
    # ELIMINAR PROYECTO
    # ─────────────────────────────────────────────
    observeEvent(input$eliminar_proyecto_btn, {
      fila_sel <- input$tabla_proyectos_rows_selected
      if (length(fila_sel) == 0) {
        showModal(modalDialog(title = "Seleccionar",
                              "Seleccione un proyecto.", easyClose = TRUE))
        return()
      }
      
      proyecto <- obtener_proyecto_filtrado(fila_sel)
      if (is.null(proyecto)) return()
      
      codigo <- as.character(proyecto$Codigo)
      titulo <- as.character(proyecto$Titulo)
      if (!puede("eliminar") && !identical(as.character(proyecto$Estado), "Pendiente")) {
        showModal(modalDialog(title = "No permitido",
                              "Solo puede eliminar sus proyectos pendientes. Para los aprobados o rechazados, escriba a la Dirección de Investigación.",
                              easyClose = TRUE))
        return()
      }
      
      # Conteo de datos vinculados
      n_crono <- 0; n_gastos <- 0; n_riesgos <- 0
      n_seg <- 0; n_medios <- 0
      
      if (nrow(valores$cronograma) > 0 &&
          "DescripcionProyecto" %in% names(valores$cronograma)) {
        codigos_crono <- sapply(valores$cronograma$DescripcionProyecto,
                                function(x) {
                                  if (is.na(x) || x == "") return("")
                                  if (grepl(" - ", x, fixed = TRUE))
                                    return(trimws(strsplit(x, " - ", fixed = TRUE)[[1]][1]))
                                  return(trimws(x))
                                })
        n_crono <- if (codigo != "" && !is.na(codigo)) {
          sum(codigos_crono == codigo, na.rm = TRUE)
        } else {
          sum(grepl(titulo, valores$cronograma$DescripcionProyecto,
                    fixed = TRUE), na.rm = TRUE)
        }
      }
      
      if (nrow(valores$gastos) > 0 && "Proyecto" %in% names(valores$gastos)) {
        n_gastos <- if (codigo != "" && !is.na(codigo)) {
          sum(valores$gastos$Proyecto == codigo, na.rm = TRUE)
        } else {
          sum(valores$gastos$Proyecto == titulo, na.rm = TRUE)
        }
      }
      
      if (nrow(valores$riesgos) > 0 && "Proyecto" %in% names(valores$riesgos)) {
        codigos_r <- sapply(valores$riesgos$Proyecto, function(x) {
          if (is.na(x) || x == "") return("")
          if (grepl(" - ", x, fixed = TRUE))
            return(trimws(strsplit(x, " - ", fixed = TRUE)[[1]][1]))
          return(trimws(x))
        })
        n_riesgos <- if (codigo != "" && !is.na(codigo)) {
          sum(codigos_r == codigo, na.rm = TRUE)
        } else {
          sum(grepl(titulo, valores$riesgos$Proyecto, fixed = TRUE), na.rm = TRUE)
        }
      }
      
      if (nrow(valores$seguimiento) > 0 &&
          "Proyecto" %in% names(valores$seguimiento)) {
        n_seg <- if (codigo != "" && !is.na(codigo)) {
          sum(valores$seguimiento$Proyecto == codigo, na.rm = TRUE)
        } else {
          sum(valores$seguimiento$Proyecto == titulo, na.rm = TRUE)
        }
      }
      
      if (nrow(valores$medios_verificacion) > 0 &&
          "Proyecto" %in% names(valores$medios_verificacion)) {
        n_medios <- if (codigo != "" && !is.na(codigo)) {
          sum(valores$medios_verificacion$Proyecto == codigo, na.rm = TRUE)
        } else {
          sum(valores$medios_verificacion$Proyecto == titulo, na.rm = TRUE)
        }
      }
      
      showModal(modalDialog(
        title = "⚠ Confirmar eliminación",
        tags$div(
          tags$h4("¿Eliminar el siguiente proyecto?"),
          tags$hr(),
          tags$p(strong("Código:"),
                 if (codigo == "" || is.na(codigo)) "(pendiente)" else codigo),
          tags$p(strong("Título:"), titulo),
          tags$hr(),
          tags$h5(style = "color: #dc3545;",
                  "Se eliminarán TODOS los datos vinculados:"),
          tags$ul(
            tags$li(paste0("Cronograma: ", n_crono, " actividad(es)")),
            tags$li(paste0("Gastos registrados: ", n_gastos, " registro(s)")),
            tags$li(paste0("Riesgos: ", n_riesgos, " registro(s)")),
            tags$li(paste0("Seguimiento: ", n_seg, " registro(s)")),
            tags$li(paste0("Medios de verificación: ", n_medios, " archivo(s)"))
          ),
          tags$p(style = "color: #dc3545; font-weight: bold;",
                 "⚠ ¡Esta acción es IRREVERSIBLE!")
        ),
        size = "m",
        footer = tagList(
          actionButton(ns("confirmar_eliminar_proyecto"), "Sí, eliminar todo",
                       class = "btn-danger"),
          modalButton("Cancelar")
        )
      ))
    })
    
    observeEvent(input$confirmar_eliminar_proyecto, {
      fila_sel <- input$tabla_proyectos_rows_selected
      if (length(fila_sel) == 0) { removeModal(); return() }
      
      proyecto <- obtener_proyecto_filtrado(fila_sel)
      if (is.null(proyecto)) { removeModal(); return() }
      if (!puede("eliminar") && !identical(as.character(proyecto$Estado), "Pendiente")) { removeModal(); return() }
      
      codigo <- as.character(proyecto$Codigo)
      titulo <- as.character(proyecto$Titulo)
      
      # 1. Eliminar proyecto
      idx_proy <- which(trimws(as.character(valores$proyectos$Codigo)) ==
                          trimws(codigo))
      if (length(idx_proy) > 0) {
        valores$proyectos <- valores$proyectos[-idx_proy, , drop = FALSE]
      }
      
      # 2. Cronograma
      if (nrow(valores$cronograma) > 0 &&
          "DescripcionProyecto" %in% names(valores$cronograma)) {
        codigos_crono <- sapply(valores$cronograma$DescripcionProyecto,
                                function(x) {
                                  if (is.na(x) || x == "") return("")
                                  if (grepl(" - ", x, fixed = TRUE))
                                    return(trimws(strsplit(x, " - ", fixed = TRUE)[[1]][1]))
                                  return(trimws(x))
                                })
        if (codigo != "" && !is.na(codigo)) {
          valores$cronograma <- valores$cronograma[
            codigos_crono != codigo, , drop = FALSE]
        } else {
          valores$cronograma <- valores$cronograma[
            !grepl(titulo, valores$cronograma$DescripcionProyecto,
                   fixed = TRUE), , drop = FALSE]
        }
      }
      
      # 3. Gastos
      if (nrow(valores$gastos) > 0 && "Proyecto" %in% names(valores$gastos)) {
        if (codigo != "" && !is.na(codigo)) {
          valores$gastos <- valores$gastos[valores$gastos$Proyecto != codigo, ,
                                           drop = FALSE]
        } else {
          valores$gastos <- valores$gastos[valores$gastos$Proyecto != titulo, ,
                                           drop = FALSE]
        }
      }
      
      # 4. Riesgos
      if (nrow(valores$riesgos) > 0 && "Proyecto" %in% names(valores$riesgos)) {
        if (codigo != "" && !is.na(codigo)) {
          codigos_r <- sapply(valores$riesgos$Proyecto, function(x) {
            if (is.na(x) || x == "") return("")
            if (grepl(" - ", x, fixed = TRUE))
              return(trimws(strsplit(x, " - ", fixed = TRUE)[[1]][1]))
            return(trimws(x))
          })
          valores$riesgos <- valores$riesgos[codigos_r != codigo, , drop = FALSE]
        } else {
          valores$riesgos <- valores$riesgos[
            !grepl(titulo, valores$riesgos$Proyecto, fixed = TRUE), ,
            drop = FALSE]
        }
      }
      
      # 5. Seguimiento
      if (nrow(valores$seguimiento) > 0 &&
          "Proyecto" %in% names(valores$seguimiento)) {
        if (codigo != "" && !is.na(codigo)) {
          valores$seguimiento <- valores$seguimiento[
            valores$seguimiento$Proyecto != codigo, , drop = FALSE]
        } else {
          valores$seguimiento <- valores$seguimiento[
            valores$seguimiento$Proyecto != titulo, , drop = FALSE]
        }
      }
      
      # 6. Medios de verificación (con archivos)
      if (nrow(valores$medios_verificacion) > 0 &&
          "Proyecto" %in% names(valores$medios_verificacion)) {
        if (codigo != "" && !is.na(codigo)) {
          medios_borrar <- valores$medios_verificacion$Proyecto == codigo
        } else {
          medios_borrar <- valores$medios_verificacion$Proyecto == titulo
        }
        medios_borrar[is.na(medios_borrar)] <- FALSE
        
        if (any(medios_borrar)) {
          for (i in which(medios_borrar)) {
            ruta <- valores$medios_verificacion$ArchivoRuta[i]
            if (!is.null(ruta) && !is.na(ruta) && ruta != "" &&
                file.exists(ruta)) {
              tryCatch(file.remove(ruta), error = function(e) NULL)
            }
          }
          valores$medios_verificacion <- valores$medios_verificacion[
            !medios_borrar, , drop = FALSE]
        }
      }
      
      # 7. Indicadores
      if (nrow(valores$indicadores) > 0 &&
          "Proyecto" %in% names(valores$indicadores)) {
        if (codigo != "" && !is.na(codigo)) {
          valores$indicadores <- valores$indicadores[
            valores$indicadores$Proyecto != codigo, , drop = FALSE]
        } else {
          valores$indicadores <- valores$indicadores[
            valores$indicadores$Proyecto != titulo, , drop = FALSE]
        }
      }
      
      # 8. Persistir
      for (t in c("proyectos", "cronograma", "gastos", "riesgos", "seguimiento",
                  "medios_verificacion", "indicadores")) guardar_tabla(t, valores[[t]])
      registrar_bitacora("eliminar", paste(codigo, titulo))
      
      removeModal()
      showModal(modalDialog(
        title = "Proyecto eliminado",
        tags$div(
          icon("check-circle", style = "color: #28a745; font-size: 40px;"),
          tags$h4("El proyecto y TODOS sus datos vinculados han sido eliminados:"),
          tags$ul(
            tags$li("Cronograma"),
            tags$li("Gastos registrados"),
            tags$li("Riesgos"),
            tags$li("Seguimiento"),
            tags$li("Medios de verificación (incluye archivos del disco)")
          )
        ),
        easyClose = TRUE
      ))
    })
    
    # ─────────────────────────────────────────────
    # VER DETALLES
    # ─────────────────────────────────────────────
    observeEvent(input$ver_detalles_proyecto, {
      fila_sel <- input$tabla_proyectos_rows_selected
      if (length(fila_sel) == 0) {
        showModal(modalDialog(title = "Seleccionar",
                              "Seleccione un proyecto.", easyClose = TRUE))
        return()
      }
      
      proyecto <- obtener_proyecto_filtrado(fila_sel)
      if (is.null(proyecto)) return()
      
      campos <- c("Codigo", "Titulo", "Convocatoria", "Tipo", "Categoria",
                  "Carreras", "Area", "Director", "Responsable",
                  "FechaInicio", "FechaFin", "DuracionMeses", "Estado",
                  "Eval_Puntaje1", "Eval_Puntaje2", "Eval_Puntaje3", "PuntajeFinal",
                  "Eval_Fecha", "Eval_Observaciones",
                  "AvalEspecial_Requiere", "AvalEspecial_Justificacion", "Usuario",
                  "ObjetivoGeneral", "MetaTotal")
      
      tags_list <- lapply(campos, function(campo) {
        if (campo %in% names(proyecto)) {
          val <- proyecto[[campo]][1]
          if (!is.na(val) && nzchar(as.character(val))) {
            tags$p(tags$strong(paste0(campo, ": ")), as.character(val))
          }
        }
      })
      
      showModal(modalDialog(
        title = paste("Detalles del Proyecto:", proyecto$Codigo),
        size = "l",
        easyClose = TRUE,
        footer = modalButton("Cerrar"),
        tags_div <- tagList(tags_list)
      ))
    })
    
    # ─────────────────────────────────────────────
    # DESCARGAR CSV (ZIP)
    # ─────────────────────────────────────────────
    output$descargar_csv <- downloadHandler(
      filename = function() {
        paste0("reporte_completo_proyectos_", Sys.Date(), ".zip")
      },
      content = function(file) {
        tmp_dir <- tempdir()
        tmp_files <- c()
        
        guardar_csv <- function(df, nombre) {
          ruta <- file.path(tmp_dir, nombre)
          if (nrow(df) > 0) {
            write.csv(df, ruta, row.names = FALSE)
          } else {
            write.csv(data.frame(Mensaje = paste("No hay datos en", nombre)),
                      ruta, row.names = FALSE)
          }
          ruta
        }
        
        tmp_files <- c(tmp_files, guardar_csv(valores$proyectos, "proyectos.csv"))
        tmp_files <- c(tmp_files, guardar_csv(valores$cronograma, "cronograma.csv"))
        tmp_files <- c(tmp_files, guardar_csv(valores$riesgos, "riesgos.csv"))
        tmp_files <- c(tmp_files, guardar_csv(valores$seguimiento, "seguimiento.csv"))
        tmp_files <- c(tmp_files, guardar_csv(valores$medios_verificacion,
                                              "medios_verificacion.csv"))
        
        zip::zipr(file, files = tmp_files, recurse = FALSE)
      }
    )
    
    # ─────────────────────────────────────────────
    # DESCARGAR EXCEL (COMPLETO)
    # ─────────────────────────────────────────────
    output$descargar_excel <- downloadHandler(
      filename = function() {
        paste0("reporte_completo_proyectos_", Sys.Date(), ".xlsx")
      },
      content = function(file) {
        if (!requireNamespace("writexl", quietly = TRUE)) {
          showNotification("El paquete 'writexl' no está instalado.",
                           type = "error")
          return()
        }
        
        lista_hojas <- list()
        
        lista_hojas[["Proyectos"]] <- if (nrow(valores$proyectos) > 0) {
          valores$proyectos
        } else {
          data.frame(Mensaje = "No hay proyectos registrados")
        }
        
        lista_hojas[["Cronograma"]] <- if (nrow(valores$cronograma) > 0) {
          valores$cronograma
        } else {
          data.frame(Mensaje = "No hay actividades en el cronograma")
        }
        
        lista_hojas[["Riesgos"]] <- if (nrow(valores$riesgos) > 0) {
          valores$riesgos
        } else {
          data.frame(Mensaje = "No hay riesgos registrados")
        }
        
        lista_hojas[["Seguimiento"]] <- if (nrow(valores$seguimiento) > 0) {
          valores$seguimiento
        } else {
          data.frame(Mensaje = "No hay seguimiento registrado")
        }
        
        lista_hojas[["MediosVerificacion"]] <- if (nrow(valores$medios_verificacion) > 0) {
          valores$medios_verificacion
        } else {
          data.frame(Mensaje = "No hay medios de verificación")
        }
        
        lista_hojas[["Indicadores"]] <- if (nrow(valores$indicadores) > 0) {
          valores$indicadores
        } else {
          data.frame(Mensaje = "No hay indicadores registrados")
        }
        
        writexl::write_xlsx(lista_hojas, path = file)
      }
    )
    
    # ─────────────────────────────────────────────
    # BOTONES PDF (UI)
    # ─────────────────────────────────────────────
    output$boton_generar_pdf <- renderUI({
      actionButton(ns("generar_pdf_btn"), "Generar Reporte PDF",
                   class = "btn-primary btn-margin", icon = icon("file-pdf"))
    })
    
    output$boton_descargar_pdf <- renderUI({
      req(ruta_pdf_generado())
      downloadButton(ns("descargar_pdf_final"), "Descargar PDF",
                     class = "btn-success btn-margin")
    })
    
    # ─────────────────────────────────────────────
    # GENERAR PDF
    # ─────────────────────────────────────────────
    observeEvent(input$generar_pdf_btn, {
      proyecto_sel <- input$proyecto_pdf
      if (is.null(proyecto_sel) || proyecto_sel == "" ||
          proyecto_sel %in% c("No hay proyectos", "No hay proyectos aprobados")) {
        showNotification("Seleccione un proyecto válido.", type = "error")
        return()
      }
      
      codigo_proyecto <- extraer_codigo(proyecto_sel)
      if (length(codigo_proyecto) == 0 || codigo_proyecto == "") {
        showNotification("No se pudo extraer el código del proyecto.",
                         type = "error")
        return()
      }
      
      proyecto <- valores$proyectos[
        valores$proyectos$Codigo == codigo_proyecto, , drop = FALSE]
      if (nrow(proyecto) == 0) {
        showNotification("Proyecto no encontrado.", type = "error")
        return()
      }
      proyecto <- proyecto[1, , drop = FALSE]
      
      titulo_proyecto <- trimws(as.character(proyecto$Titulo[1]))
      codigo_proyecto <- trimws(as.character(proyecto$Codigo[1]))
      
      # Filtrar datos relacionados
      crono <- if (!is.null(valores$cronograma) &&
                   nrow(valores$cronograma) > 0 &&
                   "DescripcionProyecto" %in% names(valores$cronograma)) {
        valores$cronograma %>%
          filter(
            !is.na(DescripcionProyecto),
            (nzchar(codigo_proyecto) &
               grepl(codigo_proyecto, DescripcionProyecto, fixed = TRUE)) |
              (nzchar(titulo_proyecto) &
                 grepl(titulo_proyecto, DescripcionProyecto, fixed = TRUE))
          )
      } else {
        data.frame()
      }
      
      riesgos <- if (!is.null(valores$riesgos) &&
                     nrow(valores$riesgos) > 0 &&
                     "Proyecto" %in% names(valores$riesgos)) {
        valores$riesgos %>%
          filter(
            !is.na(Proyecto),
            sapply(Proyecto, function(p) {
              pg <- trimws(as.character(p))
              pc <- trimws(as.character(extraer_codigo(pg)[1]))
              pt <- trimws(extraer_titulo(pg))
              (nzchar(codigo_proyecto) && pc == codigo_proyecto) ||
                (nzchar(titulo_proyecto) &&
                   (pg == titulo_proyecto || pt == titulo_proyecto))
            })
          )
      } else {
        data.frame()
      }
      
      seguimiento <- if (!is.null(valores$seguimiento) &&
                         nrow(valores$seguimiento) > 0 &&
                         "Proyecto" %in% names(valores$seguimiento)) {
        valores$seguimiento %>%
          filter(
            !is.na(Proyecto),
            sapply(Proyecto, function(p) {
              pg <- trimws(as.character(p))
              (nzchar(codigo_proyecto) && pg == codigo_proyecto) ||
                (nzchar(titulo_proyecto) && pg == titulo_proyecto)
            })
          )
      } else {
        data.frame()
      }
      
      spinner_mostrar("Generando reporte PDF... Esto puede tardar unos segundos.")
      
      temp_dir <- tempfile("reporte_pdf_")
      dir.create(temp_dir)
      temp_rmd <- file.path(temp_dir, "reporte.Rmd")
      
      # Plantilla editable del reporte (todas las secciones del formulario)
      file.copy("plantillas/reporte_proyecto.Rmd", temp_rmd, overwrite = TRUE)
      
      html_file <- tryCatch({
        rmarkdown::render(
          input = temp_rmd,
          output_format = "html_document",
          params = list(
            proyecto = proyecto,
            crono = crono,
            riesgos = riesgos,
            seguimiento = seguimiento
          ),
          envir = new.env(),
          quiet = TRUE
        )
      }, error = function(e) {
        spinner_quitar()
        showNotification(paste("Error al renderizar HTML:", e$message),
                         type = "error", duration = 15)
        return(NULL)
      })
      
      if (is.null(html_file) || !file.exists(html_file)) return()
      
      resultado_pdf <- tryCatch({
        html_a_pdf(html_file, file.path(temp_dir, paste0("reporte_", codigo_proyecto, ".pdf")))
      }, error = function(e) {
        # Sin navegador: se entrega el reporte en HTML (se puede imprimir a PDF)
        showNotification(
          paste("No se pudo generar el PDF (", e$message, "). Se generó el reporte en HTML."),
          type = "warning", duration = 15
        )
        html_file
      })
      
      if (!is.null(resultado_pdf) && file.exists(resultado_pdf)) {
        if (!is.null(ruta_pdf_generado)) {
          ruta_pdf_generado(resultado_pdf)
        }
        spinner_quitar()
        showNotification(
          "Reporte generado. Ya puede descargarlo.",
          type = "message", duration = 5
        )
      }
    })
    
    output$descargar_pdf_final <- downloadHandler(
      filename = function() {
        ext <- tools::file_ext(ruta_pdf_generado() %||% "x.pdf")
        paste0("reporte_", extraer_codigo(input$proyecto_pdf), "_",
               Sys.Date(), ".", ext)
      },
      content = function(file) {
        req(ruta_pdf_generado())
        file.copy(ruta_pdf_generado(), file)
      }
    )
    
    # ─────────────────────────────────────────────
    # REGISTRAR EVALUACIÓN POR PARES (solo Dirección)
    # ─────────────────────────────────────────────
    observeEvent(input$registrar_evaluacion_btn, {
      req(es_direccion)
      fila_sel <- input$tabla_proyectos_rows_selected
      if (length(fila_sel) == 0) {
        showModal(modalDialog(title = "Seleccionar", "Seleccione un proyecto.", easyClose = TRUE)); return()
      }
      p <- obtener_proyecto_filtrado(fila_sel)
      if (is.null(p)) return()
      g <- function(col) if (col %in% names(p)) num_o_na(p[[col]]) else NA
      showModal(modalDialog(
        title = paste("Resultado de la evaluación por pares:", p$Codigo),
        size = "m",
        tags$p(tags$strong(p$Titulo)),
        tags$p(class = "text-muted",
               sprintf("La revisión por pares ciegos se hace fuera de la herramienta (CEDIA). Registre aquí los puntajes sobre %s. Si la diferencia entre los dos evaluadores es de %s puntos o más, se requiere un tercer evaluador. Umbral de aprobación: %s.",
                       puntaje_maximo(), diferencia_tercer(), umbral_aprobacion())),
        fluidRow(
          column(4, numericInput(ns("eval_p1"), "Evaluador 1:", value = g("Eval_Puntaje1"), min = 0, max = puntaje_maximo(), step = 0.5)),
          column(4, numericInput(ns("eval_p2"), "Evaluador 2:", value = g("Eval_Puntaje2"), min = 0, max = puntaje_maximo(), step = 0.5)),
          column(4, numericInput(ns("eval_p3"), "Evaluador 3 (si aplica):", value = g("Eval_Puntaje3"), min = 0, max = puntaje_maximo(), step = 0.5))
        ),
        uiOutput(ns("eval_resumen")),
        dateInput(ns("eval_fecha"), "Fecha del resultado:", value = Sys.Date(), format = "dd/mm/yyyy", language = "es"),
        textAreaInput(ns("eval_obs"), "Observaciones (opcional):",
                      value = if ("Eval_Observaciones" %in% names(p)) (p$Eval_Observaciones %||% "") else "",
                      rows = 3, width = "100%"),
        footer = tagList(actionButton(ns("guardar_evaluacion"), "Guardar resultado", class = "btn-primary"),
                         modalButton("Cancelar"))
      ))
    })

    output$eval_resumen <- renderUI({
      pf <- puntaje_final(input$eval_p1, input$eval_p2, input$eval_p3)
      err <- validar_evaluacion(input$eval_p1, input$eval_p2, input$eval_p3)
      tagList(
        if (requiere_tercero(input$eval_p1, input$eval_p2))
          tags$div(class = "alert alert-warning", icon("exclamation-triangle"),
                   " La diferencia entre evaluadores es de ", diferencia_tercer(), " puntos o más: se requiere un tercer evaluador."),
        tags$div(class = if (!is.na(pf) && pf >= umbral_aprobacion()) "alert alert-success" else "alert alert-info",
                 tags$strong("Puntaje final: "), if (is.na(pf)) "—" else pf,
                 if (!is.na(pf)) paste0(" · ", if (pf >= umbral_aprobacion()) "Supera" else "No alcanza",
                                        " el umbral de ", umbral_aprobacion())),
        if (length(err)) tags$ul(style = "color:#dc3545;", lapply(err, tags$li))
      )
    })

    observeEvent(input$guardar_evaluacion, {
      req(es_direccion)
      err <- validar_evaluacion(input$eval_p1, input$eval_p2, input$eval_p3)
      if (length(err)) { showNotification(paste(err, collapse = " "), type = "error", duration = 8); return() }
      p <- obtener_proyecto_filtrado(input$tabla_proyectos_rows_selected)
      if (is.null(p)) { removeModal(); return() }
      df <- valores$proyectos
      i <- which(trimws(as.character(df$Codigo)) == trimws(as.character(p$Codigo)))
      if (length(i) != 1) { removeModal(); return() }
      cols <- c("Eval_Puntaje1", "Eval_Puntaje2", "Eval_Puntaje3", "PuntajeFinal",
                "Eval_Fecha", "Eval_Observaciones", "Eval_RegistradoPor")
      for (col in setdiff(cols, names(df))) df[[col]] <- NA
      df$Eval_Puntaje1[i] <- num_o_na(input$eval_p1)
      df$Eval_Puntaje2[i] <- num_o_na(input$eval_p2)
      df$Eval_Puntaje3[i] <- num_o_na(input$eval_p3)
      df$PuntajeFinal[i]  <- puntaje_final(input$eval_p1, input$eval_p2, input$eval_p3)
      df$Eval_Fecha[i]    <- as.character(input$eval_fecha)
      df$Eval_Observaciones[i] <- input$eval_obs %||% ""
      df$Eval_RegistradoPor[i] <- usuario$Usuario
      valores$proyectos <- df
      guardar_tabla("proyectos", df)
      registrar_bitacora("evaluacion", paste(p$Codigo, "puntaje", df$PuntajeFinal[i]))
      removeModal()
      showModal(modalDialog(title = "Resultado registrado",
        sprintf("Puntaje final de %s: %s. %s", p$Codigo, df$PuntajeFinal[i],
                if (df$PuntajeFinal[i] >= umbral_aprobacion()) "Puede aprobarse con el botón Aprobar."
                else "No alcanza el umbral: no puede aprobarse."),
        easyClose = TRUE))
    })

    # ─────────────────────────────────────────────
    # ASIGNAR POSTULANTE (dueño del proyecto) — solo Dirección
    # ─────────────────────────────────────────────
    observeEvent(input$asignar_usuario_btn, {
      req(es_direccion)
      p <- obtener_proyecto_filtrado(input$tabla_proyectos_rows_selected %||% 0)
      if (is.null(p) || length(input$tabla_proyectos_rows_selected) == 0) {
        showModal(modalDialog(title = "Seleccionar", "Seleccione un proyecto.", easyClose = TRUE)); return()
      }
      u <- leer_usuarios()
      u <- u[u$Rol == "postulante" & isTRUE_v(as.logical(u$Activo)), , drop = FALSE]
      showModal(modalDialog(title = paste("Asignar postulante a", p$Codigo),
        tags$p("El postulante asignado puede ver y editar este proyecto y registrar su monitoreo."),
        selectInput(ns("usuario_asignado"), "Usuario:", width = "100%",
                    choices = c("Seleccione..." = "", setNames(u$Usuario, paste0(u$Nombre, " (", u$Usuario, ")"))),
                    selected = if ("Usuario" %in% names(p)) p$Usuario %||% "" else ""),
        footer = tagList(actionButton(ns("confirmar_asignar"), "Asignar", class = "btn-primary"),
                         modalButton("Cancelar"))))
    })
    observeEvent(input$confirmar_asignar, {
      req(es_direccion, nzchar(input$usuario_asignado %||% ""))
      p <- obtener_proyecto_filtrado(input$tabla_proyectos_rows_selected)
      if (is.null(p)) { removeModal(); return() }
      df <- valores$proyectos
      if (!"Usuario" %in% names(df)) df$Usuario <- NA
      i <- which(trimws(as.character(df$Codigo)) == trimws(as.character(p$Codigo)))
      df$Usuario[i] <- input$usuario_asignado
      valores$proyectos <- df
      guardar_tabla("proyectos", df)
      registrar_bitacora("asignar_usuario", paste(p$Codigo, "->", input$usuario_asignado))
      removeModal()
      showNotification(paste("Proyecto", p$Codigo, "asignado a", input$usuario_asignado), type = "message")
    })

    # ─────────────────────────────────────────────
    # PERFIL EN WORD (con espacios para firmas)
    # ─────────────────────────────────────────────
    output$descargar_perfil_word <- downloadHandler(
      filename = function() paste0("perfil_", extraer_codigo(input$proyecto_pdf %||% "")[1] %||% "proyecto", "_", Sys.Date(), ".docx"),
      content = function(file) {
        cod <- trimws(extraer_codigo(input$proyecto_pdf %||% "")[1] %||% "")
        proyecto <- valores$proyectos[trimws(as.character(valores$proyectos$Codigo)) == cod, , drop = FALSE]
        if (nrow(proyecto) == 0) stop("Seleccione un proyecto.")
        crono <- valores$cronograma
        if (!is.null(crono) && nrow(crono) > 0 && "DescripcionProyecto" %in% names(crono))
          crono <- crono[claves_proyecto("cronograma", crono) == cod, , drop = FALSE] else crono <- data.frame()
        riesgos <- valores$riesgos
        if (!is.null(riesgos) && nrow(riesgos) > 0 && "Proyecto" %in% names(riesgos))
          riesgos <- riesgos[claves_proyecto("riesgos", riesgos) == cod, , drop = FALSE] else riesgos <- data.frame()
        tmp <- tempfile("perfil_"); dir.create(tmp)
        rmd <- file.path(tmp, "perfil.Rmd")
        file.copy("plantillas/reporte_proyecto.Rmd", rmd, overwrite = TRUE)
        salida <- rmarkdown::render(rmd, output_format = rmarkdown::word_document(toc = TRUE),
                                    params = list(proyecto = proyecto[1, , drop = FALSE], crono = crono,
                                                  riesgos = riesgos, seguimiento = data.frame()),
                                    envir = new.env(), quiet = TRUE)
        file.copy(salida, file, overwrite = TRUE)
        registrar_bitacora("perfil_word", cod)
      }
    )

    # ─────────────────────────────────────────────
    # HELPERS
    # ─────────────────────────────────────────────
    obtener_proyecto_filtrado <- function(fila_sel) {
      datos <- valores$proyectos
      
      if (!is.null(input$buscar_proyectos) && input$buscar_proyectos != "") {
        datos <- datos %>%
          filter(grepl(escapar_regex(input$buscar_proyectos), Codigo, ignore.case = TRUE) |
                   grepl(escapar_regex(input$buscar_proyectos), Titulo, ignore.case = TRUE) |
                   grepl(escapar_regex(input$buscar_proyectos), Responsable, ignore.case = TRUE) |
                   grepl(escapar_regex(input$buscar_proyectos), Director, ignore.case = TRUE))
      }
      if (!is.null(input$filtro_area) && input$filtro_area != "Todas") {
        datos <- datos %>% filter(Area == input$filtro_area)
      }
      if (!is.null(input$filtro_estado) && input$filtro_estado != "Todos") {
        datos <- datos %>% filter(Estado == input$filtro_estado)
      }
      
      datos <- ordenar_por_puntaje(datos)
      if (fila_sel > nrow(datos)) return(NULL)
      datos[fila_sel, , drop = FALSE]
    }
    ordenar_por_puntaje <- function(datos) {
      if (nrow(datos) == 0) return(datos)
      pf <- if ("PuntajeFinal" %in% names(datos)) suppressWarnings(as.numeric(datos$PuntajeFinal)) else rep(NA_real_, nrow(datos))
      datos[order(-pf, na.last = TRUE), , drop = FALSE]
    }
    
    # ─────────────────────────────────────────────
    # REFRESCAR LISTA
    # ─────────────────────────────────────────────
    observeEvent(input$refrescar_proyectos, {
      showNotification("Lista de proyectos actualizada.", type = "message")
    })
    
    return(list(
      obtener_proyecto_filtrado = obtener_proyecto_filtrado
    ))
  })
}