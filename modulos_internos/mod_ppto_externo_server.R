# ============================================================
# MÓDULO: Detalle Presupuesto Externo (Server) — sub-pestaña 4.2
# ============================================================
mod_ppto_externo_server <- function(id, valores) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # ─────────────────────────────────────────────
    # ESTADO LOCAL: IDs de instituciones
    # ─────────────────────────────────────────────
    inst_ids     <- reactiveVal(c())
    inst_counter <- reactiveVal(0)
    
    # ─────────────────────────────────────────────
    # AGREGAR INSTITUCIÓN
    # ─────────────────────────────────────────────
    observeEvent(input$agregar_institucion, {
      inst_counter(inst_counter() + 1)
      id_inst <- paste0("inst_", inst_counter())
      inst_ids(c(inst_ids(), id_inst))
      
      insertUI(
        selector = paste0("#", ns("instituciones_container")),
        where = "beforeEnd",
        ui = div(
          id = ns(id_inst),
          style = "border: 1px solid #ddd; padding: 10px; margin-bottom: 10px; border-radius: 5px; background-color: #fefefe;",
          
          # ---- Fila 1: Tipo + Nombre ----
          fluidRow(
            column(4, selectInput(
              ns(paste0(id_inst, "_tipo")), "Tipo:",
              choices = c("Universidades", "Instituciones Municipales",
                          "Instituciones Gubernamentales",
                          "Organizaciones No Gubernamentales",
                          "Empresas u organizaciones del sector productivo", "Otros"),
              selected = "Universidades"
            )),
            column(8, textInput(
              ns(paste0(id_inst, "_nombre")),
              "Nombre Institución:",
              placeholder = "Ingrese el nombre de la institución"
            ))
          ),
          
          # ---- Fila 2: Aporte Efectivo ----
          tags$div(
            style = "background-color: #eaf4ff; padding: 8px; border-radius: 5px; margin-bottom: 8px;",
            tags$strong(icon("money-bill-wave"), " Aporte Efectivo"),
            fluidRow(
              column(3, numericInput(
                ns(paste0(id_inst, "_aporte_efectivo")),
                "Aporte Efectivo ($):",
                value = 0, min = 0, step = 0.01
              )),
              column(4, selectInput(
                ns(paste0(id_inst, "_desc_efectivo")),
                "Descripción de Aportes en Efectivo:",
                choices = c("Seleccione..." = "", TIPOS_APORTE),
                selected = "",
                width = "100%"
              )),
              column(5, textInput(
                ns(paste0(id_inst, "_actividad_efectivo")),
                "Actividad del Aporte en Efectivo:",
                placeholder = "Ej: 1 publicación, 1 taller, 1 capacitación"
              ))
            )
          ),
          
          # ---- Fila 3: Aporte Valorado ----
          tags$div(
            style = "background-color: #fef4e6; padding: 8px; border-radius: 5px; margin-bottom: 8px;",
            tags$strong(icon("boxes"), " Aporte Valorado"),
            fluidRow(
              column(3, numericInput(
                ns(paste0(id_inst, "_aporte_valorado")),
                "Aporte Valorado ($):",
                value = 0, min = 0, step = 0.01
              )),
              column(4, selectInput(
                ns(paste0(id_inst, "_desc_valorado")),
                "Descripción de Aportes Valorados:",
                choices = c("Seleccione..." = "", TIPOS_APORTE),
                selected = "",
                width = "100%"
              )),
              column(5, textInput(
                ns(paste0(id_inst, "_actividad_valorado")),
                "Actividad del Aporte Valorado:",
                placeholder = "Ej: 1 investigador (90 horas)"
              ))
            )
          ),
          
          # ---- Fila 4: Eliminar ----
          fluidRow(
            column(12, align = "right",
                   actionButton(
                     ns(paste0(id_inst, "_eliminar")),
                     "Eliminar Institución",
                     class = "btn-danger btn-sm",
                     icon = icon("times")
                   ))
          )
        )
      )
      
      # Observer de eliminación
      local({
        my_id <- id_inst
        observeEvent(input[[paste0(my_id, "_eliminar")]], {
          removeUI(selector = paste0("#", ns(my_id)))
          inst_ids(setdiff(inst_ids(), my_id))
          showNotification("Institución eliminada", type = "warning")
        })
      })
    })
    
    # ─────────────────────────────────────────────
    # RECOLECTAR INSTITUCIONES (helper)
    # ─────────────────────────────────────────────
    recolectar_instituciones <- function() {
      ids <- inst_ids()
      if (length(ids) == 0) {
        return(data.frame(
          tipo = character(), nombre = character(),
          aporte_efectivo = numeric(), desc_efectivo = character(),
          actividad_efectivo = character(),
          aporte_valorado = numeric(), desc_valorado = character(),
          actividad_valorado = character(),
          stringsAsFactors = FALSE
        ))
      }
      
      instituciones_list <- list()
      for (id_inst in ids) {
        tipo_val <- input[[paste0(id_inst, "_tipo")]]
        if (is.null(tipo_val)) next  # Fila eliminada
        
        instituciones_list[[id_inst]] <- data.frame(
          tipo = tipo_val,
          nombre = input[[paste0(id_inst, "_nombre")]] %||% "",
          aporte_efectivo = as.numeric(input[[paste0(id_inst, "_aporte_efectivo")]] %||% 0),
          desc_efectivo = input[[paste0(id_inst, "_desc_efectivo")]] %||% "",
          actividad_efectivo = input[[paste0(id_inst, "_actividad_efectivo")]] %||% "",
          aporte_valorado = as.numeric(input[[paste0(id_inst, "_aporte_valorado")]] %||% 0),
          desc_valorado = input[[paste0(id_inst, "_desc_valorado")]] %||% "",
          actividad_valorado = input[[paste0(id_inst, "_actividad_valorado")]] %||% "",
          stringsAsFactors = FALSE
        )
      }
      
      if (length(instituciones_list) > 0) {
        df <- do.call(rbind, instituciones_list)
        rownames(df) <- NULL
        return(df)
      }
      
      return(data.frame(
        tipo = character(), nombre = character(),
        aporte_efectivo = numeric(), desc_efectivo = character(),
        actividad_efectivo = character(),
        aporte_valorado = numeric(), desc_valorado = character(),
        actividad_valorado = character(),
        stringsAsFactors = FALSE
      ))
    }
    
    # ─────────────────────────────────────────────
    # LIMPIAR COORDINACIONES
    # ─────────────────────────────────────────────
    observeEvent(input$limpiar_coordinaciones, {
      showModal(modalDialog(
        title = "Confirmar limpieza",
        "¿Eliminar TODAS las instituciones registradas?",
        footer = tagList(
          actionButton(ns("confirmar_limpiar_coordinaciones"), "Sí, limpiar",
                       class = "btn-danger"),
          modalButton("Cancelar")
        )
      ))
    })
    
    observeEvent(input$confirmar_limpiar_coordinaciones, {
      for (id_inst in inst_ids()) {
        removeUI(selector = paste0("#", ns(id_inst)))
      }
      inst_ids(c())
      inst_counter(0)
      removeModal()
      showNotification("Coordinaciones limpiadas", type = "warning")
    })
    
    # ─────────────────────────────────────────────
    # CALCULAR TOTAL APORTES
    # ─────────────────────────────────────────────
    observeEvent(input$calcular_total, {
      ids <- inst_ids()
      
      if (length(ids) == 0) {
        showModal(modalDialog(
          title = "Sin instituciones",
          "No hay instituciones registradas. Agregue al menos una.",
          easyClose = TRUE
        ))
        return()
      }
      
      total_efectivo <- 0
      total_valorado <- 0
      detalle <- data.frame(
        Institución = character(),
        AporteEfectivo = numeric(),
        AporteValorado = numeric(),
        stringsAsFactors = FALSE
      )
      
      for (id_inst in ids) {
        nombre <- input[[paste0(id_inst, "_nombre")]] %||% "(Sin nombre)"
        ae <- as.numeric(input[[paste0(id_inst, "_aporte_efectivo")]] %||% 0)
        av <- as.numeric(input[[paste0(id_inst, "_aporte_valorado")]] %||% 0)
        
        total_efectivo <- total_efectivo + ae
        total_valorado <- total_valorado + av
        
        detalle <- rbind(detalle, data.frame(
          Institución = nombre,
          AporteEfectivo = ae,
          AporteValorado = av,
          stringsAsFactors = FALSE
        ))
      }
      
      total_general <- total_efectivo + total_valorado
      
      showModal(modalDialog(
        title = "Resumen de Aportes",
        size = "m",
        tags$div(
          tags$h4(icon("chart-pie"), " Detalle por Institución"),
          tags$table(
            class = "table table-striped table-bordered",
            style = "width:100%; font-size:13px;",
            tags$thead(
              tags$tr(
                tags$th("Institución"),
                tags$th("Aporte Efectivo ($)"),
                tags$th("Aporte Valorado ($)"),
                tags$th("Subtotal ($)")
              )
            ),
            tags$tbody(
              lapply(seq_len(nrow(detalle)), function(i) {
                subtotal <- detalle$AporteEfectivo[i] + detalle$AporteValorado[i]
                tags$tr(
                  tags$td(detalle$Institución[i]),
                  tags$td(style = "text-align:right;",
                          paste0("$ ", format(round(detalle$AporteEfectivo[i], 2),
                                              big.mark = ",", nsmall = 2))),
                  tags$td(style = "text-align:right;",
                          paste0("$ ", format(round(detalle$AporteValorado[i], 2),
                                              big.mark = ",", nsmall = 2))),
                  tags$td(style = "text-align:right;",
                          paste0("$ ", format(round(subtotal, 2),
                                              big.mark = ",", nsmall = 2)))
                )
              })
            ),
            tags$tfoot(
              tags$tr(
                style = "background-color:#d4edda; font-weight:bold;",
                tags$td("TOTAL"),
                tags$td(style = "text-align:right;",
                        paste0("$ ", format(round(total_efectivo, 2),
                                            big.mark = ",", nsmall = 2))),
                tags$td(style = "text-align:right;",
                        paste0("$ ", format(round(total_valorado, 2),
                                            big.mark = ",", nsmall = 2))),
                tags$td(style = "text-align:right;",
                        paste0("$ ", format(round(total_general, 2),
                                            big.mark = ",", nsmall = 2)))
              )
            )
          )
        ),
        easyClose = TRUE,
        footer = modalButton("Cerrar")
      ))
    })
    
    # ─────────────────────────────────────────────
    # GUARDAR COORDINACIONES
    # ─────────────────────────────────────────────
    observeEvent(input$guardar_coordinaciones, {
      instituciones <- recolectar_instituciones()
      
      if (nrow(instituciones) == 0) {
        showModal(modalDialog(
          title = "Sin datos",
          "No hay instituciones registradas para guardar.",
          easyClose = TRUE
        ))
        return()
      }
      
      instituciones_json <- jsonlite::toJSON(instituciones,
                                             auto_unbox = TRUE,
                                             force = TRUE)
      
      # Persistir en el proyecto activo
      proyecto_sel <- valores$proyecto_global
      
      if (!is.null(proyecto_sel) && nzchar(proyecto_sel) &&
          !proyecto_sel %in% c("No hay proyectos", "No hay proyectos aprobados")) {
        codigo_sel <- trimws(as.character(extraer_codigo(proyecto_sel)[1]))
        idx <- which(trimws(as.character(valores$proyectos$Codigo)) == codigo_sel)
        
        if (length(idx) > 0) {
          if (!"Instituciones" %in% names(valores$proyectos)) {
            valores$proyectos$Instituciones <- "[]"
          }
          valores$proyectos$Instituciones[idx[1]] <- instituciones_json
          guardar_tabla("proyectos", valores$proyectos)
          
          showNotification(
            paste0("Coordinaciones guardadas: ", nrow(instituciones), " institución(es)."),
            type = "message"
          )
        } else {
          showNotification("No se encontró el proyecto en la base.", type = "warning")
        }
      } else {
        showNotification("Seleccione un proyecto activo para guardar.", type = "warning")
      }
    })
    
    # ─────────────────────────────────────────────
    # CARGAR INSTITUCIONES DESDE PROYECTO
    # (para modo edición)
    # ─────────────────────────────────────────────
    observeEvent(valores$proyecto_global, {
      # Limpiar instituciones previas
      for (id_inst in inst_ids()) {
        removeUI(selector = paste0("#", ns(id_inst)))
      }
      inst_ids(c())
      inst_counter(0)
      
      proyecto_sel <- valores$proyecto_global
      if (is.null(proyecto_sel) || !nzchar(proyecto_sel) ||
          proyecto_sel %in% c("No hay proyectos", "No hay proyectos aprobados")) {
        return()
      }
      
      codigo_sel <- trimws(as.character(extraer_codigo(proyecto_sel)[1]))
      idx <- which(trimws(as.character(valores$proyectos$Codigo)) == codigo_sel)
      if (length(idx) == 0) return()
      
      p <- valores$proyectos[idx[1], , drop = FALSE]
      inst_json <- if ("Instituciones" %in% names(p)) p$Instituciones[1] else NA
      
      if (is.na(inst_json) || !nzchar(trimws(inst_json)) ||
          inst_json %in% c("{}", "[]")) {
        return()
      }
      
      df <- tryCatch(
        jsonlite::fromJSON(inst_json, simplifyDataFrame = TRUE),
        error = function(e) NULL
      )
      
      if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) return()
      
      # Columnas de respaldo
      if (!"tipo" %in% names(df))              df$tipo <- "Universidades"
      if (!"nombre" %in% names(df))            df$nombre <- ""
      if (!"aporte_efectivo" %in% names(df))   df$aporte_efectivo <- 0
      if (!"desc_efectivo" %in% names(df))     df$desc_efectivo <- ""
      if (!"actividad_efectivo" %in% names(df)) df$actividad_efectivo <- ""
      if (!"aporte_valorado" %in% names(df))   df$aporte_valorado <- 0
      if (!"desc_valorado" %in% names(df))     df$desc_valorado <- ""
      if (!"actividad_valorado" %in% names(df)) df$actividad_valorado <- ""
      
      for (i in seq_len(nrow(df))) {
        inst_counter(inst_counter() + 1)
        id_inst <- paste0("inst_", inst_counter())
        inst_ids(c(inst_ids(), id_inst))
        
        v_tipo    <- as.character(df$tipo[i])
        if (identical(v_tipo, "Empresas/Otros")) v_tipo <- "Otros"
        v_nombre  <- as.character(df$nombre[i])
        v_aefect  <- as.numeric(df$aporte_efectivo[i])
        v_defect  <- as.character(df$desc_efectivo[i])
        v_avalor  <- as.numeric(df$aporte_valorado[i])
        v_dvalor  <- as.character(df$desc_valorado[i])
        v_act_efe <- as.character(df$actividad_efectivo[i])
        v_act_val <- as.character(df$actividad_valorado[i])
        
        # Normalizar descripciones (rubros renombrados en las bases v6)
        v_defect <- normalizar_rubro(v_defect); v_dvalor <- normalizar_rubro(v_dvalor)
        if (is.na(v_defect) || !(v_defect %in% TIPOS_APORTE)) v_defect <- ""
        if (is.na(v_dvalor) || !(v_dvalor %in% TIPOS_APORTE)) v_dvalor <- ""
        
        insertUI(
          selector = paste0("#", ns("instituciones_container")),
          where = "beforeEnd",
          ui = div(
            id = ns(id_inst),
            style = "border: 1px solid #ddd; padding: 10px; margin-bottom: 10px; border-radius: 5px; background-color: #fefefe;",
            
            fluidRow(
              column(4, selectInput(
                ns(paste0(id_inst, "_tipo")), "Tipo:",
                choices = c("Universidades", "Instituciones Municipales",
                            "Instituciones Gubernamentales",
                            "Organizaciones No Gubernamentales",
                            "Empresas u organizaciones del sector productivo", "Otros"),
                selected = v_tipo
              )),
              column(8, textInput(
                ns(paste0(id_inst, "_nombre")),
                "Nombre Institución:",
                value = v_nombre
              ))
            ),
            
            tags$div(
              style = "background-color: #eaf4ff; padding: 8px; border-radius: 5px; margin-bottom: 8px;",
              tags$strong(icon("money-bill-wave"), " Aporte Efectivo"),
              fluidRow(
                column(3, numericInput(
                  ns(paste0(id_inst, "_aporte_efectivo")),
                  "Aporte Efectivo ($):",
                  value = v_aefect, min = 0, step = 0.01
                )),
                column(4, selectInput(
                  ns(paste0(id_inst, "_desc_efectivo")),
                  "Descripción de Aportes en Efectivo:",
                  choices = c("Seleccione..." = "", TIPOS_APORTE),
                  selected = v_defect
                )),
                column(5, textInput(
                  ns(paste0(id_inst, "_actividad_efectivo")),
                  "Actividad del Aporte en Efectivo:",
                  value = v_act_efe
                ))
              )
            ),
            
            tags$div(
              style = "background-color: #fef4e6; padding: 8px; border-radius: 5px; margin-bottom: 8px;",
              tags$strong(icon("boxes"), " Aporte Valorado"),
              fluidRow(
                column(3, numericInput(
                  ns(paste0(id_inst, "_aporte_valorado")),
                  "Aporte Valorado ($):",
                  value = v_avalor, min = 0, step = 0.01
                )),
                column(4, selectInput(
                  ns(paste0(id_inst, "_desc_valorado")),
                  "Descripción de Aportes Valorados:",
                  choices = c("Seleccione..." = "", TIPOS_APORTE),
                  selected = v_dvalor
                )),
                column(5, textInput(
                  ns(paste0(id_inst, "_actividad_valorado")),
                  "Actividad del Aporte Valorado:",
                  value = v_act_val
                ))
              )
            ),
            
            fluidRow(
              column(12, align = "right",
                     actionButton(
                       ns(paste0(id_inst, "_eliminar")),
                       "Eliminar Institución",
                       class = "btn-danger btn-sm",
                       icon = icon("times")
                     ))
            )
          )
        )
        
        local({
          my_id <- id_inst
          observeEvent(input[[paste0(my_id, "_eliminar")]], {
            removeUI(selector = paste0("#", ns(my_id)))
            inst_ids(setdiff(inst_ids(), my_id))
            showNotification("Institución eliminada", type = "warning")
          })
        })
      }
    }, ignoreInit = FALSE)
    
    # ─────────────────────────────────────────────
    # DEVOLVER AL MÓDULO PADRE
    # ─────────────────────────────────────────────
    return(list(
      entradas = input,
      inst_ids = inst_ids,
      recolectar_instituciones = recolectar_instituciones
    ))
  })
}