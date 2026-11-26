# ============================================================
# MÓDULO: Registro (Server) — contenedor principal
#
# Corrección principal respecto de la versión anterior:
#   Los campos del formulario viven dentro de los submódulos
#   (datos_generales, propuesta, planificacion/objetivos_meta), así que
#   este módulo NO puede leerlos con input$campo. Ahora cada submódulo
#   entrega recolectar(), cargar(p) y limpiar().
#
#   - valores$proyecto_global: etiqueta "CÓDIGO - Título" del proyecto activo
#     (la usan cronograma, gastos, riesgos, indicadores y presupuestos).
#   - valores$proyecto_activo: solo el código.
#   - Cada proyecto nuevo recibe un código provisional PROY-P0001; al
#     aprobarse recibe el definitivo PROY-0001 (ver mod_proyectos_server.R).
# ============================================================

# Une un registro nuevo a la tabla, agregando columnas faltantes en ambos lados
unir_filas <- function(df, nuevo) {
  if (is.null(df) || nrow(df) == 0) return(nuevo)
  for (col in setdiff(names(nuevo), names(df))) df[[col]] <- rep(NA, nrow(df))
  for (col in setdiff(names(df), names(nuevo))) nuevo[[col]] <- NA
  rbind(df, nuevo[, names(df), drop = FALSE])
}

# Reemplaza la fila i de df con los valores de 'nuevo' (agrega columnas nuevas)
reemplazar_fila <- function(df, i, nuevo) {
  for (col in setdiff(names(nuevo), names(df))) df[[col]] <- rep(NA, nrow(df))
  for (col in names(nuevo)) df[[col]][i] <- nuevo[[col]][1]
  df
}

codigo_provisional <- function(codigos) {
  n <- suppressWarnings(as.integer(sub("^PROY-P", "", codigos[grepl("^PROY-P[0-9]+$", codigos)])))
  sprintf("PROY-P%04d", if (length(n) == 0 || all(is.na(n))) 1 else max(n, na.rm = TRUE) + 1)
}

ETIQUETAS_COLUMNAS <- c(
  Titulo = "Título", Problema = "Problema de la carrera o del entorno",
  Prop_Resumen = "Resumen", Prop_PalabrasClave = "Palabras clave",
  Prop_Planteamiento = "Planteamiento del problema", Prop_PreguntaHipotesis = "Pregunta e hipótesis",
  Prop_MarcoTeorico = "Marco teórico y estado del arte", Prop_EstadoTecnica = "Estado de la técnica (propiedad intelectual)", Prop_Factibilidad = "Factibilidad y resultados esperados",
  Prop_ObjetivoGeneral = "Objetivo general", ObjetivoGeneral = "Objetivo general",
  Prop_ObjetivosEspecificos = "Objetivos específicos", Prop_MarcoMetodologico = "Marco metodológico",
  Prop_ImpactoSocial = "Impacto social", Prop_ImpactoCientifico = "Impacto científico",
  Prop_ImpactoAmbiental = "Impacto ambiental", Prop_ImpactoEconomico = "Impacto económico",
  Prop_ImpactoPolitico = "Impacto político", Prop_ImpactoOtro = "Otro impacto",
  Prop_PlanDatos = "Plan de gestión de datos", Prop_ConsideracionesEticas = "Consideraciones éticas",
  Prop_Operacionalizacion = "Operacionalización de variables", Prop_UsoIADetalle = "Uso de inteligencia artificial",
  MetaTotal = "Fin (meta global del proyecto)", DescripcionID = "Actividades I+D", DescripcionIDI = "Actividades I+D+i",
  BeneficiariosDirectos = "Beneficiarios directos", BeneficiariosIndirectos = "Beneficiarios indirectos",
  ColaboresInternos = "Docentes de la UCACUE", ColaboresExternos = "Investigadores externos",
  EstudiantesColaboradores = "Estudiantes", AntecedenteResultados = "Resultados del proyecto previo")
etiqueta_columna <- function(cols) {
  out <- unname(ETIQUETAS_COLUMNAS[cols]); out[is.na(out)] <- cols[is.na(out)]
  ObjEsp <- grepl("^ObjetivoEspecifico", cols); out[ObjEsp] <- "Objetivos específicos"
  unique(out)
}

etiqueta_proyecto <- function(codigo, titulo) paste0(trimws(codigo), " - ", trimws(titulo))

mod_registro_server <- function(id, valores, usuario = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ═════════════════════════════════════════════════════════
    # SUBMÓDULOS
    # ═════════════════════════════════════════════════════════
    datos_gen     <- mod_datos_generales_server("datos_generales", valores)
    propuesta     <- mod_propuesta_server("propuesta", valores)
    planificacion <- mod_planificacion_server("planificacion", valores)
    coordinacion  <- mod_coordinacion_server("coordinacion", valores)
    # Condiciones de los anexos (bases v6, sección 10). Son reactivas: la etiqueta
    # "Obligatorio" cambia al elegir la categoría o al marcar el aval ético.
    documentos    <- mod_documentos_server("documentos", valores, condiciones = function() {
      l <- letra_categoria(datos_gen$categoria())
      list(laboratorio = datos_gen$laboratorio(),
           categoria = l,
           empresa = identical(l, "C"),
           etica = datos_gen$ceish())
    })

    # Objetivos específicos escritos en la Propuesta (los usa Objetivos y Meta)
    session$userData$objetivos_propuesta <- propuesta$objetivos_texto
    session$userData$objetivo_general_propuesta <- propuesta$objetivo_general

    # Bloqueo de sobrescritura mientras se carga un proyecto en el formulario
    cargando <- reactiveVal(FALSE)

    # ─── Selector de proyecto ───
    opciones_proyectos <- reactive({
      df <- valores$proyectos
      if (is.null(df) || nrow(df) == 0 || !"Codigo" %in% names(df)) return(character(0))
      df <- df[is.na(df$Estado) | df$Estado != "Rechazado", , drop = FALSE]
      df <- df[!is.na(df$Codigo) & nzchar(trimws(df$Codigo)), , drop = FALSE]
      if (nrow(df) == 0) return(character(0))
      etiquetas <- etiqueta_proyecto(df$Codigo, df$Titulo)
      setNames(etiquetas, etiquetas)
    })

    # Selección que el servidor quiere mostrar (evita que una actualización de la
    # lista de proyectos pise la selección recién hecha)
    sel_deseada <- reactiveVal("")

    observe({
      ops <- opciones_proyectos()
      sel <- isolate(sel_deseada())
      if (!sel %in% unname(ops)) sel <- ""
      updateSelectInput(session, "proyecto_global",
                        choices = c("➕ Crear nuevo proyecto" = "", ops), selected = sel)
    })

    seleccionar <- function(codigo) {
      df <- isolate(valores$proyectos)
      i <- which(trimws(as.character(df$Codigo)) == trimws(codigo))
      if (length(i) == 0) return(invisible(FALSE))
      etiqueta <- etiqueta_proyecto(df$Codigo[i[1]], df$Titulo[i[1]])
      ops <- isolate(opciones_proyectos())
      sel_deseada(etiqueta)
      updateSelectInput(session, "proyecto_global",
                        choices = c("➕ Crear nuevo proyecto" = "", ops), selected = etiqueta)
      invisible(TRUE)
    }

    proyecto_por_codigo <- function(codigo) {
      df <- valores$proyectos
      if (is.null(codigo) || !nzchar(codigo) || nrow(df) == 0) return(NULL)
      i <- which(trimws(as.character(df$Codigo)) == trimws(codigo))
      if (length(i) == 0) NULL else df[i[1], , drop = FALSE]
    }

    # ─── Cambio de proyecto activo: cargar o limpiar formulario ───
    observeEvent(input$proyecto_global, {
      etiqueta <- input$proyecto_global %||% ""
      sel_deseada(etiqueta)
      codigo <- if (nzchar(etiqueta)) trimws(extraer_codigo(etiqueta)[1]) else ""
      valores$proyecto_global <- etiqueta
      valores$proyecto_activo <- if (nzchar(codigo)) codigo else NULL
      valores$modo_edicion_proyecto <- nzchar(codigo)
      valores$proyecto_editando_id  <- if (nzchar(codigo)) codigo else NULL

      if (!nzchar(codigo)) {
        limpiar_todo()
        return()
      }
      p <- isolate(proyecto_por_codigo(codigo))
      if (is.null(p)) {
        showNotification(paste0("Proyecto '", etiqueta, "' no encontrado."), type = "error")
        return()
      }
      datos_gen$cargar(p)
      propuesta$cargar(p)
      planificacion$objetivos_meta$cargar(p)
      documentos$refrescar()
      showNotification(paste("Proyecto cargado:", codigo), type = "message", duration = 4)
    }, ignoreNULL = FALSE, ignoreInit = TRUE)

    # Pedido de edición desde "Gestionar Proyectos"
    observeEvent(valores$solicitud_cargar, {
      cod <- valores$solicitud_cargar
      req(cod)
      updateTabsetPanel(session, "pestanas_proyecto", selected = "tab_datos")
      if (!seleccionar(cod)) showNotification("No se encontró el proyecto.", type = "error")
      valores$solicitud_cargar <- NULL
    })

    limpiar_todo <- function() {
      datos_gen$limpiar()
      propuesta$limpiar()
      planificacion$objetivos_meta$limpiar()
    }

    # ─── Información del proyecto activo ───
    output$proyecto_global_info <- renderUI({
      cod <- valores$proyecto_activo
      if (is.null(cod)) {
        return(tags$div(
          style = "background-color:#d4edda; padding:10px; border-radius:5px; color:#155724;",
          icon("plus-circle"), tags$strong(" Modo creación: "),
          "complete el formulario y presione 'Guardar Proyecto'."))
      }
      p <- proyecto_por_codigo(cod)
      if (is.null(p)) return(NULL)
      color <- switch(as.character(p$Estado), "Aprobado" = "#28a745", "Rechazado" = "#dc3545", "#e0a800")
      tags$div(style = paste0("background-color:", color, "; color:white; padding:8px; border-radius:5px;"),
               tags$strong(p$Codigo), " · ", p$Estado,
               if (grepl("^PROY-P", p$Codigo)) tags$small(" (código provisional)"))
    })

    output$titulo_registro <- renderUI({
      if (!is.null(valores$proyecto_activo))
        tagList(icon("edit"), " Editando proyecto: ", valores$proyecto_activo)
      else tagList(icon("plus"), " Ingreso del Proyecto")
    })

    output$modo_edicion_indicador <- renderUI({
      if (!is.null(valores$proyecto_activo))
        tags$div(class = "edit-mode", style = "padding:10px; margin-bottom:15px; border-radius:5px;",
                 icon("edit"), " MODO EDICIÓN · ", tags$strong(valores$proyecto_global))
    })

    output$convocatoria_banner <- renderUI({
      ab <- cfg("convocatoria", "fecha_apertura"); ci <- cfg("convocatoria", "fecha_cierre")
      txt <- if (is.null(ab) || is.null(ci)) "Fechas de postulación: pendientes de bases."
      else sprintf("Postulación abierta del %s al %s.", format(as.Date(ab), "%d/%m/%Y"),
                   format(as.Date(ci), "%d/%m/%Y"))
      tags$div(class = if (postulacion_abierta()) "alert alert-info" else "alert alert-danger",
               tags$strong(CONVOCATORIA_VIGENTE), tags$br(), txt,
               if (!postulacion_abierta()) " La postulación está cerrada: no se pueden registrar proyectos nuevos.")
    })

    # ═════════════════════════════════════════════════════════
    # CONSTRUIR EL REGISTRO DEL PROYECTO
    # ═════════════════════════════════════════════════════════
    a_json_seguro <- function(df) {
      if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) "[]"
      else as.character(jsonlite::toJSON(df, auto_unbox = TRUE, force = TRUE))
    }

    construir_proyecto <- function() {
      x <- c(datos_gen$recolectar(), propuesta$recolectar(),
             planificacion$objetivos_meta$recolectar())
      x$Instituciones <- a_json_seguro(tryCatch(coordinacion$ppto_externo$recolectar_instituciones(),
                                                error = function(e) NULL))
      x$PptoInterno <- a_json_seguro(tryCatch(isolate(coordinacion$ppto_interno$recolectar_ppto_interno()),
                                              error = function(e) NULL))
      x <- lapply(x, function(v) if (is.null(v) || length(v) == 0) "" else v[1])
      as.data.frame(x, stringsAsFactors = FALSE, check.names = FALSE)
    }

    pendientes_proyecto <- function(codigo) {
      c(datos_gen$validar(), propuesta$validar(),
        if (!is.null(codigo)) paste("Documento obligatorio:", documentos$faltantes(codigo)))
    }

    # ─── Guardar (crea si no hay proyecto activo; si lo hay, actualiza) ───
    observeEvent(input$guardar, {
      titulo <- trimws(datos_gen$recolectar()$Titulo %||% "")
      director <- trimws(datos_gen$recolectar()$Director %||% "")
      if (!nzchar(titulo) || !nzchar(director)) {
        showModal(modalDialog(title = "Faltan datos mínimos",
                              "Para guardar, escriba al menos el título del proyecto y el director.",
                              easyClose = TRUE, footer = modalButton("Entendido")))
        return()
      }
      codigo <- isolate(valores$proyecto_activo)
      nuevo <- construir_proyecto()
      df <- isolate(valores$proyectos)

      # No se admiten enlaces en lugar de texto redactado (salvo referencias y anexos)
      con_enlaces <- campos_con_enlaces(nuevo)
      if (length(con_enlaces)) {
        showModal(modalDialog(
          title = "Hay enlaces en campos de texto",
          tags$p("Redacte el contenido en lugar de pegar enlaces a sitios web. Los enlaces solo se admiten en Referencias y en los campos de anexos. Corrija estos campos y vuelva a guardar:"),
          tags$ul(lapply(etiqueta_columna(con_enlaces), tags$li)),
          easyClose = TRUE, footer = modalButton("Entendido")))
        return()
      }

      if (is.null(codigo)) {
        if (!postulacion_abierta()) {
          showModal(modalDialog(title = "Postulación cerrada",
                                "La convocatoria no está abierta; no se pueden registrar proyectos nuevos.",
                                easyClose = TRUE))
          return()
        }
        guardados <- almacen_leer("proyectos")
        todos_tit <- if (nrow(guardados) > 0 && "Titulo" %in% names(guardados))
          trimws(guardados$Titulo[is.na(guardados$Estado) | guardados$Estado != "Rechazado"]) else character(0)
        if (tolower(titulo) %in% tolower(todos_tit)) {
          showModal(modalDialog(title = "Título duplicado",
                                "Ya existe un proyecto con ese título. Ábralo desde el selector para editarlo.",
                                easyClose = TRUE))
          return()
        }
        # El código se calcula contra TODO el almacén (el postulante solo ve sus proyectos)
        codigo <- codigo_provisional(unique(c(if (nrow(df)) as.character(df$Codigo), codigos_almacenados())))
        nuevo$Codigo <- codigo
        nuevo$Usuario <- usuario$Usuario %||% NA_character_
        nuevo$Estado <- "Pendiente"
        nuevo$FechaRegistro <- as.character(Sys.time())
        df <- unir_filas(df, nuevo)
        mensaje <- paste0("Proyecto guardado con código provisional ", codigo,
                          ". Recibirá su código definitivo cuando sea aprobado.")
      } else {
        i <- which(trimws(as.character(df$Codigo)) == codigo)
        if (length(i) == 0) {
          showNotification("No se encontró el proyecto activo.", type = "error"); return()
        }
        nuevo$Codigo <- codigo
        if ("Usuario" %in% names(df)) nuevo$Usuario <- df$Usuario[i[1]]
        nuevo$Estado <- df$Estado[i[1]]
        nuevo$FechaRegistro <- df$FechaRegistro[i[1]]
        nuevo$FechaActualizacion <- as.character(Sys.time())
        df <- reemplazar_fila(df, i[1], nuevo)
        mensaje <- paste("Proyecto actualizado:", codigo)
      }

      pend <- pendientes_proyecto(codigo)
      i <- which(df$Codigo == codigo)[1]
      if (!"Completo" %in% names(df)) df$Completo <- NA
      if (!"Pendientes" %in% names(df)) df$Pendientes <- NA
      df$Completo[i] <- if (length(pend)) "NO" else "SI"
      df$Pendientes[i] <- paste(pend, collapse = " | ")

      valores$proyectos <- df
      guardar_tabla("proyectos", df)
      seleccionar(codigo)

      showModal(modalDialog(
        title = "Proyecto guardado", tags$p(mensaje),
        if (length(pend)) tagList(
          tags$p(tags$strong("Antes de enviar la postulación complete lo siguiente:")),
          tags$ul(lapply(pend, tags$li)))
        else tags$p(icon("check-circle", style = "color:#28a745;"), " La postulación está completa."),
        easyClose = TRUE, footer = modalButton("Entendido")))
    })

    # ─── Limpiar formulario ───
    observeEvent(input$limpiar, {
      showModal(modalDialog(
        title = "Confirmar limpieza",
        "Se vaciará el formulario y se pasará a modo creación. Lo que no haya guardado se perderá.",
        footer = tagList(actionButton(ns("confirmar_limpieza"), "Sí, limpiar", class = "btn-danger"),
                         modalButton("Cancelar"))))
    })
    observeEvent(input$confirmar_limpieza, {
      removeModal()
      if (nzchar(isolate(input$proyecto_global) %||% "")) {
        sel_deseada("")
        updateSelectInput(session, "proyecto_global", selected = "")
      }
      else limpiar_todo()
      showNotification("Formulario limpio.", type = "warning")
    })

    # ─── Cancelar edición: recarga lo guardado del proyecto activo ───
    observeEvent(input$cancelar_edicion, {
      p <- proyecto_por_codigo(isolate(valores$proyecto_activo))
      if (is.null(p)) { showNotification("No hay un proyecto en edición.", type = "warning"); return() }
      datos_gen$cargar(p); propuesta$cargar(p); planificacion$objetivos_meta$cargar(p)
      showNotification("Se descartaron los cambios no guardados.", type = "message")
    })

    # ─── Al pasar a Planificación, sugerir la Meta Total si falta ───
    observeEvent(input$pestanas_proyecto, {
      req(identical(input$pestanas_proyecto, "tab_planificacion"))
      if (is.null(valores$proyecto_activo))
        showNotification("Guarde primero el proyecto: cronograma, gastos, riesgos e indicadores se asocian a un proyecto guardado.",
                         type = "warning", duration = 6)
    })

    list(datos_gen = datos_gen, propuesta = propuesta, planificacion = planificacion,
         coordinacion = coordinacion, documentos = documentos)
  })
}
