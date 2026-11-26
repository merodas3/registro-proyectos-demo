# ============================================================
# MÓDULO: Documentos de la postulación (Server)
# Guarda los archivos en documentos_postulacion/<código del proyecto>/
# con el prefijo del anexo: <id_anexo>__<nombre original>
#
# condiciones(): función que devuelve list(laboratorio, empresa, etica = TRUE/FALSE,
#                categoria = "A"/"B"/"C"/"") para los anexos condicionales.
# ============================================================
DIR_DOCUMENTOS <- "documentos_postulacion"

mod_documentos_server <- function(id, valores, condiciones = function() list()) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    anexos <- cfg("anexos", default = list())
    refrescar <- reactiveVal(0)

    carpeta <- function(codigo = valores$proyecto_activo) {
      if (is.null(codigo) || !nzchar(codigo)) return(NULL)
      file.path(DIR_DOCUMENTOS, gsub("[^A-Za-z0-9_-]", "_", codigo))
    }

    archivos_de <- function(id_anexo, codigo = valores$proyecto_activo) {
      d <- carpeta(codigo)
      if (is.null(d) || !dir.exists(d)) return(character(0))
      list.files(d, pattern = paste0("^", id_anexo, "__"))
    }

    es_requerido <- function(a, cond = condiciones()) {
      switch(a$condicion %||% "opcional",
             siempre = TRUE,
             laboratorio = isTRUE(cond$laboratorio),
             empresa = isTRUE(cond$empresa),
             etica = isTRUE(cond$etica),
             categoria_A = identical(cond$categoria, "A"),
             categoria_B = identical(cond$categoria, "B"),
             categoria_C = identical(cond$categoria, "C"),
             FALSE)
    }

    output$aviso_proyecto <- renderUI({
      if (is.null(carpeta()))
        div(class = "alert alert-info", icon("info-circle"),
            " Primero guarde el proyecto; luego podrá cargar sus documentos.")
    })

    lapply(anexos, function(a) {
      output[[paste0("req_", a$id)]] <- renderUI({
        if (es_requerido(a)) tags$span(class = "label label-danger", "Obligatorio")
        else tags$span(class = "label label-default", "Opcional / si aplica")
      })
      output[[paste0("lista_", a$id)]] <- renderUI({
        refrescar()
        f <- archivos_de(a$id)
        if (length(f) == 0) return(tags$em(style = "color:#999;", "Sin documentos"))
        tags$ul(style = "padding-left:15px; margin:0;",
                lapply(sub("^[^_]+__", "", f), function(x) tags$li(icon("file"), " ", x)))
      })
      observeEvent(input[[paste0("archivo_", a$id)]], {
        up <- input[[paste0("archivo_", a$id)]]
        d <- carpeta()
        if (is.null(d)) {
          showNotification("Guarde el proyecto antes de cargar documentos.", type = "error"); return()
        }
        max_mb <- cfg("max_mb_archivo", default = 10)
        dir.create(d, recursive = TRUE, showWarnings = FALSE)
        for (k in seq_len(nrow(up))) {
          if (up$size[k] > max_mb * 1024^2) {
            showNotification(paste0(up$name[k], " supera ", max_mb, " MB."), type = "error"); next
          }
          nombre <- gsub("[^A-Za-z0-9._-]", "_", up$name[k])
          file.copy(up$datapath[k], file.path(d, paste0(a$id, "__", nombre)), overwrite = TRUE)
        }
        refrescar(refrescar() + 1)
        showNotification("Documento(s) cargado(s).", type = "message")
      })
    })

    # Anexos obligatorios que faltan para un proyecto
    faltantes <- function(codigo = isolate(valores$proyecto_activo), cond = isolate(condiciones())) {
      falta <- c()
      for (a in anexos)
        if (es_requerido(a, cond) && length(archivos_de(a$id, codigo)) == 0) falta <- c(falta, a$nombre)
      falta
    }

    # Al aprobar un proyecto, la carpeta pasa del código provisional al definitivo
    renombrar <- function(codigo_anterior, codigo_nuevo) {
      a <- carpeta(codigo_anterior); b <- carpeta(codigo_nuevo)
      if (!is.null(a) && dir.exists(a) && !is.null(b) && !dir.exists(b)) file.rename(a, b)
    }

    list(faltantes = faltantes, renombrar = renombrar, refrescar = function() refrescar(isolate(refrescar()) + 1))
  })
}
