# ============================================================
# R/campos.R
# Mapa de campos simples del formulario y funciones genéricas para
# leerlos, cargarlos y limpiarlos.
#
# Cada submódulo (Datos Generales, Propuesta, Objetivos y Meta) es dueño
# de sus campos. El módulo de Registro ya no lee input$<campo> directamente
# (esos campos viven en el espacio de nombres del submódulo); en su lugar
# llama a recolectar(), cargar(p) y limpiar() de cada submódulo.
#
# tipo: text | textarea | select | radio | date | numeric | checkbox
# columna: nombre de la columna en proinv/proyectos.rds
# defecto: valor al limpiar el formulario
# ============================================================

campo <- function(id, columna, tipo = "text", defecto = "") {
  list(id = id, columna = columna, tipo = tipo, defecto = defecto)
}

# Lee los valores de un conjunto de campos desde 'input'
leer_campos <- function(input, campos) {
  out <- list()
  for (cp in campos) {
    v <- input[[cp$id]]
    if (cp$tipo == "date") {
      v <- if (is.null(v) || length(v) == 0 || is.na(v)) "" else as.character(v)
    } else if (cp$tipo == "numeric") {
      v <- suppressWarnings(as.numeric(v))
      if (length(v) == 0 || is.na(v)) v <- 0
    } else if (cp$tipo == "checkbox") {
      v <- as.character(isTRUE(v))
    } else {
      v <- if (is.null(v) || length(v) == 0) "" else paste(v, collapse = "; ")
    }
    out[[cp$columna]] <- v
  }
  out
}

# Valor de una columna de un proyecto (fila de data.frame) con respaldo
valor_col <- function(p, col, defecto = "") {
  if (is.null(p) || !col %in% names(p)) return(defecto)
  v <- p[[col]][1]
  if (is.null(v) || length(v) == 0 || (length(v) == 1 && is.na(v))) defecto else v
}

# Actualiza los inputs de 'session' con los valores de 'p' (o los defectos)
escribir_campos <- function(session, campos, p = NULL) {
  for (cp in campos) {
    v <- if (is.null(p)) cp$defecto else valor_col(p, cp$columna, cp$defecto)
    switch(cp$tipo,
      text     = updateTextInput(session, cp$id, value = as.character(v)),
      textarea = updateTextAreaInput(session, cp$id, value = as.character(v)),
      select   = updateSelectInput(session, cp$id, selected = as.character(v)),
      radio    = updateRadioButtons(session, cp$id, selected = as.character(v)),
      date     = {
        d <- suppressWarnings(as.Date(as.character(v)))
        if (length(d) == 1 && !is.na(d)) updateDateInput(session, cp$id, value = d)
        else updateDateInput(session, cp$id, value = character(0))
      },
      numeric  = updateNumericInput(session, cp$id,
                                    value = suppressWarnings(as.numeric(v))),
      checkbox = updateCheckboxInput(session, cp$id,
                                     value = isTRUE(as.logical(v)))
    )
  }
  invisible(NULL)
}

# Lee un JSON guardado en una columna como data.frame
json_a_df <- function(x) {
  if (is.null(x) || length(x) == 0 || is.na(x) || !nzchar(x) || x == "[]") {
    return(data.frame())
  }
  out <- tryCatch(jsonlite::fromJSON(x), error = function(e) data.frame())
  if (!is.data.frame(out)) data.frame() else out
}
