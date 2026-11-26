# ============================================================
# R/listas_dinamicas.R
# Listas de filas que el usuario agrega y elimina (objetivos
# específicos, artículos, libros, etc.). Una sola implementación
# para agregar, eliminar, leer, vaciar y volver a cargar filas.
#
# Uso dentro de moduleServer:
#   art <- lista_dinamica(input, session, "articulos_container", "artic",
#                         columnas = c("cantidad", "base_datos", "cuartil"),
#                         ui_fila = function(id_campo, v) fluidRow(...))
#   art$agregar(list(cantidad = 2))   # agrega una fila con valores
#   art$leer()                        # data.frame con las filas
#   art$vaciar()                      # elimina todas las filas
#   art$cargar(df)                    # vacía y vuelve a cargar
# ============================================================

lista_dinamica <- function(input, session, contenedor, prefijo, columnas, ui_fila) {
  ns <- session$ns
  ids <- reactiveVal(character(0))
  contador <- 0
  observadores <- list()

  quitar <- function(idx) {
    removeUI(selector = paste0("#", ns(idx)), immediate = TRUE)
    ids(setdiff(isolate(ids()), idx))
    if (!is.null(observadores[[idx]])) observadores[[idx]]$destroy()
    observadores[[idx]] <<- NULL
  }

  agregar <- function(v = list()) {
    contador <<- contador + 1
    idx <- paste0(prefijo, "_", contador)
    id_campo <- function(k) ns(paste0(idx, "_", k))
    valor <- function(k, d = "") {
      x <- v[[k]]
      if (is.null(x) || length(x) == 0 || is.na(x[1])) d else x[1]
    }
    insertUI(selector = paste0("#", ns(contenedor)), where = "beforeEnd", immediate = TRUE,
             ui = div(id = ns(idx),
                      style = "border:1px solid #ddd; padding:10px; margin-bottom:10px; border-radius:5px; background:#fff;",
                      ui_fila(id_campo, valor, length(isolate(ids())) + 1),
                      actionButton(ns(paste0(idx, "_eliminar")), "Eliminar",
                                   class = "btn-danger btn-xs", icon = icon("times"))))
    ids(c(isolate(ids()), idx))
    observadores[[idx]] <<- observeEvent(input[[paste0(idx, "_eliminar")]], quitar(idx),
                                         ignoreInit = TRUE, once = TRUE)
    invisible(idx)
  }

  leer <- function() {
    actuales <- ids()
    if (length(actuales) == 0) return(data.frame())
    filas <- lapply(actuales, function(idx) {
      vals <- lapply(columnas, function(k) {
        x <- input[[paste0(idx, "_", k)]]
        if (is.null(x) || length(x) == 0) "" else x
      })
      names(vals) <- columnas
      as.data.frame(vals, stringsAsFactors = FALSE)
    })
    do.call(rbind, filas)
  }

  vaciar <- function() for (idx in isolate(ids())) quitar(idx)

  cargar <- function(df) {
    vaciar()
    if (is.data.frame(df) && nrow(df) > 0)
      for (k in seq_len(nrow(df))) agregar(as.list(df[k, , drop = FALSE]))
  }

  list(ids = ids, agregar = agregar, leer = leer, vaciar = vaciar, cargar = cargar,
       a_json = function() {
         df <- isolate(leer())
         if (nrow(df) == 0) "[]" else as.character(jsonlite::toJSON(df, auto_unbox = TRUE, force = TRUE))
       })
}
