# ============================================================
# R/ayudas.R
# Íconos ⓘ con ayuda para el ingreso de datos (versión 4).
# Los textos están en config/convocatoria.yml, sección "ayudas", para
# que la Dirección los ajuste sin tocar el código.
# ============================================================

ayuda_icono <- function(clave, texto = NULL) {
  texto <- texto %||% cfg("ayudas", clave)
  if (is.null(texto) || !nzchar(texto)) return(NULL)
  tags$span(class = "info-ayuda", tabindex = "0", role = "button",
            `aria-label` = paste("Ayuda:", texto),
            "ⓘ", tags$span(class = "info-ayuda-texto", texto))
}

# Título con su ícono de ayuda: con_ayuda("1. Resumen", "resumen")
con_ayuda <- function(titulo, clave) tagList(titulo, " ", ayuda_icono(clave))

CSS_AYUDAS <- "
.info-ayuda { position: relative; display: inline-block; cursor: help; color: #1f6fb2;
  font-weight: bold; font-size: 1.05em; margin-left: 4px; outline: none; }
.info-ayuda .info-ayuda-texto { visibility: hidden; opacity: 0; position: absolute; z-index: 2000;
  left: 0; top: 135%; width: 340px; max-width: 80vw; background: #fdfdfe; color: #222;
  border: 1px solid #1f6fb2; border-radius: 6px; padding: 10px 12px; font-size: 13px;
  font-weight: normal; line-height: 1.4; text-align: left; white-space: normal;
  box-shadow: 0 4px 12px rgba(0,0,0,.18); transition: opacity .15s; }
.info-ayuda:hover .info-ayuda-texto, .info-ayuda:focus .info-ayuda-texto { visibility: visible; opacity: 1; }
.box-header .info-ayuda .info-ayuda-texto { top: 120%; }
"
