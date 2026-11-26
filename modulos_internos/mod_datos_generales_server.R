# ============================================================
# MÓDULO: Datos Generales (Server)
#
# Este módulo es dueño de sus campos. Expone al módulo de Registro:
#   recolectar()  -> lista con columnas del proyecto
#   cargar(p)     -> rellena el formulario con la fila 'p'
#   limpiar()     -> deja el formulario en blanco
#   validar()     -> vector de mensajes de error (vacío si todo está bien)
# ============================================================

# ─── Campos simples (id del input -> columna en proyectos.rds) ───
CAMPOS_DG <- list(
  # 1.1 Información general
  campo("convocatoria", "Convocatoria", "select", CONVOCATORIA_VIGENTE),
  campo("titulo", "Titulo"),
  campo("tipo", "Tipo", "text", cfg("convocatoria", "tipo_proyecto", default = "")),
  campo("categoria", "Categoria", "select", ""),
  campo("modalidad", "Modalidad", "select", ""),
  campo("responsable", "Responsable"),
  campo("sede_proyecto", "SedeProyecto", "select", ""),
  campo("posgrado_ancla", "PosgradoAncla", "radio", "NO"),
  campo("problema", "Problema", "textarea"),
  campo("grupo_ancla", "GrupoAncla", "radio", "NO"),
  campo("sponsor", "Sponsor", "select", ""),
  campo("laboratorio_ancla", "LaboratorioAncla", "radio", "NO"),
  campo("laboratorio", "Laboratorio", "select", ""),
  campo("sector", "Sector", "select", "Urbano"),
  campo("provincia", "Provincia", "select", ""),
  campo("canton", "Canton"),
  campo("paises", "Paises"),
  campo("antecedente_tipo", "AntecedenteTipo", "select", ""),
  campo("antecedente_nombre", "AntecedenteNombre"),
  campo("antecedente_anio", "AntecedenteAnio", "numeric", NA),
  campo("antecedente_resultados", "AntecedenteResultados", "textarea"),
  campo("parroquia", "Parroquia"),
  campo("ubicacion", "Ubicacion"),
  campo("nuevo", "Nuevo", "select", "Nuevo"),
  campo("fecha_inicio", "FechaInicio", "date",
        cfg("duracion", "fecha_inicio_sugerida", default = as.character(Sys.Date()))),
  campo("fecha_fin", "FechaFin", "date", ""),
  campo("duracion_meses", "DuracionMeses", "numeric", 12),
  # 1.2 Director
  campo("director", "Director"),
  campo("dir_cedula", "Dir_Cedula"),
  campo("dir_senescyt", "Dir_Senescyt", "select", "No"),
  campo("dir_correo", "Dir_Correo"),
  campo("dir_telefono", "Dir_Telefono"),
  campo("dir_anexo_registro", "Dir_AnexoRegistro"),
  campo("dir_matriz_sede", "Dir_MatrizSede", "select", SEDES[1]),
  campo("dir_cargo_uc", "Dir_CargoUC", "select", "Docente"),
  campo("dir_dedicacion", "Dir_Dedicacion", "select", "Tiempo Completo"),
  campo("dir_anexo_produccion", "Dir_AnexoProduccion"),
  campo("dir_proyectos_uc", "Dir_ProyectosUC", "textarea"),
  campo("dir_proyectos_externos", "Dir_ProyectosExternos", "textarea"),
  campo("dec_inhabilidades", "DeclaracionInhabilidades", "checkbox", FALSE),
  # 1.3 Articulaciones
  campo("ods_objetivo", "ODS_Objetivo", "select", "1. FIN DE LA POBREZA"),
  campo("pei_eje", "PEI_Eje", "text", cfg("pei", "eje", default = "")),
  campo("pei_objetivo", "PEI_Objetivo", "textarea", OEI_FIJO),
  campo("pei_ooi", "PEI_ObjetivoOperativo1", "select", ""),
  # 1.4 Características
  campo("analisis_ambiental", "AnalisisAmbiental", "radio", "NO"),
  campo("analisis_ambiental_just", "AnalisisAmbientalJust", "textarea"),
  campo("creacion_memoria_conocimiento", "CreacionMemoriaConocimiento", "radio", "NO"),
  campo("creacion_memoria_just", "CreacionMemoriaJust", "textarea"),
  campo("cine_campo_amplio", "CINE_CampoAmplio", "select", ""),
  campo("cine_codigo_detallado", "CINE_CodigoDetallado"),
  campo("alcance_territorial", "AlcanceTerritorial", "radio", "INSTITUCIONAL"),
  campo("monto_financiamiento_uc", "MontoFinanciamientoUC", "numeric", 0),
  campo("monto_financiamiento_externo", "MontoFinanciamientoExterno", "numeric", 0),
  campo("monto_externo_valorado", "MontoExternoValorado", "numeric", 0),
  campo("origen_fondos_uc", "OrigenFondosUC", "text",
        cfg("financiamiento", "origen_fondos", default = "")),
  campo("parametro_cumplimiento", "ParametroCumplimiento", "text",
        "Costos Salariales Personal (Preestablecido)"),
  campo("convenio_asociado", "ConvenioAsociado", "radio", "NO APLICA"),
  campo("convenio_nombre", "ConvenioNombre"),
  campo("convenio_vencimiento", "ConvenioVencimiento", "date", ""),
  campo("contraparte_legalizada_nombres", "ContraparteLegalizadaNombres", "textarea"),
  campo("contraparte_legalizada_anexo", "ContraparteLegalizadaAnexo"),
  campo("ceish_requiere", "CEISH_Requiere", "radio", "NO"),
  campo("ceish_estado", "CEISH_Estado", "select", ""),
  campo("ceish_comite", "CEISH_Comite"),
  campo("aval_especial_requiere", "AvalEspecial_Requiere", "radio", "NO"),
  campo("aval_especial_just", "AvalEspecial_Justificacion", "textarea"),
  campo("beneficiarios_directos", "BeneficiariosDirectos", "textarea"),
  campo("beneficiarios_indirectos", "BeneficiariosIndirectos", "textarea"),
  campo("descripcion_id", "DescripcionID", "textarea"),
  campo("descripcion_idi", "DescripcionIDI", "textarea"),
  # 1.5 Redes e internacionalización
  campo("red_interna", "RedInterna", "text", "NO APLICA"),
  campo("red_nacional", "RedNacional", "radio", "NO"),
  campo("red_nacional_nombre", "RedNacionalNombre"),
  campo("red_nacional_anexo", "RedNacionalAnexo"),
  campo("red_internacional", "RedInternacional", "radio", "NO"),
  campo("red_internacional_nombre", "RedInternacionalNombre"),
  campo("red_internacional_anexo", "RedInternacionalAnexo"),
  campo("cooperacion_internacional", "CooperacionInternacional", "radio", "NO"),
  campo("cooperacion_organismo", "CooperacionOrganismo"),
  campo("cooperacion_fondos", "CooperacionFondos", "numeric", 0),
  campo("univ_extranjera_tipo", "UnivExtranjeraTipo", "radio", "NO"),
  campo("univ_top100", "UnivTop100", "select", ""),
  campo("univ_pais", "UnivPais"),
  campo("univ_ranking", "UnivRanking", "select", ""),
  campo("univ_ranking_edicion", "UnivRankingEdicion"),
  campo("univ_posicion_mundial", "UnivPosicionMundial", "numeric", NA),
  campo("univ_posicion_latam", "UnivPosicionLatam", "numeric", NA),
  campo("univ_norte_global", "UnivNorteGlobal", "radio", "NO"),
  campo("univ_idioma_no_espanol", "UnivIdiomaNoEspanol", "radio", "NO"),
  campo("univ_grupo_socio", "UnivGrupoSocio"),
  campo("univ_convenio", "UnivConvenio",
        if (length(UNIV_CONVENIO) > 0) "select" else "text", "")
)

if (isTRUE(cfg("convocatoria", "universidad_empresa", default = FALSE))) {
  CAMPOS_DG <- c(CAMPOS_DG, list(
    campo("empresa_razon_social", "Empresa_RazonSocial"),
    campo("empresa_ruc", "Empresa_RUC"),
    campo("empresa_tamano", "Empresa_Tamano", "select", ""),
    campo("empresa_sector", "Empresa_Sector"),
    campo("empresa_representante", "Empresa_Representante"),
    campo("empresa_contacto_nombre", "Empresa_ContactoNombre"),
    campo("empresa_contacto_cargo", "Empresa_ContactoCargo"),
    campo("empresa_contacto_correo", "Empresa_ContactoCorreo"),
    campo("empresa_contacto_telefono", "Empresa_ContactoTelefono"),
    campo("empresa_necesidad", "Empresa_Necesidad", "textarea"),
    campo("empresa_aporte_monetario", "Empresa_AporteMonetario", "numeric", 0),
    campo("empresa_aporte_valorado", "Empresa_AporteValorado", "numeric", 0),
    campo("empresa_trl_inicial", "Empresa_TRLInicial", "select", ""),
    campo("empresa_trl_final", "Empresa_TRLFinal", "select", ""),
    campo("empresa_pi_acuerdo", "Empresa_AcuerdoPI", "textarea")
  ))
}

# Listas "padre" (de ellas dependen otras listas)
PADRES_DG <- list(
  campo("area", "Area", "select", ""),
  campo("dir_facultad", "Dir_Facultad", "select", ""),
  campo("posgrado_tipo", "PosgradoTipo", "select", ""),
  campo("linea_investigacion", "LineaInvestigacion", "select", ""),
  campo("pnd_eje", "PND_Eje", "select", ""),
  campo("departamento", "Departamento", "select", ""),
  campo("dominios", "Dominios", "select", "")
)

# Listas dependientes: cuando cambia el padre, el hijo recibe opciones(valor_padre)
DEPENDIENTES_DG <- list(
  list(hijo = "carreras", padre = "area", columna = "Carreras",
       opciones = function(v) carreras_por_facultad[[v]]),
  list(hijo = "dir_carrera", padre = "dir_facultad", columna = "Dir_Carrera",
       opciones = function(v) carreras_por_facultad[[v]]),
  list(hijo = "posgrado_programa", padre = "posgrado_tipo", columna = "PosgradoPrograma",
       opciones = function(v) posgrados_por_tipo[[v]]),
  list(hijo = "sublinea_principal", padre = "linea_investigacion", columna = "SublineaPrincipal",
       opciones = function(v) sublines_por_linea[[codigo_linea(v)]]),
  list(hijo = "sublinea_secundaria", padre = "linea_investigacion", columna = "SublineaSecundaria",
       opciones = function(v) c("NO APLICA", sublines_por_linea[[codigo_linea(v)]])),
  list(hijo = "ods_meta", padre = "ods_objetivo", columna = "ODS_Meta",
       opciones = function(v) ods_metas_por_objetivo[[sub("^([0-9]+)\\..*", "\\1", v)]]),
  list(hijo = "pnd_objetivo", padre = "pnd_eje", columna = "PND_Objetivo1",
       opciones = function(v) names(pnd_estructura[[v]])),
  list(hijo = "pei_ei", padre = "pei_ooi", columna = "PEI_Estrategia1",
       opciones = function(v) pei_estructura[[1]][[v]]),
  list(hijo = "cine_campo_detallado", padre = "cine_campo_amplio", columna = "CINE_CampoDetallado",
       opciones = function(v) cine_detallados_por_amplio[[v]])
)

columna_de <- function(id_input) {
  for (cp in c(CAMPOS_DG, PADRES_DG)) if (cp$id == id_input) return(cp$columna)
  NA_character_
}

# Posición válida en un ranking (0, NA o vacío = no informada)
posicion_valida <- function(x) {
  v <- suppressWarnings(as.numeric(x))
  if (length(v) != 1 || is.na(v) || v <= 0) NA_real_ else v
}

# Subcriterios 4a-4c de la evaluación de la Categoría B (bases, sección 12)
puntaje_universidad_socia <- function(pos_mundial, pos_latam, norte_global, idioma_no_es) {
  pm <- posicion_valida(pos_mundial); pl <- posicion_valida(pos_latam)
  tope_m <- cfg("rankings", "tope_mundial", default = 500)
  tope_l <- cfg("rankings", "tope_latam", default = 50)
  a <- 0
  if (!is.na(pm) && pm <= tope_m) {
    for (t in cfg("rankings", "puntos_posicion", default = list()))
      if (pm <= t$hasta) { a <- t$puntos; break }
  } else if (!is.na(pl) && pl <= tope_l) {
    a <- cfg("rankings", "puntos_solo_latam", default = 4)
  }
  b <- if (identical(norte_global, "SI")) cfg("rankings", "puntos_norte_global", default = 4) else 0
  c <- if (identical(idioma_no_es, "SI")) cfg("rankings", "puntos_idioma_no_espanol", default = 3) else 0
  elegible <- (!is.na(pm) && pm <= tope_m) || (!is.na(pl) && pl <= tope_l)
  list(a = a, b = b, c = c, total = a + b + c, elegible = elegible)
}

TIPOS_ESTUDIANTE <- c("Tesista", "Ayudante de investigación",
                      "Práctica preprofesional", "Investigación formativa")

mod_datos_generales_server <- function(id, valores) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Valores que se aplican a una lista dependiente cuando su padre cambia (al cargar)
    pend <- reactiveValues()
    tomar_pend <- function(k) { v <- isolate(pend[[k]]); pend[[k]] <- NULL; v }

    opciones_seguras <- function(dep, v) {
      if (is.null(v) || !nzchar(v)) return(character(0))
      x <- tryCatch(dep$opciones(v), error = function(e) NULL)
      if (is.null(x)) character(0) else x
    }

    # ─────────────────────────────────────────────
    # LISTAS DEPENDIENTES (sin renderUI: el input existe siempre)
    # ─────────────────────────────────────────────
    lapply(DEPENDIENTES_DG, function(dep) {
      observeEvent(input[[dep$padre]], {
        ops <- opciones_seguras(dep, input[[dep$padre]])
        sel <- tomar_pend(dep$hijo)
        if (is.null(sel) || !sel %in% ops) sel <- ""
        updateSelectInput(session, dep$hijo, choices = c("Seleccione..." = "", ops), selected = sel)
      }, ignoreNULL = FALSE)
    })

    pnd_politicas <- function(e, o) {
      if (!nzchar(e %||% "") || !nzchar(o %||% "")) return(character(0))
      names(pnd_estructura[[e]][[o]]) %||% character(0)
    }
    pnd_metas <- function(e, o, p) {
      if (!nzchar(e %||% "") || !nzchar(o %||% "") || !nzchar(p %||% "")) return(character(0))
      pnd_estructura[[e]][[o]][[p]] %||% character(0)
    }

    observeEvent(input$pnd_objetivo, {
      ops <- pnd_politicas(input$pnd_eje, input$pnd_objetivo)
      sel <- tomar_pend("pnd_politica")
      if (is.null(sel) || !sel %in% ops) sel <- ""
      updateSelectInput(session, "pnd_politica", choices = c("Seleccione..." = "", ops), selected = sel)
    }, ignoreNULL = FALSE)

    observeEvent(input$pnd_politica, {
      ops <- pnd_metas(input$pnd_eje, input$pnd_objetivo, input$pnd_politica)
      sel <- tomar_pend("pnd_meta")
      if (is.null(sel) || !sel %in% ops) sel <- ""
      updateSelectInput(session, "pnd_meta", choices = c("Seleccione..." = "", ops), selected = sel)
    }, ignoreNULL = FALSE)

    # Departamento -> coordinador (Responsable)
    observeEvent(input$departamento, {
      v <- tomar_pend("responsable")
      if (is.null(v)) v <- coordinador_de(input$departamento)
      updateTextInput(session, "responsable", value = v)
    }, ignoreInit = TRUE)

    # Línea -> dominio sugerido
    observeEvent(input$linea_investigacion, {
      v <- tomar_pend("dominios")
      if (is.null(v)) v <- dominio_de_linea(input$linea_investigacion)
      if (length(v) == 0 || is.na(v)) v <- ""
      updateSelectInput(session, "dominios", selected = v)
    }, ignoreInit = TRUE)

    # CINE detallado -> código
    observeEvent(input$cine_campo_detallado, {
      v <- input$cine_campo_detallado
      updateTextInput(session, "cine_codigo_detallado",
                      value = if (nzchar(v %||% "")) codigo_cine(v) else "")
    }, ignoreInit = TRUE)

    # Carrera -> problemas sugeridos (listado anterior)
    observeEvent(input$carreras, {
      ops <- problemas_por_carrera[[normalizar(input$carreras %||% "")]]
      updateSelectInput(session, "problema_sugerido",
                        choices = c("—" = "", ops %||% character(0)), selected = "")
    }, ignoreNULL = FALSE)

    observeEvent(input$problema_sugerido, {
      req(nzchar(input$problema_sugerido))
      txt <- sub("^[0-9]+\\s*Problema\\s*[0-9]+:\\s*", "", input$problema_sugerido)
      updateTextAreaInput(session, "problema", value = txt)
    })

    # Fechas -> duración
    observeEvent(list(input$fecha_inicio, input$fecha_fin), {
      m <- meses_entre(input$fecha_inicio, input$fecha_fin)
      if (!is.na(m)) updateNumericInput(session, "duracion_meses", value = m)
    })

    output$aviso_duracion <- renderUI({
      m <- meses_entre(input$fecha_inicio, input$fecha_fin)
      dmax <- cfg("duracion", "maxima_meses")
      if (is.na(m))
        return(div(class = "alert alert-danger", "La fecha de fin debe ser posterior a la de inicio."))
      if (!is.null(dmax) && m > dmax)
        return(div(class = "alert alert-danger",
                   sprintf("La duración (%d meses) supera el máximo de las bases (%d meses).", m, dmax)))
      NULL
    })

    # ─── Avisos de las bases v6 (categoría, financiamiento, ranking) ───
    num <- function(x) { v <- suppressWarnings(as.numeric(x)); if (length(v) != 1 || is.na(v)) 0 else v }
    contraparte_total <- function() num(input$monto_financiamiento_externo) + num(input$monto_externo_valorado)

    output$aviso_categoria <- renderUI({
      l <- letra_categoria(input$categoria)
      if (!nzchar(l)) return(NULL)
      txt <- switch(l,
        A = "Requiere una contraparte pública o privada con aporte efectivo de al menos el 50 % del monto solicitado (Anexo 3: carta compromiso legalizada o certificado presupuestario). El convenio específico se firma en un máximo de 3 meses desde la aprobación; si no, el proyecto se cancela.",
        B = "Requiere cooperación con una universidad entre las 500 primeras del mundo o las 50 primeras de América Latina (QS, THE o ARWU). No exige contraparte ni convenio, pero sí carta compromiso del investigador o autoridad competente (Anexo 3) y evidencia de la posición en el ranking. Complete la pestaña Redes e Internacionalización.",
        C = "Reto empresarial: solo proyectos I+D+i que respondan a un problema real de una empresa u organización del sector productivo. Requiere contraparte de al menos el 50 % del monto solicitado y el Anexo 5. Complete la pestaña Empresa participante.",
        NULL)
      mods <- unlist(regla_categoria(input$categoria, "modalidades", default = list()))
      mal <- nzchar(input$modalidad %||% "") && length(mods) &&
        !codigo_modalidad(input$modalidad) %in% mods
      tagList(
        div(class = "alert alert-info", tags$strong(paste0("Categoría ", l, ": ")), txt),
        if (mal) div(class = "alert alert-danger",
                     sprintf("La Categoría %s solo admite proyectos %s.", l, paste(mods, collapse = ", ")))
      )
    })

    output$aviso_financiamiento <- renderUI({
      monto <- num(input$monto_financiamiento_uc)
      meses <- meses_entre(input$fecha_inicio, input$fecha_fin)
      tope <- tope_financiamiento(meses)
      msgs <- c()
      clase <- "alert alert-info"
      if (!is.null(tope)) {
        msgs <- c(msgs, sprintf("Tope para %s meses de ejecución: %s (USD %s por año, hasta USD %s por proyecto).",
                                if (is.na(meses)) "?" else meses, formato_usd(tope),
                                format(cfg("financiamiento", "monto_maximo_anual_usd", default = NA), big.mark = ".", decimal.mark = ","),
                                format(cfg("financiamiento", "monto_maximo_proyecto_usd", default = NA), big.mark = ".", decimal.mark = ",")))
        if (monto > tope) { clase <- "alert alert-danger"
          msgs <- c(msgs, sprintf("El monto solicitado (%s) supera el tope.", formato_usd(monto))) }
      }
      pct <- regla_categoria(input$categoria, "contraparte_min_pct")
      if (!is.null(pct) && monto > 0) {
        req_cp <- monto * pct / 100
        cp <- contraparte_total()
        if (cp < req_cp) clase <- "alert alert-danger"
        msgs <- c(msgs, sprintf("Contraparte requerida (%d %% del monto solicitado): %s. Registrada (monetaria + valorada): %s%s",
                                as.integer(pct), formato_usd(req_cp), formato_usd(cp),
                                if (cp < req_cp) " — INSUFICIENTE." else " — cumple."))
      }
      if (length(msgs) == 0) return(NULL)
      div(class = clase, tags$ul(lapply(msgs, tags$li)))
    })

    output$aviso_ranking <- renderUI({
      p <- puntaje_universidad_socia(input$univ_posicion_mundial, input$univ_posicion_latam,
                                     input$univ_norte_global, input$univ_idioma_no_espanol)
      if (is.na(posicion_valida(input$univ_posicion_mundial)) && is.na(posicion_valida(input$univ_posicion_latam)))
        return(div(class = "alert alert-warning", "Indique la posición de la universidad socia en el ranking."))
      div(class = if (p$elegible) "alert alert-success" else "alert alert-danger",
          if (p$elegible) "La posición declarada cumple el requisito de la Categoría B." else
            "La posición declarada NO cumple el requisito de la Categoría B (500 primeras del mundo o 50 primeras de América Latina).",
          tags$br(),
          sprintf("Puntaje referencial del criterio 4 (subcriterios a+b+c): %d de 17 (posición %d, Norte Global %d, idioma %d). El subcriterio d (hasta 3) lo asignan los pares.",
                  as.integer(p$total), as.integer(p$a), as.integer(p$b), as.integer(p$c)))
    })

    fecha_fin_defecto <- function() {
      ini <- as.Date(cfg("duracion", "fecha_inicio_sugerida", default = as.character(Sys.Date())))
      dmax <- cfg("duracion", "maxima_meses")
      if (is.null(dmax)) ini + 364 else seq(ini, by = paste(dmax, "months"), length.out = 2)[2] - 1
    }

    # ─────────────────────────────────────────────
    # MIEMBROS DEL EQUIPO (docentes internos, externos, estudiantes)
    # ─────────────────────────────────────────────
    equipo <- reactiveValues(interno = character(0), externo = character(0),
                             estudiante = character(0))
    contador <- 0
    observadores <- list()

    COLUMNAS_MIEMBRO <- list(
      interno = c("nombre", "cedula", "facultad", "carrera", "sede", "cargo",
                  "anexo_produccion", "proyectos_5anios"),
      externo = c("nombre", "cedula", "institucion", "pais", "tipo",
                  "publicaciones_issn", "libros_capitulos", "proyectos_5anios", "anexo_carta"),
      estudiante = c("nombre", "cedula", "nivel", "facultad", "carrera", "sede", "tipo")
    )
    CONTENEDOR <- c(interno = "internos_container", externo = "externos_container",
                    estudiante = "estudiantes_container")
    COLUMNA_EQUIPO <- c(interno = "ColaboresInternos", externo = "ColaboresExternos",
                        estudiante = "EstudiantesColaboradores")

    carreras_de <- function(f) if (nzchar(f %||% "") && f %in% names(carreras_por_facultad))
      carreras_por_facultad[[f]] else character(0)

    ui_miembro <- function(tipo, idx, v) {
      g <- function(k, d = "") {
        x <- v[[k]]
        if (is.null(x) || length(x) == 0 || is.na(x[1]) || !nzchar(x[1])) d else as.character(x[1])
      }
      i <- function(k) ns(paste0(idx, "_", k))
      cuerpo <- switch(tipo,
        interno = tagList(
          fluidRow(
            column(4, textInput(i("nombre"), "Apellidos y nombres:", value = g("nombre"))),
            column(2, textInput(i("cedula"), "Cédula:", value = g("cedula"))),
            column(3, selectInput(i("facultad"), "Facultad:", choices = sel_vacio(FACULTADES),
                                  selected = g("facultad"))),
            column(3, selectInput(i("carrera"), "Carrera:",
                                  choices = sel_vacio(carreras_de(g("facultad"))),
                                  selected = g("carrera")))
          ),
          fluidRow(
            column(3, selectInput(i("sede"), "Sede:", choices = SEDES, selected = g("sede", SEDES[1]))),
            column(3, selectInput(i("cargo"), "Cargo:",
                                  choices = c("Docente", "Docente - Investigador", "Técnico", "Administrativo"),
                                  selected = g("cargo", "Docente"))),
            column(3, textInput(i("anexo_produccion"), "Producción científica (referencia):",
                                value = g("anexo_produccion"))),
            column(3, textAreaInput(i("proyectos_5anios"), "Proyectos (últimos 5 años):",
                                    value = g("proyectos_5anios"), rows = 2))
          )),
        externo = tagList(
          fluidRow(
            column(4, textInput(i("nombre"), "Apellidos y nombres:", value = g("nombre"))),
            column(2, textInput(i("cedula"), "Cédula o pasaporte:", value = g("cedula"))),
            column(3, textInput(i("institucion"), "Institución:", value = g("institucion"))),
            column(3, textInput(i("pais"), "País:", value = g("pais")))
          ),
          fluidRow(
            column(3, textInput(i("tipo"), "Tipo de colaboración:", value = g("tipo"))),
            column(3, textAreaInput(i("publicaciones_issn"), "Publicaciones ISSN:",
                                    value = g("publicaciones_issn"), rows = 2)),
            column(3, textAreaInput(i("libros_capitulos"), "Libros y capítulos:",
                                    value = g("libros_capitulos"), rows = 2)),
            column(3, textAreaInput(i("proyectos_5anios"), "Proyectos (5 años):",
                                    value = g("proyectos_5anios"), rows = 2))
          ),
          fluidRow(column(6, textInput(i("anexo_carta"), "Carta de compromiso (referencia):",
                                       value = g("anexo_carta"))))),
        estudiante = {
          pos <- identical(g("nivel", "Pregrado"), "Posgrado")
          ops_car <- if (pos) PROGRAMAS_POSGRADO else carreras_de(g("facultad"))
          tagList(
            fluidRow(
              column(4, textInput(i("nombre"), "Apellidos y nombres:", value = g("nombre"))),
              column(2, textInput(i("cedula"), "Cédula:", value = g("cedula"))),
              column(3, selectInput(i("nivel"), "Nivel:", choices = c("Pregrado", "Posgrado"),
                                    selected = g("nivel", "Pregrado"))),
              column(3, selectInput(i("tipo"), "Tipo de participación:",
                                    choices = unique(c(TIPOS_ESTUDIANTE, g("tipo", TIPOS_ESTUDIANTE[1]))),
                                    selected = g("tipo", TIPOS_ESTUDIANTE[1])))
            ),
            fluidRow(
              column(4, selectInput(i("facultad"), "Facultad o unidad:", choices = sel_vacio(FACULTADES),
                                    selected = g("facultad"))),
              column(4, selectInput(i("carrera"), "Carrera o programa:",
                                    choices = sel_vacio(unique(c(ops_car, setdiff(g("carrera"), "")))),
                                    selected = g("carrera"))),
              column(4, selectInput(i("sede"), "Sede o extensión:", choices = SEDES,
                                    selected = g("sede", SEDES[1])))
            ))
        }
      )
      div(id = ns(idx), class = "miembro-equipo",
          style = "border:1px solid #ddd; padding:10px; margin-bottom:10px; border-radius:5px;",
          cuerpo,
          actionButton(ns(paste0(idx, "_eliminar")), "Eliminar", class = "btn-danger btn-sm",
                       icon = icon("times")))
    }

    agregar_miembro <- function(tipo, v = list()) {
      contador <<- contador + 1
      idx <- paste0(tipo, "_", contador)
      insertUI(selector = paste0("#", ns(CONTENEDOR[[tipo]])), where = "beforeEnd",
               ui = ui_miembro(tipo, idx, v), immediate = TRUE)
      equipo[[tipo]] <- c(isolate(equipo[[tipo]]), idx)

      actualizar_carrera <- function() {
        f <- input[[paste0(idx, "_facultad")]]
        ops <- if (tipo == "estudiante" && identical(input[[paste0(idx, "_nivel")]], "Posgrado"))
          PROGRAMAS_POSGRADO else carreras_de(f)
        actual <- isolate(input[[paste0(idx, "_carrera")]])
        updateSelectInput(session, paste0(idx, "_carrera"), choices = sel_vacio(ops),
                          selected = if (!is.null(actual) && actual %in% ops) actual else "")
      }
      obs <- list()
      if (tipo %in% c("interno", "estudiante"))
        obs[[length(obs) + 1]] <- observeEvent(input[[paste0(idx, "_facultad")]],
                                               actualizar_carrera(), ignoreInit = TRUE)
      if (tipo == "estudiante")
        obs[[length(obs) + 1]] <- observeEvent(input[[paste0(idx, "_nivel")]],
                                               actualizar_carrera(), ignoreInit = TRUE)
      obs[[length(obs) + 1]] <- observeEvent(input[[paste0(idx, "_eliminar")]], {
        quitar_miembro(tipo, idx)
        showNotification("Integrante eliminado.", type = "warning")
      }, ignoreInit = TRUE, once = TRUE)
      observadores[[idx]] <<- obs
      invisible(idx)
    }

    quitar_miembro <- function(tipo, idx) {
      removeUI(selector = paste0("#", ns(idx)), immediate = TRUE)
      equipo[[tipo]] <- setdiff(isolate(equipo[[tipo]]), idx)
      for (o in observadores[[idx]]) o$destroy()
      observadores[[idx]] <<- NULL
    }

    vaciar_equipo <- function() {
      for (tipo in names(CONTENEDOR))
        for (idx in isolate(equipo[[tipo]])) quitar_miembro(tipo, idx)
    }

    leer_miembros <- function(tipo) {
      ids <- equipo[[tipo]]
      if (length(ids) == 0) return(data.frame())
      filas <- lapply(ids, function(idx) {
        vals <- lapply(COLUMNAS_MIEMBRO[[tipo]], function(k) {
          x <- input[[paste0(idx, "_", k)]]
          if (is.null(x)) "" else as.character(x)
        })
        names(vals) <- COLUMNAS_MIEMBRO[[tipo]]
        as.data.frame(vals, stringsAsFactors = FALSE)
      })
      do.call(rbind, filas)
    }

    a_json <- function(df) if (nrow(df) == 0) "[]" else
      as.character(jsonlite::toJSON(df, auto_unbox = TRUE, force = TRUE))

    observeEvent(input$agregar_interno, agregar_miembro("interno"))
    observeEvent(input$agregar_externo, agregar_miembro("externo"))
    observeEvent(input$agregar_estudiante, agregar_miembro("estudiante"))

    # Reglas de conformación del equipo (config; null = sin regla)
    reglas_equipo <- function() {
      est <- leer_miembros("estudiante")
      # Bases v6, sección 4: el máximo se refiere a colaboradores DOCENTES DE LA INSTITUCIÓN
      n_doc <- length(equipo$interno)
      n_ext <- length(equipo$externo)
      n_ay  <- if (nrow(est)) sum(est$tipo == "Ayudante de investigación") else 0
      n_tes <- if (nrow(est)) sum(est$tipo == "Tesista") else 0
      avisos <- c()
      mx <- cfg("equipo", "max_docentes_colaboradores")
      if (!is.null(mx) && n_doc > mx)
        avisos <- c(avisos, sprintf("Hay %d docentes colaboradores; el máximo es %d.", n_doc, mx))
      ma <- cfg("equipo", "min_ayudantes")
      if (!is.null(ma) && n_ay < ma)
        avisos <- c(avisos, sprintf("Se requiere(n) al menos %d ayudante(s) de investigación.", ma))
      mt <- cfg("equipo", "min_tesistas")
      if (!is.null(mt) && n_tes < mt)
        avisos <- c(avisos, sprintf("Se requiere(n) al menos %d tesista(s).", mt))
      list(n_doc = n_doc, n_ext = n_ext, n_ay = n_ay, n_tes = n_tes, n_est = nrow(est), avisos = avisos)
    }

    output$resumen_equipo <- renderUI({
      r <- reglas_equipo()
      sin_reglas <- is.null(cfg("equipo", "max_docentes_colaboradores")) &&
        is.null(cfg("equipo", "min_ayudantes")) && is.null(cfg("equipo", "min_tesistas"))
      div(class = if (length(r$avisos)) "alert alert-warning" else "alert alert-info",
          tags$strong("Resumen del equipo: "),
          sprintf("1 director, %d docentes colaboradores de la UCACUE, %d investigadores externos, %d estudiantes (%d ayudantes, %d tesistas).",
                  r$n_doc, r$n_ext, r$n_est, r$n_ay, r$n_tes),
          if (sin_reglas) tags$div(tags$em("Reglas de conformación del equipo: pendientes de bases.")),
          if (length(r$avisos)) tags$ul(lapply(r$avisos, tags$li)))
    })

    # ─────────────────────────────────────────────
    # VALIDACIÓN
    # ─────────────────────────────────────────────
    vacio <- function(x) is.null(x) || length(x) == 0 || is.na(x[1]) ||
      !nzchar(trimws(as.character(x[1])))

    validar_secciones <- function() {
      req_txt <- function(id, nombre) if (vacio(input[[id]])) nombre else NULL
      g <- c(req_txt("titulo", "Título del proyecto"),
             req_txt("departamento", "Departamento de Investigación"),
             req_txt("responsable", "Coordinador del Departamento de Investigación"),
             req_txt("sede_proyecto", "Matriz, sede o extensión del proyecto"),
             req_txt("area", "Facultad o unidad"),
             req_txt("carreras", "Carrera"),
             req_txt("problema", "Problema de la carrera o del entorno"),
             req_txt("linea_investigacion", "Línea de investigación"),
             req_txt("sublinea_principal", "Sublínea de investigación"))
      if (length(CATEGORIAS) > 0) g <- c(g, req_txt("categoria", "Categoría del proyecto"))
      if (length(MODALIDADES) > 0) g <- c(g, req_txt("modalidad", "Tipo de proyecto (I+D, I+D+i, I+V)"))
      l_cat <- letra_categoria(input$categoria)
      mods <- unlist(regla_categoria(input$categoria, "modalidades", default = list()))
      if (nzchar(l_cat) && length(mods) && !vacio(input$modalidad) &&
          !codigo_modalidad(input$modalidad) %in% mods)
        g <- c(g, sprintf("La Categoría %s solo admite proyectos %s", l_cat, paste(mods, collapse = ", ")))
      if (identical(input$posgrado_ancla, "SI"))
        g <- c(g, req_txt("posgrado_programa", "Programa de posgrado"))
      if (identical(input$grupo_ancla, "SI")) g <- c(g, req_txt("sponsor", "Grupo de investigación"))
      if (identical(input$laboratorio_ancla, "SI")) g <- c(g, req_txt("laboratorio", "Laboratorio del CIITT"))
      if (vacio(input$sublinea_secundaria)) g <- c(g, "Sublínea secundaria (elija NO APLICA si no corresponde)")
      alc <- input$alcance_territorial %||% ""
      if (alc %in% c("PARROQUIAL", "CANTONAL", "PROVINCIAL")) g <- c(g, req_txt("provincia", "Provincia"))
      if (alc %in% c("PARROQUIAL", "CANTONAL")) g <- c(g, req_txt("canton", "Cantón"))
      if (alc == "PARROQUIAL") g <- c(g, req_txt("parroquia", "Parroquia"))
      if (alc == "INTERNACIONAL") g <- c(g, req_txt("paises", "País o países"))
      if (identical(input$nuevo, "Continuación"))
        g <- c(g, "Las bases (sección 5) no aceptan continuaciones: el proyecto debe ser inédito",
               req_txt("antecedente_tipo", "Tipo de proyecto previo (continuación)"),
               req_txt("antecedente_nombre", "Nombre o código del proyecto previo"),
               req_txt("antecedente_resultados", "Resultados del proyecto previo que se continúan"))
      if (vacio(input$fecha_inicio) || vacio(input$fecha_fin)) {
        g <- c(g, "Fechas de inicio y fin")
      } else {
        m <- meses_entre(input$fecha_inicio, input$fecha_fin)
        dmax <- cfg("duracion", "maxima_meses")
        if (is.na(m)) g <- c(g, "La fecha de fin debe ser posterior a la fecha de inicio")
        else if (!is.null(dmax) && m > dmax)
          g <- c(g, sprintf("La duración (%d meses) supera el máximo de %d meses", m, dmax))
      }

      e <- c(req_txt("director", "Director del proyecto"),
             req_txt("dir_cedula", "Cédula o pasaporte del director"))
      ced <- trimws(input$dir_cedula %||% "")
      if (nchar(ced) > 10)
        e <- c(e, "La cédula o pasaporte del director admite como máximo 10 caracteres")
      else if (grepl("^[0-9]{10}$", ced) && !cedula_valida(ced))
        e <- c(e, "La cédula del director no es válida (dígito verificador)")
      for (tipo in c("interno", "externo", "estudiante")) {
        df <- leer_miembros(tipo)
        if (nrow(df)) for (k in seq_len(nrow(df))) {
          if (!nzchar(trimws(df$nombre[k])))
            e <- c(e, "Hay un integrante del equipo sin nombre")
          if (tipo != "externo" && grepl("^[0-9]{10}$", df$cedula[k]) && !cedula_valida(df$cedula[k]))
            e <- c(e, sprintf("Cédula no válida: %s (%s)", df$cedula[k], df$nombre[k]))
        }
      }
      e <- c(e, reglas_equipo()$avisos)
      if (!isTRUE(input$dec_inhabilidades))
        e <- c(e, "Declaración de que el equipo no incurre en inhabilidades (sección 5)")

      a <- c()
      if (vacio(input$ods_meta)) a <- c(a, "Meta ODS")
      if (vacio(input$pnd_meta)) a <- c(a, "Meta del PND")
      if (vacio(input$pei_ooi)) a <- c(a, "Objetivo operativo del PEI (OOI)")
      if (vacio(input$pei_ei)) a <- c(a, "Estrategia institucional del PEI (EI)")

      ca <- c(req_txt("cine_campo_amplio", "Campo amplio CINE"),
              req_txt("cine_campo_detallado", "Campo detallado CINE"))
      mmax <- tope_financiamiento(meses_entre(input$fecha_inicio, input$fecha_fin))
      monto <- suppressWarnings(as.numeric(input$monto_financiamiento_uc))
      if (length(monto) != 1 || is.na(monto) || monto <= 0)
        ca <- c(ca, "Presupuesto solicitado a la UCACUE")
      else if (!is.null(mmax) && monto > mmax)
        ca <- c(ca, sprintf("El presupuesto solicitado (%s) supera el tope de %s (USD 20.000 por año de ejecución, hasta USD 40.000 por proyecto)",
                            formato_usd(monto), formato_usd(mmax)))
      pct <- regla_categoria(input$categoria, "contraparte_min_pct")
      if (!is.null(pct) && length(monto) == 1 && !is.na(monto) && monto > 0 &&
          contraparte_total() < monto * pct / 100)
        ca <- c(ca, sprintf("La contraparte (monetaria + valorada: %s) es menor al %d %% del monto solicitado (%s)",
                            formato_usd(contraparte_total()), as.integer(pct), formato_usd(monto * pct / 100)))
      if (identical(input$ceish_requiere, "SI") && vacio(input$ceish_estado))
        ca <- c(ca, "Estado del aval del CEISH (aprobado o solicitud en trámite)")
      max_aval <- cfg("textos", "max_palabras_aval_especial", default = 200)
      if (identical(input$aval_especial_requiere, "SI") && vacio(input$aval_especial_just))
        ca <- c(ca, "Justificación del aval especial u organismo de control")
      if (!vacio(input$aval_especial_just) && contar_palabras(input$aval_especial_just) > max_aval)
        ca <- c(ca, sprintf("La justificación del aval especial supera las %d palabras (%d)",
                            as.integer(max_aval), contar_palabras(input$aval_especial_just)))
      if (identical(input$convenio_asociado, "SI")) {
        ca <- c(ca, req_txt("convenio_nombre", "Nombre del convenio"))
        venc <- input$convenio_vencimiento
        if (vacio(venc)) ca <- c(ca, "Fecha de vencimiento del convenio")
        else if (!vacio(input$fecha_fin) && as.Date(venc) < as.Date(input$fecha_fin))
          ca <- c(ca, "El convenio vence antes de la fecha de fin del proyecto")
      }

      r <- c()
      es_b <- identical(regla_categoria(input$categoria, "requiere_universidad_ranking"), TRUE)
      if (es_b && !identical(input$univ_extranjera_tipo, "TOP100"))
        r <- c(r, "Categoría B: registre la universidad socia ubicada en un ranking admitido (Redes e Internacionalización)")
      if (identical(input$univ_extranjera_tipo, "TOP100")) {
        r <- c(r, req_txt("univ_top100", "Universidad socia"),
               req_txt("univ_pais", "País de la universidad socia"),
               req_txt("univ_ranking", "Ranking utilizado"),
               req_txt("univ_ranking_edicion", "Edición del ranking"))
        p <- puntaje_universidad_socia(input$univ_posicion_mundial, input$univ_posicion_latam,
                                       input$univ_norte_global, input$univ_idioma_no_espanol)
        if (is.na(posicion_valida(input$univ_posicion_mundial)) && is.na(posicion_valida(input$univ_posicion_latam)))
          r <- c(r, "Posición de la universidad socia en el ranking")
        else if (es_b && !p$elegible)
          r <- c(r, "La universidad socia no está entre las 500 primeras del mundo ni entre las 50 primeras de América Latina")
      }
      if (identical(input$univ_extranjera_tipo, "CONVENIO"))
        r <- c(r, req_txt("univ_convenio", "Universidad con convenio"))
      if (identical(input$red_nacional, "SI"))
        r <- c(r, req_txt("red_nacional_nombre", "Nombre de la red nacional"))
      if (identical(input$red_internacional, "SI"))
        r <- c(r, req_txt("red_internacional_nombre", "Nombre de la red internacional"))

      emp <- c()
      if (identical(regla_categoria(input$categoria, "requiere_empresa"), TRUE)) {
        emp <- c(req_txt("empresa_razon_social", "Empresa: razón social"),
                 req_txt("empresa_representante", "Empresa: representante legal"),
                 req_txt("empresa_necesidad", "Empresa: reto o problema del sector productivo"))
        if (num(input$empresa_aporte_monetario) + num(input$empresa_aporte_valorado) <= 0)
          emp <- c(emp, "Empresa: aporte monetario o valorado comprometido")
      }

      list(general = g, equipo = e, articulaciones = a, caracteristicas = ca, redes = r, empresa = emp)
    }

    # ─────────────────────────────────────────────
    # BOTONES "REVISAR" Y "LIMPIAR" POR PESTAÑA
    # ─────────────────────────────────────────────
    aviso_revision <- function(errs, ok) {
      if (length(errs)) showModal(modalDialog(title = "Revise estos campos",
                                              tags$ul(lapply(errs, tags$li)),
                                              easyClose = TRUE, footer = modalButton("Entendido")))
      else showNotification(paste(ok, "Presione 'Guardar Proyecto' para conservar los cambios."),
                            type = "message", duration = 5)
    }
    observeEvent(input$guardar_info_general,
                 aviso_revision(validar_secciones()$general, "Información General completa."))
    observeEvent(input$guardar_equipo,
                 aviso_revision(validar_secciones()$equipo, "Equipo completo."))
    observeEvent(input$guardar_articulaciones,
                 aviso_revision(validar_secciones()$articulaciones, "Articulaciones completas."))
    observeEvent(input$guardar_caracteristicas,
                 aviso_revision(validar_secciones()$caracteristicas, "Características completas."))
    observeEvent(input$guardar_internacionalizacion,
                 aviso_revision(validar_secciones()$redes, "Redes registradas."))

    confirmar_limpieza <- function(boton, texto) {
      showModal(modalDialog(title = "Confirmar limpieza", texto,
                            footer = tagList(actionButton(ns(boton), "Sí, limpiar", class = "btn-danger"),
                                             modalButton("Cancelar"))))
    }
    observeEvent(input$limpiar_info_general,
                 confirmar_limpieza("ok_limpiar_general", "¿Limpiar Información General?"))
    observeEvent(input$limpiar_equipo,
                 confirmar_limpieza("ok_limpiar_equipo", "¿Limpiar el Equipo del Proyecto?"))
    observeEvent(input$limpiar_articulaciones,
                 confirmar_limpieza("ok_limpiar_artic", "¿Limpiar Articulaciones?"))
    observeEvent(input$limpiar_caracteristicas,
                 confirmar_limpieza("ok_limpiar_caract", "¿Limpiar Características?"))
    observeEvent(input$limpiar_internacionalizacion,
                 confirmar_limpieza("ok_limpiar_redes", "¿Limpiar Redes e Internacionalización?"))

    campos_de <- function(ids) Filter(function(cp) cp$id %in% ids, c(CAMPOS_DG, PADRES_DG))

    observeEvent(input$ok_limpiar_general, {
      escribir_campos(session, campos_de(c(
        "convocatoria", "titulo", "tipo", "categoria", "modalidad", "departamento", "responsable",
        "sede_proyecto", "area", "posgrado_ancla", "posgrado_tipo", "problema", "grupo_ancla",
        "sponsor", "laboratorio_ancla", "laboratorio", "linea_investigacion", "dominios", "sector",
        "parroquia", "ubicacion", "nuevo", "fecha_inicio", "duracion_meses", "alcance_territorial",
        "provincia", "canton", "paises", "antecedente_tipo", "antecedente_nombre", "antecedente_anio",
        "antecedente_resultados")))
      updateDateInput(session, "fecha_fin", value = fecha_fin_defecto())
      removeModal(); showNotification("Información General limpiada.", type = "warning")
    })
    observeEvent(input$ok_limpiar_equipo, {
      escribir_campos(session, Filter(function(cp) grepl("^dir", cp$id), c(CAMPOS_DG, PADRES_DG)))
      vaciar_equipo()
      removeModal(); showNotification("Equipo limpiado.", type = "warning")
    })
    observeEvent(input$ok_limpiar_artic, {
      escribir_campos(session, campos_de(c("ods_objetivo", "pnd_eje", "pei_eje", "pei_objetivo", "pei_ooi")))
      removeModal(); showNotification("Articulaciones limpiadas.", type = "warning")
    })
    observeEvent(input$ok_limpiar_caract, {
      escribir_campos(session, campos_de(c(
        "analisis_ambiental", "analisis_ambiental_just", "creacion_memoria_conocimiento",
        "creacion_memoria_just", "cine_campo_amplio", "cine_codigo_detallado",
        "monto_financiamiento_uc", "monto_financiamiento_externo", "monto_externo_valorado",
        "origen_fondos_uc", "parametro_cumplimiento", "convenio_asociado", "convenio_nombre",
        "contraparte_legalizada_nombres", "contraparte_legalizada_anexo", "beneficiarios_directos",
        "beneficiarios_indirectos", "descripcion_id", "descripcion_idi",
        "ceish_requiere", "ceish_estado", "ceish_comite",
        "aval_especial_requiere", "aval_especial_just")))
      removeModal(); showNotification("Características limpiadas.", type = "warning")
    })
    observeEvent(input$ok_limpiar_redes, {
      escribir_campos(session, Filter(function(cp) grepl("^(red_|cooperacion|univ_)", cp$id), CAMPOS_DG))
      removeModal(); showNotification("Redes limpiadas.", type = "warning")
    })

    # ─────────────────────────────────────────────
    # INTERFAZ PARA EL MÓDULO DE REGISTRO
    # ─────────────────────────────────────────────
    recolectar <- function() {
      isolate({
        out <- leer_campos(input, c(CAMPOS_DG, PADRES_DG))
        for (dep in DEPENDIENTES_DG) out[[dep$columna]] <- input[[dep$hijo]] %||% ""
        out$PND_Politica1 <- input$pnd_politica %||% ""
        out$PND_Meta1     <- input$pnd_meta %||% ""
        if (!identical(input$posgrado_ancla, "SI")) { out$PosgradoTipo <- ""; out$PosgradoPrograma <- "" }
        if (!identical(input$grupo_ancla, "SI")) out$Sponsor <- "No Aplica"
        if (!identical(input$laboratorio_ancla, "SI")) out$Laboratorio <- "No Aplica"
        out$CINE_CodigoAmplio <- codigo_cine(out$CINE_CampoAmplio %||% "")
        alc <- out$AlcanceTerritorial %||% ""
        if (!alc %in% c("PARROQUIAL", "CANTONAL", "PROVINCIAL")) out$Provincia <- ""
        if (!alc %in% c("PARROQUIAL", "CANTONAL")) { out$Canton <- ""; out$Sector <- "No Aplica" }
        if (alc != "PARROQUIAL") out$Parroquia <- ""
        if (!alc %in% c("INSTITUCIONAL", "PARROQUIAL")) out$Ubicacion <- ""
        if (alc != "INTERNACIONAL") out$Paises <- ""
        if (!identical(out$Nuevo, "Continuación")) {
          out$AntecedenteTipo <- ""; out$AntecedenteNombre <- ""; out$AntecedenteAnio <- NA
          out$AntecedenteResultados <- ""
        }
        for (tipo in names(COLUMNA_EQUIPO)) out[[COLUMNA_EQUIPO[[tipo]]]] <- a_json(leer_miembros(tipo))
        out
      })
    }

    cargar <- function(p) {
      isolate({
        txt <- function(col) as.character(valor_col(p, col, ""))
        # 1) Listas dependientes. Si el padre cambia, el valor queda pendiente y lo aplica
        #    el observador del padre; si no cambia, se aplica directamente.
        for (dep in DEPENDIENTES_DG) {
          padre_nuevo <- txt(columna_de(dep$padre))
          hijo_nuevo  <- txt(dep$columna)
          if (!identical(input[[dep$padre]] %||% "", padre_nuevo)) {
            pend[[dep$hijo]] <- hijo_nuevo
          } else {
            updateSelectInput(session, dep$hijo,
                              choices = c("Seleccione..." = "", opciones_seguras(dep, padre_nuevo)),
                              selected = hijo_nuevo)
          }
        }
        e <- txt("PND_Eje"); o <- txt("PND_Objetivo1"); pol <- txt("PND_Politica1")
        if (!identical(input$pnd_objetivo %||% "", o) || !identical(input$pnd_eje %||% "", e)) {
          pend$pnd_politica <- pol
        } else {
          updateSelectInput(session, "pnd_politica", choices = c("Seleccione..." = "", pnd_politicas(e, o)),
                            selected = pol)
        }
        if (!identical(input$pnd_politica %||% "", pol) || !identical(input$pnd_objetivo %||% "", o)) {
          pend$pnd_meta <- txt("PND_Meta1")
        } else {
          updateSelectInput(session, "pnd_meta", choices = c("Seleccione..." = "", pnd_metas(e, o, pol)),
                            selected = txt("PND_Meta1"))
        }
        if (!identical(input$departamento %||% "", txt("Departamento"))) pend$responsable <- txt("Responsable")
        if (!identical(input$linea_investigacion %||% "", txt("LineaInvestigacion"))) pend$dominios <- txt("Dominios")
        # 2) Campos simples y listas padre
        escribir_campos(session, c(CAMPOS_DG, PADRES_DG), p)
        u <- txt("UnivTop100")
        updateSelectizeInput(session, "univ_top100", choices = sel_vacio(unique(c(UNIV_TOP100, setdiff(u, "")))),
                             selected = u)
        if (!nzchar(txt("FechaFin"))) updateDateInput(session, "fecha_fin", value = fecha_fin_defecto())
        # 3) Equipo
        vaciar_equipo()
        for (tipo in names(COLUMNA_EQUIPO)) {
          df <- json_a_df(valor_col(p, COLUMNA_EQUIPO[[tipo]], "[]"))
          if (nrow(df)) for (k in seq_len(nrow(df))) agregar_miembro(tipo, as.list(df[k, , drop = FALSE]))
        }
      })
    }

    limpiar <- function() {
      isolate({
        for (k in names(reactiveValuesToList(pend))) pend[[k]] <- NULL
        escribir_campos(session, c(CAMPOS_DG, PADRES_DG))
        updateDateInput(session, "fecha_fin", value = fecha_fin_defecto())
        updateDateInput(session, "convenio_vencimiento", value = character(0))
        updateSelectInput(session, "problema_sugerido", selected = "")
        vaciar_equipo()
      })
    }

    # Contador de palabras de la justificación del aval especial (máx. 200)
    output$contador_aval_especial <- renderUI({
      max_aval <- cfg("textos", "max_palabras_aval_especial", default = 200)
      n <- contar_palabras(input$aval_especial_just %||% "")
      tags$small(style = paste0("color:", if (n > max_aval) "#dc3545" else "#6c757d", ";"),
                 sprintf("%d / %d palabras", n, as.integer(max_aval)))
    })

    validar <- function() {
      v <- isolate(validar_secciones())
      c(v$general, v$equipo, v$articulaciones, v$caracteristicas, v$redes, v$empresa)
    }

    list(recolectar = recolectar, cargar = cargar, limpiar = limpiar, validar = validar,
         titulo = reactive(input$titulo), equipo = equipo,
         categoria = reactive(input$categoria %||% ""),
         ceish = reactive(identical(input$ceish_requiere, "SI")),
         aval_especial = reactive(identical(input$aval_especial_requiere, "SI")),
         laboratorio = reactive(identical(input$laboratorio_ancla, "SI")))
  })
}
