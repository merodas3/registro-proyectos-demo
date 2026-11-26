# ============================================================
# MÓDULO: Detalle Presupuesto Interno (Server) — sub-pestaña 4.1
# ============================================================
mod_ppto_interno_server <- function(id, valores) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # ─────────────────────────────────────────────
    # CONTADORES E IDs PARA CADA RUBRO
    # ─────────────────────────────────────────────
    td_ids  <- reactiveVal(c()); td_counter  <- reactiveVal(0)
    th_ids  <- reactiveVal(c()); th_counter  <- reactiveVal(0)
    ss_ids  <- reactiveVal(c()); ss_counter  <- reactiveVal(0)
    ps_ids  <- reactiveVal(c()); ps_counter  <- reactiveVal(0)
    cap_ids <- reactiveVal(c()); cap_counter <- reactiveVal(0)
    eq_ids  <- reactiveVal(c()); eq_counter  <- reactiveVal(0)
    rb_ids  <- reactiveVal(c()); rb_counter  <- reactiveVal(0)
    ms_ids  <- reactiveVal(c()); ms_counter  <- reactiveVal(0)
    pe_ids  <- reactiveVal(c()); pe_counter  <- reactiveVal(0)
    ot_ids  <- reactiveVal(c()); ot_counter  <- reactiveVal(0)
    pi_ids  <- reactiveVal(c()); pi_counter  <- reactiveVal(0)   # 10. Propiedad intelectual (bases v6)
    
    # ─────────────────────────────────────────────
    # 1A. TALENTO HUMANO DOCENTE (horas asignadas, aporte valorado)
    # ─────────────────────────────────────────────
    observeEvent(input$agregar_td_interno, {
      td_counter(td_counter() + 1)
      id_td <- paste0("td_", td_counter())
      td_ids(c(td_ids(), id_td))
      insertUI(
        selector = paste0("#", ns("td_container_interno")), where = "beforeEnd",
        ui = div(
          id = ns(id_td),
          style = "border:1px solid #ddd; padding:10px; margin-bottom:10px; border-radius:5px; background:#fff;",
          fluidRow(
            column(1, tags$strong(paste0("N° ", td_counter()))),
            column(3, textInput(ns(paste0(id_td, "_docente")), "DOCENTE", placeholder = "Apellidos y nombres")),
            column(3, textInput(ns(paste0(id_td, "_funcion")), "FUNCIÓN EN EL PROYECTO")),
            column(2, numericInput(ns(paste0(id_td, "_horas")), "HORAS TOTALES ASIGNADAS",
                                   value = 0, min = 0, step = 1)),
            column(2, numericInput(ns(paste0(id_td, "_costo_hora")), "COSTO HORA ($)",
                                   value = 0, min = 0, step = 0.01)),
            column(1, actionButton(ns(paste0(id_td, "_eliminar")), "",
                                   class = "btn-danger btn-sm", icon = icon("times")))
          )
        )
      )
      local({
        my_id <- id_td
        observeEvent(input[[paste0(my_id, "_eliminar")]], {
          removeUI(selector = paste0("#", ns(my_id)))
          td_ids(setdiff(td_ids(), my_id))
        }, ignoreInit = TRUE)
      })
    })

    total_td <- reactive({
      total <- 0
      for (id_x in td_ids())
        total <- total + (input[[paste0(id_x, "_horas")]] %||% 0) * (input[[paste0(id_x, "_costo_hora")]] %||% 0)
      total
    })
    output$subtotal_td_interno <- renderUI({
      tags$span(paste0("$ ", format(round(total_td(), 2), nsmall = 2, big.mark = ",")))
    })

    # ─────────────────────────────────────────────
    # 1B. TALENTO HUMANO - CONTRATACIONES
    # ─────────────────────────────────────────────
    observeEvent(input$agregar_th_interno, {
      id_th <- paste0("th_", th_counter() + 1)
      th_counter(th_counter() + 1)
      th_ids(c(th_ids(), id_th))
      
      insertUI(
        selector = paste0("#", ns("th_container_interno")),
        where = "beforeEnd",
        ui = div(
          id = ns(id_th),
          style = "border:1px solid #ddd; padding:10px; margin-bottom:10px; border-radius:5px; background:#fff;",
          fluidRow(
            column(1, tags$strong(paste0("N° ", th_counter()))),
            column(3, textInput(ns(paste0(id_th, "_nombre")), "NOMBRE",
                                placeholder = "Nombre del técnico")),
            column(3, textInput(ns(paste0(id_th, "_funcion")), "FUNCIÓN",
                                placeholder = "Funciones específicas")),
            column(1, numericInput(ns(paste0(id_th, "_tiempo")), "MESES",
                                   value = 1, min = 1, max = 6)),
            column(2, numericInput(ns(paste0(id_th, "_costo_mensual")),
                                   "COSTO MENSUAL ($)",
                                   value = 0, min = 0, step = 0.01)),
            column(1, uiOutput(ns(paste0(id_th, "_costo_total_ui")))),
            column(1, actionButton(ns(paste0(id_th, "_eliminar")), "",
                                   class = "btn-danger btn-sm", icon = icon("times")))
          )
        )
      )
      
      local({
        my_id <- id_th
        output[[paste0(my_id, "_costo_total_ui")]] <- renderUI({
          total <- (input[[paste0(my_id, "_tiempo")]] %||% 0) *
            (input[[paste0(my_id, "_costo_mensual")]] %||% 0)
          tags$div(style = "margin-top:25px;font-weight:bold;font-size:12px;",
                   paste0("$ ", format(round(total, 2), nsmall = 2)))
        })
        observeEvent(input[[paste0(my_id, "_eliminar")]], {
          removeUI(selector = paste0("#", ns(my_id)))
          th_ids(setdiff(th_ids(), my_id))
        })
      })
    })
    
    output$subtotal_th_interno <- renderUI({
      total <- 0
      for (id_x in th_ids()) {
        t <- input[[paste0(id_x, "_tiempo")]] %||% 0
        c <- input[[paste0(id_x, "_costo_mensual")]] %||% 0
        total <- total + (t * c)
      }
      tags$span(paste0("$ ", format(round(total, 2), nsmall = 2, big.mark = ",")))
    })
    
    # ─────────────────────────────────────────────
    # 2. SUBCONTRATOS Y SERVICIOS
    # ─────────────────────────────────────────────
    observeEvent(input$agregar_ss_interno, {
      id_ss <- paste0("ss_", ss_counter() + 1)
      ss_counter(ss_counter() + 1)
      ss_ids(c(ss_ids(), id_ss))
      
      insertUI(
        selector = paste0("#", ns("ss_container_interno")),
        where = "beforeEnd",
        ui = div(
          id = ns(id_ss),
          style = "border:1px solid #ddd; padding:10px; margin-bottom:10px; border-radius:5px; background:#fff;",
          fluidRow(
            column(1, tags$strong(paste0("N° ", ss_counter()))),
            column(3, textInput(ns(paste0(id_ss, "_actividad")), "ACTIVIDAD",
                                placeholder = "Actividad")),
            column(3, textInput(ns(paste0(id_ss, "_descripcion")), "DESCRIPCIÓN",
                                placeholder = "Descripción")),
            column(2, textInput(ns(paste0(id_ss, "_tipo")), "TIPO",
                                placeholder = "Tipo")),
            column(2, numericInput(ns(paste0(id_ss, "_precio")),
                                   "PRECIO (USD)", value = 0, min = 0, step = 0.01)),
            column(1, actionButton(ns(paste0(id_ss, "_eliminar")), "",
                                   class = "btn-danger btn-sm", icon = icon("times")))
          )
        )
      )
      
      local({
        my_id <- id_ss
        observeEvent(input[[paste0(my_id, "_eliminar")]], {
          removeUI(selector = paste0("#", ns(my_id)))
          ss_ids(setdiff(ss_ids(), my_id))
        })
      })
    })
    
    output$subtotal_ss_interno <- renderUI({
      total <- 0
      for (id_x in ss_ids()) {
        v <- input[[paste0(id_x, "_precio")]]
        if (!is.null(v) && length(v) > 0 && !is.na(v)) total <- total + v
      }
      tags$span(paste0("$ ", format(round(total, 2), nsmall = 2, big.mark = ",")))
    })
    
    # ─────────────────────────────────────────────
    # 3. PASAJES Y SUBSISTENCIAS
    # ─────────────────────────────────────────────
    observeEvent(input$agregar_ps_interno, {
      id_ps <- paste0("ps_", ps_counter() + 1)
      ps_counter(ps_counter() + 1)
      ps_ids(c(ps_ids(), id_ps))
      
      insertUI(
        selector = paste0("#", ns("ps_container_interno")),
        where = "beforeEnd",
        ui = div(
          id = ns(id_ps),
          style = "border:1px solid #ddd; padding:10px; margin-bottom:10px; border-radius:5px; background:#fff;",
          fluidRow(
            column(1, tags$strong(paste0("N° ", ps_counter()))),
            column(2, textInput(ns(paste0(id_ps, "_actividad")), "ACTIVIDAD",
                                placeholder = "Actividad")),
            column(3, textInput(ns(paste0(id_ps, "_nombre")), "NOMBRE DE LAS PERSONAS",
                                placeholder = "Nombres")),
            column(1, numericInput(ns(paste0(id_ps, "_duracion")), "DÍAS",
                                   value = 1, min = 1)),
            column(2, textInput(ns(paste0(id_ps, "_lugar")), "LUGAR",
                                placeholder = "Lugar")),
            column(2, numericInput(ns(paste0(id_ps, "_costo")), "COSTO (USD)",
                                   value = 0, min = 0, step = 0.01)),
            column(1, actionButton(ns(paste0(id_ps, "_eliminar")), "",
                                   class = "btn-danger btn-sm", icon = icon("times")))
          )
        )
      )
      
      local({
        my_id <- id_ps
        observeEvent(input[[paste0(my_id, "_eliminar")]], {
          removeUI(selector = paste0("#", ns(my_id)))
          ps_ids(setdiff(ps_ids(), my_id))
        })
      })
    })
    
    output$subtotal_ps_interno <- renderUI({
      total <- 0
      for (id_x in ps_ids()) {
        total <- total + (input[[paste0(id_x, "_costo")]] %||% 0)
      }
      tags$span(paste0("$ ", format(round(total, 2), nsmall = 2, big.mark = ",")))
    })
    
    # ─────────────────────────────────────────────
    # 4. CAPACITACIONES
    # ─────────────────────────────────────────────
    observeEvent(input$agregar_cap_interno, {
      id_cap <- paste0("cap_", cap_counter() + 1)
      cap_counter(cap_counter() + 1)
      cap_ids(c(cap_ids(), id_cap))
      
      insertUI(
        selector = paste0("#", ns("cap_container_interno")),
        where = "beforeEnd",
        ui = div(
          id = ns(id_cap),
          style = "border:1px solid #ddd; padding:10px; margin-bottom:10px; border-radius:5px; background:#fff;",
          fluidRow(
            column(1, tags$strong(paste0("N° ", cap_counter()))),
            column(3, textInput(ns(paste0(id_cap, "_capacitacion")), "CAPACITACIÓN",
                                placeholder = "Nombre de la capacitación")),
            column(3, textInput(ns(paste0(id_cap, "_asistente")), "ASISTENTE",
                                placeholder = "Nombres")),
            column(1, numericInput(ns(paste0(id_cap, "_duracion")), "DÍAS",
                                   value = 1, min = 1)),
            column(2, textInput(ns(paste0(id_cap, "_lugar")), "LUGAR",
                                placeholder = "Lugar")),
            column(1, numericInput(ns(paste0(id_cap, "_costo")), "COSTO ($)",
                                   value = 0, min = 0, step = 0.01)),
            column(1, actionButton(ns(paste0(id_cap, "_eliminar")), "",
                                   class = "btn-danger btn-sm", icon = icon("times")))
          )
        )
      )
      
      local({
        my_id <- id_cap
        observeEvent(input[[paste0(my_id, "_eliminar")]], {
          removeUI(selector = paste0("#", ns(my_id)))
          cap_ids(setdiff(cap_ids(), my_id))
        })
      })
    })
    
    output$subtotal_cap_interno <- renderUI({
      total <- 0
      for (id_x in cap_ids()) {
        total <- total + (input[[paste0(id_x, "_costo")]] %||% 0)
      }
      tags$span(paste0("$ ", format(round(total, 2), nsmall = 2, big.mark = ",")))
    })
    
    # ─────────────────────────────────────────────
    # 5. EQUIPOS
    # ─────────────────────────────────────────────
    observeEvent(input$agregar_eq_interno, {
      id_eq <- paste0("eq_", eq_counter() + 1)
      eq_counter(eq_counter() + 1)
      eq_ids(c(eq_ids(), id_eq))
      
      insertUI(
        selector = paste0("#", ns("eq_container_interno")),
        where = "beforeEnd",
        ui = div(
          id = ns(id_eq),
          style = "border:1px solid #ddd; padding:10px; margin-bottom:10px; border-radius:5px; background:#fff;",
          fluidRow(
            column(1, tags$strong(paste0("N° ", eq_counter()))),
            column(3, textInput(ns(paste0(id_eq, "_equipo")), "EQUIPO",
                                placeholder = "Nombre del equipo")),
            column(3, textInput(ns(paste0(id_eq, "_descripcion")), "DESCRIPCIÓN",
                                placeholder = "Descripción")),
            column(1, numericInput(ns(paste0(id_eq, "_cantidad")), "CANT.",
                                   value = 1, min = 1)),
            column(2, numericInput(ns(paste0(id_eq, "_precio")), "PRECIO (USD)",
                                   value = 0, min = 0, step = 0.01)),
            column(1, uiOutput(ns(paste0(id_eq, "_costo_total_ui")))),
            column(1, actionButton(ns(paste0(id_eq, "_eliminar")), "",
                                   class = "btn-danger btn-sm", icon = icon("times")))
          )
        )
      )
      
      local({
        my_id <- id_eq
        output[[paste0(my_id, "_costo_total_ui")]] <- renderUI({
          total <- (input[[paste0(my_id, "_cantidad")]] %||% 0) *
            (input[[paste0(my_id, "_precio")]] %||% 0)
          tags$div(style = "margin-top:25px;font-weight:bold;font-size:12px;",
                   paste0("$ ", format(round(total, 2), nsmall = 2)))
        })
        observeEvent(input[[paste0(my_id, "_eliminar")]], {
          removeUI(selector = paste0("#", ns(my_id)))
          eq_ids(setdiff(eq_ids(), my_id))
        })
      })
    })
    
    output$subtotal_eq_interno <- renderUI({
      total <- 0
      for (id_x in eq_ids()) {
        cant <- input[[paste0(id_x, "_cantidad")]] %||% 0
        prec <- input[[paste0(id_x, "_precio")]] %||% 0
        total <- total + (cant * prec)
      }
      tags$span(paste0("$ ", format(round(total, 2), nsmall = 2, big.mark = ",")))
    })
    
    # ─────────────────────────────────────────────
    # 6. RECURSOS BIBLIOGRÁFICOS - SOFTWARE
    # ─────────────────────────────────────────────
    observeEvent(input$agregar_rb_interno, {
      id_rb <- paste0("rb_", rb_counter() + 1)
      rb_counter(rb_counter() + 1)
      rb_ids(c(rb_ids(), id_rb))
      
      insertUI(
        selector = paste0("#", ns("rb_container_interno")),
        where = "beforeEnd",
        ui = div(
          id = ns(id_rb),
          style = "border:1px solid #ddd; padding:10px; margin-bottom:10px; border-radius:5px; background:#fff;",
          fluidRow(
            column(1, tags$strong(paste0("N° ", rb_counter()))),
            column(3, textInput(ns(paste0(id_rb, "_nombre")),
                                "LIBROS / REVISTAS / BASES DE DATOS-SOFTWARE",
                                placeholder = "Nombre")),
            column(3, textInput(ns(paste0(id_rb, "_descripcion")),
                                "DESCRIPCIÓN",
                                placeholder = "Descripción")),
            column(1, numericInput(ns(paste0(id_rb, "_cantidad")), "CANT.",
                                   value = 1, min = 1)),
            column(2, numericInput(ns(paste0(id_rb, "_precio")), "PRECIO (USD)",
                                   value = 0, min = 0, step = 0.01)),
            column(1, uiOutput(ns(paste0(id_rb, "_costo_total_ui")))),
            column(1, actionButton(ns(paste0(id_rb, "_eliminar")), "",
                                   class = "btn-danger btn-sm", icon = icon("times")))
          )
        )
      )
      
      local({
        my_id <- id_rb
        output[[paste0(my_id, "_costo_total_ui")]] <- renderUI({
          total <- (input[[paste0(my_id, "_cantidad")]] %||% 0) *
            (input[[paste0(my_id, "_precio")]] %||% 0)
          tags$div(style = "margin-top:25px;font-weight:bold;font-size:12px;",
                   paste0("$ ", format(round(total, 2), nsmall = 2)))
        })
        observeEvent(input[[paste0(my_id, "_eliminar")]], {
          removeUI(selector = paste0("#", ns(my_id)))
          rb_ids(setdiff(rb_ids(), my_id))
        })
      })
    })
    
    output$subtotal_rb_interno <- renderUI({
      total <- 0
      for (id_x in rb_ids()) {
        cant <- input[[paste0(id_x, "_cantidad")]] %||% 0
        prec <- input[[paste0(id_x, "_precio")]] %||% 0
        total <- total + (cant * prec)
      }
      tags$span(paste0("$ ", format(round(total, 2), nsmall = 2, big.mark = ",")))
    })
    
    # ─────────────────────────────────────────────
    # 7. MATERIALES Y SUMINISTROS
    # ─────────────────────────────────────────────
    observeEvent(input$agregar_ms_interno, {
      id_ms <- paste0("ms_", ms_counter() + 1)
      ms_counter(ms_counter() + 1)
      ms_ids(c(ms_ids(), id_ms))
      
      insertUI(
        selector = paste0("#", ns("ms_container_interno")),
        where = "beforeEnd",
        ui = div(
          id = ns(id_ms),
          style = "border:1px solid #ddd; padding:10px; margin-bottom:10px; border-radius:5px; background:#fff;",
          fluidRow(
            column(1, tags$strong(paste0("N° ", ms_counter()))),
            column(4, textInput(ns(paste0(id_ms, "_material")),
                                "MATERIAL / SUMINISTRO",
                                placeholder = "Nombre")),
            column(2, numericInput(ns(paste0(id_ms, "_cantidad")), "CANTIDAD",
                                   value = 1, min = 1)),
            column(2, numericInput(ns(paste0(id_ms, "_precio")), "PRECIO (USD)",
                                   value = 0, min = 0, step = 0.01)),
            column(2, uiOutput(ns(paste0(id_ms, "_costo_total_ui")))),
            column(1, actionButton(ns(paste0(id_ms, "_eliminar")), "",
                                   class = "btn-danger btn-sm", icon = icon("times")))
          )
        )
      )
      
      local({
        my_id <- id_ms
        output[[paste0(my_id, "_costo_total_ui")]] <- renderUI({
          total <- (input[[paste0(my_id, "_cantidad")]] %||% 0) *
            (input[[paste0(my_id, "_precio")]] %||% 0)
          tags$div(style = "margin-top:25px;font-weight:bold;",
                   paste0("$ ", format(round(total, 2), nsmall = 2)))
        })
        observeEvent(input[[paste0(my_id, "_eliminar")]], {
          removeUI(selector = paste0("#", ns(my_id)))
          ms_ids(setdiff(ms_ids(), my_id))
        })
      })
    })
    
    output$subtotal_ms_interno <- renderUI({
      total <- 0
      for (id_x in ms_ids()) {
        cant <- input[[paste0(id_x, "_cantidad")]] %||% 0
        prec <- input[[paste0(id_x, "_precio")]] %||% 0
        total <- total + (cant * prec)
      }
      tags$span(paste0("$ ", format(round(total, 2), nsmall = 2, big.mark = ",")))
    })
    
    # ─────────────────────────────────────────────
    # 8. PUBLICACIONES Y EVENTOS
    # ─────────────────────────────────────────────
    observeEvent(input$agregar_pe_interno, {
      id_pe <- paste0("pe_", pe_counter() + 1)
      pe_counter(pe_counter() + 1)
      pe_ids(c(pe_ids(), id_pe))
      
      insertUI(
        selector = paste0("#", ns("pe_container_interno")),
        where = "beforeEnd",
        ui = div(
          id = ns(id_pe),
          style = "border:1px solid #ddd; padding:10px; margin-bottom:10px; border-radius:5px; background:#fff;",
          fluidRow(
            column(1, tags$strong(paste0("N° ", pe_counter()))),
            column(3, textInput(ns(paste0(id_pe, "_revista")),
                                "NOMBRE DE LA REVISTA",
                                placeholder = "Revista")),
            column(3, textInput(ns(paste0(id_pe, "_base_datos")),
                                "BASE DE DATOS",
                                placeholder = "Ej: Scopus")),
            column(2, selectInput(ns(paste0(id_pe, "_cuartil")), "CUARTIL",
                                  choices = c("Q1","Q2"))),
            column(2, numericInput(ns(paste0(id_pe, "_precio")), "PRECIO (USD)",
                                   value = 0, min = 0, step = 0.01)),
            column(1, actionButton(ns(paste0(id_pe, "_eliminar")), "",
                                   class = "btn-danger btn-sm", icon = icon("times")))
          )
        )
      )
      
      local({
        my_id <- id_pe
        observeEvent(input[[paste0(my_id, "_eliminar")]], {
          removeUI(selector = paste0("#", ns(my_id)))
          pe_ids(setdiff(pe_ids(), my_id))
        })
      })
    })
    
    output$subtotal_pe_interno <- renderUI({
      total <- 0
      for (id_x in pe_ids()) {
        total <- total + (input[[paste0(id_x, "_precio")]] %||% 0)
      }
      tags$span(paste0("$ ", format(round(total, 2), nsmall = 2, big.mark = ",")))
    })
    
    # ─────────────────────────────────────────────
    # 9. OTRO TIPO DE GASTOS
    # ─────────────────────────────────────────────
    observeEvent(input$agregar_ot_interno, {
      id_ot <- paste0("ot_", ot_counter() + 1)
      ot_counter(ot_counter() + 1)
      ot_ids(c(ot_ids(), id_ot))
      
      insertUI(
        selector = paste0("#", ns("ot_container_interno")),
        where = "beforeEnd",
        ui = div(
          id = ns(id_ot),
          style = "border:1px solid #ddd; padding:10px; margin-bottom:10px; border-radius:5px; background:#fff;",
          fluidRow(
            column(1, tags$strong(paste0("N° ", ot_counter()))),
            column(3, textInput(ns(paste0(id_ot, "_actividad")), "ACTIVIDAD",
                                placeholder = "Actividad")),
            column(5, textInput(ns(paste0(id_ot, "_descripcion")), "DESCRIPCIÓN",
                                placeholder = "Descripción")),
            column(2, numericInput(ns(paste0(id_ot, "_precio")), "PRECIO (USD)",
                                   value = 0, min = 0, step = 0.01)),
            column(1, actionButton(ns(paste0(id_ot, "_eliminar")), "",
                                   class = "btn-danger btn-sm", icon = icon("times")))
          )
        )
      )
      
      local({
        my_id <- id_ot
        observeEvent(input[[paste0(my_id, "_eliminar")]], {
          removeUI(selector = paste0("#", ns(my_id)))
          ot_ids(setdiff(ot_ids(), my_id))
        })
      })
    })
    
    output$subtotal_ot_interno <- renderUI({
      total <- 0
      for (id_x in ot_ids()) {
        total <- total + (input[[paste0(id_x, "_precio")]] %||% 0)
      }
      tags$span(paste0("$ ", format(round(total, 2), nsmall = 2, big.mark = ",")))
    })
    
    # ─────────────────────────────────────────────
    # 10. PROPIEDAD INTELECTUAL (bases v6: rubro financiable)
    # ─────────────────────────────────────────────
    observeEvent(input$agregar_pi_interno, {
      pi_counter(pi_counter() + 1)
      id_pi <- paste0("pi_", pi_counter())
      pi_ids(c(pi_ids(), id_pi))
      insertUI(
        selector = paste0("#", ns("pi_container_interno")), where = "beforeEnd",
        ui = div(
          id = ns(id_pi),
          style = "border:1px solid #ddd; padding:10px; margin-bottom:10px; border-radius:5px; background:#fff;",
          fluidRow(
            column(1, tags$strong(paste0("N° ", pi_counter()))),
            column(3, selectInput(ns(paste0(id_pi, "_tipo")), "TIPO DE PROTECCIÓN",
                                  choices = c("Patente", "Modelo de utilidad", "Registro de software",
                                              "Derechos de autor", "Otro"))),
            column(5, textInput(ns(paste0(id_pi, "_descripcion")), "RESULTADO A PROTEGER / TRÁMITE",
                                placeholder = "Descripción")),
            column(2, numericInput(ns(paste0(id_pi, "_precio")), "PRECIO (USD)",
                                   value = 0, min = 0, step = 0.01)),
            column(1, actionButton(ns(paste0(id_pi, "_eliminar")), "",
                                   class = "btn-danger btn-sm", icon = icon("times")))
          )
        )
      )
      local({
        my_id <- id_pi
        observeEvent(input[[paste0(my_id, "_eliminar")]], {
          removeUI(selector = paste0("#", ns(my_id)))
          pi_ids(setdiff(pi_ids(), my_id))
        })
      })
    })

    output$subtotal_pi_interno <- renderUI({
      tags$span(paste0("$ ", format(round(totales_rubro()[["Propiedad Intelectual"]], 2),
                                    nsmall = 2, big.mark = ",")))
    })

    # ─────────────────────────────────────────────
    # TOTALES POR RUBRO Y CONTROL DE LÍMITES (bases v6, secciones 7 y 8)
    # ─────────────────────────────────────────────
    n0 <- function(x) { v <- suppressWarnings(as.numeric(x)); if (length(v) != 1 || is.na(v)) 0 else v }
    suma <- function(ids, a, b = NULL) {
      t <- 0
      for (id_x in ids) t <- t + if (is.null(b)) n0(input[[paste0(id_x, a)]]) else
        n0(input[[paste0(id_x, a)]]) * n0(input[[paste0(id_x, b)]])
      t
    }
    totales_rubro <- reactive({
      list(
        "Talento Humano - Contrataciones"    = suma(th_ids(), "_tiempo", "_costo_mensual"),
        "Subcontratos y Servicios"           = suma(ss_ids(), "_precio"),
        "Pasajes y Subsistencias"            = suma(ps_ids(), "_costo"),
        "Capacitaciones"                     = suma(cap_ids(), "_costo"),
        "Equipos"                            = suma(eq_ids(), "_cantidad", "_precio"),
        "Recursos Bibliográficos - Software" = suma(rb_ids(), "_cantidad", "_precio"),
        "Materiales y Suministros"           = suma(ms_ids(), "_cantidad", "_precio"),
        "Publicaciones"                      = suma(pe_ids(), "_precio"),
        "Otro Tipo de Gastos"                = suma(ot_ids(), "_precio"),
        "Propiedad Intelectual"              = suma(pi_ids(), "_precio")
      )
    })

    # Duración del proyecto activo (para el tope anual y el 10 % anual de "Otros")
    meses_proyecto <- reactive({
      df <- valores$proyectos; cod <- valores$proyecto_activo
      if (is.null(df) || is.null(cod) || !nrow(df) || !"DuracionMeses" %in% names(df)) return(NA)
      v <- suppressWarnings(as.numeric(df$DuracionMeses[trimws(df$Codigo) == cod][1]))
      if (length(v) == 0) NA else v
    })

    output$control_limites <- renderUI({
      tr <- totales_rubro(); total <- sum(unlist(tr))
      lim <- cfg("financiamiento", "limites_rubros_pct", default = list())
      meses <- meses_proyecto()
      anios <- if (is.na(meses)) ceiling(cfg("duracion", "maxima_meses", default = 12) / 12) else ceiling(meses / 12)
      tope <- tope_financiamiento(meses)
      fila <- function(rubro, pct_lim, base, etiqueta_base) {
        v <- tr[[rubro]]; pct <- if (base > 0) 100 * v / base else 0
        ok <- is.null(pct_lim) || v <= base * pct_lim / 100 + 1e-6
        tags$tr(style = if (!ok) "color:#a94442;font-weight:bold;" else NULL,
                tags$td(rubro), tags$td(formato_usd(v)), tags$td(sprintf("%.1f %%", pct)),
                tags$td(if (is.null(pct_lim)) "Sin límite" else sprintf("Máx. %s %% %s", pct_lim, etiqueta_base)),
                tags$td(if (ok) "Cumple" else "Supera el límite"))
      }
      tagList(
        tags$table(class = "table table-condensed table-bordered",
          tags$thead(tags$tr(tags$th("Rubro"), tags$th("Monto"), tags$th("% del total"),
                             tags$th("Límite de las bases"), tags$th("Estado"))),
          tags$tbody(
            fila("Talento Humano - Contrataciones", lim$talento_humano, total, "del monto total"),
            fila("Subcontratos y Servicios", lim$subcontratos_servicios, total, "del monto total"),
            fila("Pasajes y Subsistencias", lim$pasajes_subsistencias, total, "del monto total"),
            fila("Capacitaciones", lim$capacitaciones, total, "del monto total"),
            fila("Equipos", NULL, total, ""),
            fila("Recursos Bibliográficos - Software", NULL, total, ""),
            fila("Materiales y Suministros", NULL, total, ""),
            fila("Publicaciones", NULL, total, ""),
            fila("Otro Tipo de Gastos", lim$otros_anual, total, "del monto anual por cada año"),
            fila("Propiedad Intelectual", NULL, total, "")
          )),
        if (!is.null(tope)) div(class = if (total > tope) "alert alert-danger" else "alert alert-success",
          sprintf("Total solicitado a la UCACUE: %s. Tope para %d año(s) de ejecución: %s (USD 20.000 por año, hasta USD 40.000 por proyecto).",
                  formato_usd(total), as.integer(anios), formato_usd(tope)),
          if (total > tope) " El presupuesto SUPERA el tope de las bases."),
        helpText("Los porcentajes se calculan sobre el total del presupuesto interno (sin el talento humano docente valorado, que no se solicita a la Dirección de Investigación). El 10 % de \"Otro tipo de gastos\" se aplica a cada año; aquí se controla sobre el total del proyecto.")
      )
    })

    # ─────────────────────────────────────────────
    # TOTAL PRESUPUESTO INTERNO
    # ─────────────────────────────────────────────
    output$total_ppto_interno <- renderUI({
      total <- 0
      
      for (id_x in th_ids()) {
        total <- total + (input[[paste0(id_x, "_tiempo")]] %||% 0) *
          (input[[paste0(id_x, "_costo_mensual")]] %||% 0)
      }
      for (id_x in ss_ids()) {
        total <- total + (input[[paste0(id_x, "_precio")]] %||% 0)
      }
      for (id_x in ps_ids()) {
        total <- total + (input[[paste0(id_x, "_costo")]] %||% 0)
      }
      for (id_x in cap_ids()) {
        total <- total + (input[[paste0(id_x, "_costo")]] %||% 0)
      }
      for (id_x in eq_ids()) {
        total <- total + (input[[paste0(id_x, "_cantidad")]] %||% 0) *
          (input[[paste0(id_x, "_precio")]] %||% 0)
      }
      for (id_x in rb_ids()) {
        total <- total + (input[[paste0(id_x, "_cantidad")]] %||% 0) *
          (input[[paste0(id_x, "_precio")]] %||% 0)
      }
      for (id_x in ms_ids()) {
        total <- total + (input[[paste0(id_x, "_cantidad")]] %||% 0) *
          (input[[paste0(id_x, "_precio")]] %||% 0)
      }
      for (id_x in pe_ids()) {
        total <- total + (input[[paste0(id_x, "_precio")]] %||% 0)
      }
      for (id_x in ot_ids()) {
        total <- total + (input[[paste0(id_x, "_precio")]] %||% 0)
      }
      for (id_x in pi_ids()) {
        total <- total + (input[[paste0(id_x, "_precio")]] %||% 0)
      }
      
      tags$span(paste0("$ ", format(round(total, 2), nsmall = 2, big.mark = ",")))
    })
    
    # ─────────────────────────────────────────────
    # RECOLECTAR (helper para guardar)
    # ─────────────────────────────────────────────
    recolectar_ppto_interno <- function() {
      registros <- data.frame()

      for (id_x in td_ids()) {
        horas <- as.numeric(input[[paste0(id_x, "_horas")]] %||% 0)
        costo <- as.numeric(input[[paste0(id_x, "_costo_hora")]] %||% 0)
        registros <- rbind(registros, data.frame(
          Rubro = "1A. Talento Humano Docente (valorado)", ID = id_x,
          Campo1 = input[[paste0(id_x, "_docente")]] %||% "",
          Campo2 = input[[paste0(id_x, "_funcion")]] %||% "",
          Campo3 = horas, Campo4 = costo, Campo5 = horas * costo,
          stringsAsFactors = FALSE
        ))
      }
      
      for (id_x in th_ids()) {
        registros <- rbind(registros, data.frame(
          Rubro = "1B. Talento Humano - Contrataciones", ID = id_x,
          Campo1 = input[[paste0(id_x, "_nombre")]] %||% "",
          Campo2 = input[[paste0(id_x, "_funcion")]] %||% "",
          Campo3 = as.numeric(input[[paste0(id_x, "_tiempo")]] %||% 0),
          Campo4 = as.numeric(input[[paste0(id_x, "_costo_mensual")]] %||% 0),
          Campo5 = (input[[paste0(id_x, "_tiempo")]] %||% 0) *
            (input[[paste0(id_x, "_costo_mensual")]] %||% 0),
          stringsAsFactors = FALSE
        ))
      }
      for (id_x in ss_ids()) {
        registros <- rbind(registros, data.frame(
          Rubro = "2. Subcontratos y Servicios", ID = id_x,
          Campo1 = input[[paste0(id_x, "_actividad")]] %||% "",
          Campo2 = input[[paste0(id_x, "_descripcion")]] %||% "",
          Campo3 = input[[paste0(id_x, "_tipo")]] %||% "",
          Campo4 = as.numeric(input[[paste0(id_x, "_precio")]] %||% 0),
          Campo5 = NA_real_, stringsAsFactors = FALSE
        ))
      }
      for (id_x in ps_ids()) {
        registros <- rbind(registros, data.frame(
          Rubro = "3. Pasajes y Subsistencias", ID = id_x,
          Campo1 = input[[paste0(id_x, "_actividad")]] %||% "",
          Campo2 = input[[paste0(id_x, "_nombre")]] %||% "",
          Campo3 = as.numeric(input[[paste0(id_x, "_duracion")]] %||% 0),
          Campo4 = input[[paste0(id_x, "_lugar")]] %||% "",
          Campo5 = as.numeric(input[[paste0(id_x, "_costo")]] %||% 0),
          stringsAsFactors = FALSE
        ))
      }
      for (id_x in cap_ids()) {
        registros <- rbind(registros, data.frame(
          Rubro = "4. Capacitaciones", ID = id_x,
          Campo1 = input[[paste0(id_x, "_capacitacion")]] %||% "",
          Campo2 = input[[paste0(id_x, "_asistente")]] %||% "",
          Campo3 = as.numeric(input[[paste0(id_x, "_duracion")]] %||% 0),
          Campo4 = input[[paste0(id_x, "_lugar")]] %||% "",
          Campo5 = as.numeric(input[[paste0(id_x, "_costo")]] %||% 0),
          stringsAsFactors = FALSE
        ))
      }
      for (id_x in eq_ids()) {
        registros <- rbind(registros, data.frame(
          Rubro = "5. Equipos", ID = id_x,
          Campo1 = input[[paste0(id_x, "_equipo")]] %||% "",
          Campo2 = input[[paste0(id_x, "_descripcion")]] %||% "",
          Campo3 = as.numeric(input[[paste0(id_x, "_cantidad")]] %||% 0),
          Campo4 = as.numeric(input[[paste0(id_x, "_precio")]] %||% 0),
          Campo5 = (input[[paste0(id_x, "_cantidad")]] %||% 0) *
            (input[[paste0(id_x, "_precio")]] %||% 0),
          stringsAsFactors = FALSE
        ))
      }
      for (id_x in rb_ids()) {
        registros <- rbind(registros, data.frame(
          Rubro = "6. Recursos Bibliográficos - Software", ID = id_x,
          Campo1 = input[[paste0(id_x, "_nombre")]] %||% "",
          Campo2 = input[[paste0(id_x, "_descripcion")]] %||% "",
          Campo3 = as.numeric(input[[paste0(id_x, "_cantidad")]] %||% 0),
          Campo4 = as.numeric(input[[paste0(id_x, "_precio")]] %||% 0),
          Campo5 = (input[[paste0(id_x, "_cantidad")]] %||% 0) *
            (input[[paste0(id_x, "_precio")]] %||% 0),
          stringsAsFactors = FALSE
        ))
      }
      for (id_x in ms_ids()) {
        registros <- rbind(registros, data.frame(
          Rubro = "7. Materiales y Suministros", ID = id_x,
          Campo1 = input[[paste0(id_x, "_material")]] %||% "",
          Campo2 = as.numeric(input[[paste0(id_x, "_cantidad")]] %||% 0),
          Campo3 = as.numeric(input[[paste0(id_x, "_precio")]] %||% 0),
          Campo4 = (input[[paste0(id_x, "_cantidad")]] %||% 0) *
            (input[[paste0(id_x, "_precio")]] %||% 0),
          Campo5 = NA_real_, stringsAsFactors = FALSE
        ))
      }
      for (id_x in pe_ids()) {
        registros <- rbind(registros, data.frame(
          Rubro = "8. Publicaciones", ID = id_x,
          Campo1 = input[[paste0(id_x, "_revista")]] %||% "",
          Campo2 = input[[paste0(id_x, "_base_datos")]] %||% "",
          Campo3 = input[[paste0(id_x, "_cuartil")]] %||% "",
          Campo4 = as.numeric(input[[paste0(id_x, "_precio")]] %||% 0),
          Campo5 = NA_real_, stringsAsFactors = FALSE
        ))
      }
      for (id_x in ot_ids()) {
        registros <- rbind(registros, data.frame(
          Rubro = "9. Otro Tipo de Gastos", ID = id_x,
          Campo1 = input[[paste0(id_x, "_actividad")]] %||% "",
          Campo2 = input[[paste0(id_x, "_descripcion")]] %||% "",
          Campo3 = as.numeric(input[[paste0(id_x, "_precio")]] %||% 0),
          Campo4 = NA_real_, Campo5 = NA_real_,
          stringsAsFactors = FALSE
        ))
      }
      for (id_x in pi_ids()) {
        registros <- rbind(registros, data.frame(
          Rubro = "10. Propiedad Intelectual", ID = id_x,
          Campo1 = input[[paste0(id_x, "_tipo")]] %||% "",
          Campo2 = input[[paste0(id_x, "_descripcion")]] %||% "",
          Campo3 = as.numeric(input[[paste0(id_x, "_precio")]] %||% 0),
          Campo4 = NA_real_, Campo5 = NA_real_,
          stringsAsFactors = FALSE
        ))
      }
      return(registros)
    }
    
    # ─────────────────────────────────────────────
    # GUARDAR / LIMPIAR
    # ─────────────────────────────────────────────
    observeEvent(input$guardar_ppto_interno, {
      registros <- recolectar_ppto_interno()
      # v4: cada fila lleva el código del proyecto; se conservan las de otros proyectos
      cod_pp <- trimws(as.character(extraer_codigo(valores$proyecto_global %||% "")[1] %||% ""))
      if (nrow(registros) > 0) registros$Proyecto <- cod_pp
      previos <- valores$ppto_interno
      if (!is.null(previos) && nrow(previos) > 0 && "Proyecto" %in% names(previos))
        previos <- previos[is.na(previos$Proyecto) | previos$Proyecto != cod_pp, , drop = FALSE]
      else previos <- data.frame()
      valores$ppto_interno <- unir_tablas(previos, registros)
      guardar_tabla("ppto_interno", valores$ppto_interno)
      
      proyecto_sel <- valores$proyecto_global
      if (!is.null(proyecto_sel) && nzchar(proyecto_sel) &&
          !proyecto_sel %in% c("No hay proyectos", "No hay proyectos aprobados")) {
        codigo_sel <- trimws(as.character(extraer_codigo(proyecto_sel)[1]))
        idx <- which(trimws(as.character(valores$proyectos$Codigo)) == codigo_sel)
        if (length(idx) > 0) {
          if (!"PptoInterno" %in% names(valores$proyectos)) {
            valores$proyectos$PptoInterno <- "[]"
          }
          valores$proyectos$PptoInterno[idx[1]] <- safe_to_json(registros)
          guardar_tabla("proyectos", valores$proyectos)
        }
      }
      
      showNotification(
        paste0("Presupuesto interno guardado: ", nrow(registros), " registros."),
        type = "message"
      )
    })
    
    observeEvent(input$limpiar_ppto_interno, {
      showModal(modalDialog(
        title = "Confirmar limpieza",
        "¿Limpiar TODO el presupuesto interno?",
        footer = tagList(
          actionButton(ns("confirmar_limpiar_ppto_interno"), "Sí, limpiar",
                       class = "btn-danger"),
          modalButton("Cancelar")
        )
      ))
    })
    
    observeEvent(input$confirmar_limpiar_ppto_interno, {
      all_ids <- c(td_ids(), th_ids(), ss_ids(), ps_ids(), cap_ids(), eq_ids(),
                   rb_ids(), ms_ids(), pe_ids(), ot_ids(), pi_ids())
      for (id_x in all_ids) removeUI(selector = paste0("#", ns(id_x)))
      
      td_ids(c()); td_counter(0)
      th_ids(c()); th_counter(0)
      ss_ids(c()); ss_counter(0)
      ps_ids(c()); ps_counter(0)
      cap_ids(c()); cap_counter(0)
      eq_ids(c()); eq_counter(0)
      rb_ids(c()); rb_counter(0)
      ms_ids(c()); ms_counter(0)
      pe_ids(c()); pe_counter(0)
      ot_ids(c()); ot_counter(0)
      pi_ids(c()); pi_counter(0)
      
      removeModal()
      showNotification("Presupuesto interno limpiado.", type = "warning")
    })
    
    # ─────────────────────────────────────────────
    # DEVOLVER CONTADORES AL MÓDULO PADRE
    # ─────────────────────────────────────────────
    return(list(
      entradas = input,
      td_ids  = td_ids,
      total_td = total_td,
      th_ids  = th_ids,
      ss_ids  = ss_ids,
      ps_ids  = ps_ids,
      cap_ids = cap_ids,
      eq_ids  = eq_ids,
      rb_ids  = rb_ids,
      ms_ids  = ms_ids,
      pe_ids  = pe_ids,
      ot_ids  = ot_ids,
      pi_ids  = pi_ids,
      totales_rubro = totales_rubro,
      recolectar_ppto_interno = recolectar_ppto_interno
    ))
  })
}