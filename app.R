# Cobro de regalos: reparto entre compañeros de trabajo y registro de pagos
# Ejecutar desde la carpeta del proyecto: shiny::runApp()

# 1. Paquetes y funciones ------
pacman::p_load(shiny, bslib)
source("R/reparto.R")
source("R/almacen.R")
cargar_renviron()

# 2. Configuración ------
clave_admin <- Sys.getenv("REPARTO_CLAVE")
intervalo_refresco <- if (almacen_tipo() == "local") 2000 else 5000

estado_ejemplo <- nuevo_estado(
  personas = c("Ana", "Bea", "Caro", "Dani", "Ema", "Fede", "Gabi", "Hugo", "Iván", "Juli")
  , eventos = tibble::tibble(
      evento = c("Regalo Iván", "Regalo Gabi")
      , monto = c(22000, 24000)
      , festejados = c("Iván", "Gabi")
      , no_participan = c("", "")
    )
  , digitos = 0
)

opciones_redondeo <- c(
  "Al peso" = 0
  , "A la decena ($10)" = -1
  , "A la centena ($100)" = -2
  , "Al mil ($1.000)" = -3
)

leer_estado_o_ejemplo <- function() {
  tryCatch(
    leer_estado() %||% estado_ejemplo
    , error = function(e) {
        warning("No se pudo leer el estado guardado: ", conditionMessage(e))
        estado_ejemplo
      }
  )
}

# 3. Ayudas de formato ------
formato_pesos <- function(x) {
  signo <- ifelse(x < 0, "-$", "$")
  paste0(signo, format(abs(round(x)), big.mark = ".", decimal.mark = ",", scientific = FALSE, trim = TRUE))
}

# Tabla HTML simple; columnas_pesos se muestran como $
tabla_html <- function(df, columnas_pesos = character(0), fila_total = FALSE) {
  encabezado <- tags$tr(purrr::map(
    names(df)
    , ~ tags$th(class = if (.x %in% columnas_pesos) "text-end", .x)
  ))
  filas <- purrr::map(seq_len(nrow(df)), function(i) {
    celdas <- purrr::map(names(df), function(col) {
      valor <- df[[col]][[i]]
      if (col %in% columnas_pesos && is.numeric(valor)) {
        tags$td(class = "text-end", formato_pesos(valor))
      } else {
        tags$td(valor)
      }
    })
    clase <- if (fila_total && i == nrow(df)) "fw-bold table-light" else NULL
    tags$tr(class = clase, celdas)
  })
  div(
    class = "table-responsive"
    , tags$table(
        class = "table table-sm table-hover align-middle mb-0"
        , tags$thead(encabezado)
        , tags$tbody(filas)
      )
  )
}

boton_pago <- function(persona, pagado) {
  accion <- sprintf(
    "Shiny.setInputValue('marcar_pago', {persona: %s, pagado: %s}, {priority: 'event'})"
    , jsonlite::toJSON(persona, auto_unbox = TRUE)
    , if (pagado) "false" else "true"
  )
  if (pagado) {
    tags$button(class = "btn btn-sm btn-outline-secondary", onclick = accion, "Deshacer")
  } else {
    tags$button(class = "btn btn-sm btn-success", onclick = accion, "Ya pagué")
  }
}

evento_vacio <- function(i) {
  list(evento = paste("Evento", i), monto = NA_real_, festejados = "", no_participan = "")
}

# 4. UI ------
ui <- function(req) {
  estado <- leer_estado_o_ejemplo()

  page_navbar(
    title = "Cobro de regalos"
    , theme = bs_theme(version = 5, bootswatch = "flatly")
    , fillable = FALSE

    # 4.1 Pagos (para todos) ------
    , nav_panel(
        "Pagos"
        , layout_columns(
            col_widths = c(8, 4)
            , card(
                card_header("¿Ya pagaste? Busca tu nombre")
                , uiOutput("progreso")
                , uiOutput("tabla_pagos")
              )
            , div(
                uiOutput("transferencia_ui")
                , card(
                    card_header("Resumen por evento")
                    , uiOutput("resumen_pagos")
                  )
                , downloadButton("descargar", "Descargar Excel", class = "btn-outline-primary w-100")
              )
          )
      )

    # 4.2 Configurar (organizador) ------
    , nav_panel(
        "Configurar"
        , conditionalPanel(
            "!output.admin_ok"
            , card(
                class = "mx-auto mt-4"
                , style = "max-width: 360px;"
                , card_header("Solo para quien organiza")
                , passwordInput("clave", "Clave")
                , actionButton("entrar", "Entrar", class = "btn-primary")
              )
          )
        , conditionalPanel(
            "output.admin_ok"
            , layout_sidebar(
                sidebar = sidebar(
                  width = 330
                  , selectizeInput(
                      "personas"
                      , "Personas"
                      , choices = estado$personas
                      , selected = estado$personas
                      , multiple = TRUE
                      , options = list(
                          create = TRUE
                          , persist = FALSE
                          , plugins = list("remove_button")
                          , placeholder = "Escribe un nombre y presiona Enter"
                        )
                    )
                  , p(class = "text-muted small mt-n2", "Escribe un nombre y Enter para agregar; la ✕ para sacar.")
                  , numericInput("n_eventos", "Número de eventos", value = nrow(estado$eventos), min = 1, max = 30)
                  , selectInput(
                      "digitos"
                      , "Redondear la cuota (mitad hacia arriba)"
                      , choices = opciones_redondeo
                      , selected = estado$digitos
                    )
                  , actionButton("guardar", "Guardar y publicar", class = "btn-primary", icon = icon("floppy-disk"))
                  , actionButton("reiniciar_pagos", "Reiniciar pagos", class = "btn-outline-danger btn-sm")
                  , hr()
                  , fileInput(
                      "cargar"
                      , "Cargar un Excel exportado"
                      , accept = ".xlsx"
                      , buttonLabel = "Buscar..."
                      , placeholder = "Ningún archivo"
                    )
                )
                , p(
                    class = "text-muted small"
                    , "Los festejados y quienes no participan no pagan ese evento; el monto se divide entre el resto. "
                    , "Los cambios se ven en 'Pagos' recién al presionar 'Guardar y publicar'."
                  )
                , div(id = "contenedor_eventos", class = "d-flex flex-wrap gap-3 mb-3")
                , card(
                    card_header("Vista previa: cuánto pone cada persona")
                    , uiOutput("tabla_preview")
                  )
                , card(
                    card_header("Vista previa: resumen por evento")
                    , uiOutput("resumen_preview")
                  )
              )
          )
      )
  )
}

# 5. Server ------
server <- function(input, output, session) {

  # 5.1 Estado compartido ------
  # Lo guardado (personas, eventos, pagos). Se refresca solo si alguien cambia algo.
  estado_guardado <- reactivePoll(
    intervalo_refresco
    , session
    , checkFunc = firma_estado
    , valueFunc = leer_estado_o_ejemplo
  )
  estado_actual <- reactiveVal(NULL)
  observeEvent(estado_guardado(), estado_actual(estado_guardado()))

  calculo_guardado <- reactive({
    req(estado_actual())
    e <- estado_actual()
    tryCatch(calcular_reparto(e$personas, e$eventos, e$digitos), error = function(err) err)
  })

  # 5.2 Pestaña Pagos ------
  output$progreso <- renderUI({
    d <- calculo_guardado()
    validate(need(!inherits(d, "error"), "El reparto guardado tiene un error; revisa 'Configurar'."))
    pagos <- estado_actual()$pagos
    totales <- d %>% dplyr::group_by(persona) %>% dplyr::summarise(total = sum(aporte))
    deben <- totales %>% dplyr::filter(total > 0)
    pagaron <- deben %>% dplyr::filter(persona %in% pagos$persona[pagos$pagado])
    meta <- sum(deben$total)
    juntado <- sum(pagaron$total)
    pct <- if (meta > 0) round(100 * juntado / meta) else 0

    tagList(
      p(
        class = "mb-1"
        , strong(nrow(pagaron)), " de ", strong(nrow(deben)), " personas pagaron · "
        , strong(formato_pesos(juntado)), " de ", formato_pesos(meta)
      )
      , div(
          class = "progress mb-3"
          , style = "height: 10px;"
          , div(class = "progress-bar bg-success", style = paste0("width: ", pct, "%"))
        )
    )
  })

  output$tabla_pagos <- renderUI({
    d <- calculo_guardado()
    req(!inherits(d, "error"))
    pagos <- estado_actual()$pagos
    tabla <- tabla_reparto(d)

    filas <- purrr::map(seq_len(nrow(tabla)), function(i) {
      persona <- tabla$Persona[i]
      total <- tabla$Total[i]
      pagado <- isTRUE(pagos$pagado[pagos$persona == persona])
      fecha <- pagos$fecha[pagos$persona == persona]

      estado_celda <- if (total == 0) {
        span(class = "text-muted", "No paga")
      } else if (pagado) {
        span(class = "badge text-bg-success", paste("Pagado", fecha))
      } else {
        span(class = "badge text-bg-warning", "Pendiente")
      }

      tags$tr(
        class = if (pagado) "table-success" else NULL
        , tags$td(strong(persona))
        , purrr::map(names(tabla)[-c(1, ncol(tabla))], ~ tags$td(class = "text-end", formato_pesos(tabla[[.x]][i])))
        , tags$td(class = "text-end fw-bold", formato_pesos(total))
        , tags$td(estado_celda)
        , tags$td(if (total > 0) boton_pago(persona, pagado))
      )
    })

    div(
      class = "table-responsive"
      , tags$table(
          class = "table table-sm align-middle mb-0"
          , tags$thead(tags$tr(
              tags$th("Persona")
              , purrr::map(names(tabla)[-c(1, ncol(tabla))], ~ tags$th(class = "text-end", .x))
              , tags$th(class = "text-end", "Total")
              , tags$th("Estado")
              , tags$th("")
            ))
          , tags$tbody(filas)
        )
    )
  })

  output$resumen_pagos <- renderUI({
    d <- calculo_guardado()
    req(!inherits(d, "error"))
    resumen_eventos(d, estado_actual()$eventos) %>%
      dplyr::transmute(Evento = evento, Monto = monto, Cuota = cuota, `Pagan` = n_pagadores) %>%
      tabla_html(columnas_pesos = c("Monto", "Cuota"))
  })

  observeEvent(input$marcar_pago, {
    persona <- input$marcar_pago$persona
    pagado <- isTRUE(input$marcar_pago$pagado)
    nuevo <- tryCatch(
      guardar_pago(persona, pagado)
      , error = function(e) {
          showNotification(conditionMessage(e), type = "error")
          NULL
        }
    )
    req(nuevo)
    estado_actual(nuevo)
    showNotification(
      if (pagado) paste0("¡Gracias, ", persona, "! Quedó registrado.") else paste0("Se desmarcó el pago de ", persona, ".")
      , type = "message"
    )
  })

  transferencia <- datos_transferencia()

  output$transferencia_ui <- renderUI({
    if (nrow(transferencia) == 0) return(NULL)
    card(
      card_header("Datos para transferir")
      , tags$dl(
          class = "small mb-0"
          , purrr::map2(transferencia$campo, transferencia$valor, ~ tagList(tags$dt(.x), tags$dd(.y)))
        )
    )
  })

  output$descargar <- downloadHandler(
    filename = function() paste0("cobro_regalos_", Sys.Date(), ".xlsx")
    , content = function(file) {
        exportar_excel(estado_actual(), file, transferencia)
      }
  )

  # 5.3 Acceso a Configurar ------
  admin_ok <- reactiveVal(!nzchar(clave_admin))
  output$admin_ok <- reactive(admin_ok())
  outputOptions(output, "admin_ok", suspendWhenHidden = FALSE)

  observeEvent(input$entrar, {
    if (identical(input$clave, clave_admin)) {
      admin_ok(TRUE)
    } else {
      showNotification("Clave incorrecta", type = "error")
    }
  })

  # 5.4 Configurar: eventos dinámicos ------
  # estado_config: de dónde salen los valores iniciales de las tarjetas.
  # version cambia al cargar un Excel, para crear las tarjetas de nuevo.
  estado_config <- reactiveVal(isolate(leer_estado_o_ejemplo()))
  version <- reactiveVal(0)
  n_render <- reactiveVal(0)
  pagos_cargados <- reactiveVal(NULL)

  id_ev <- function(campo, i, v = isolate(version())) paste0("ev", v, "_", campo, "_", i)

  personas <- reactive(trimws(input$personas %||% character(0)))

  evento_inicial <- function(i) {
    ev <- isolate(estado_config())$eventos
    if (i <= nrow(ev)) as.list(ev[i, ]) else evento_vacio(i)
  }

  tarjeta_evento <- function(i, v, ev, opciones) {
    festejados <- separar_nombres(ev$festejados)
    no_participan <- separar_nombres(ev$no_participan)
    opciones <- unique(c(opciones, festejados, no_participan))

    div(
      id = paste0("tarjeta_", v, "_", i)
      , style = "flex: 1 1 260px; max-width: 360px;"
      , card(
          card_header(paste("Evento", i))
          , textInput(id_ev("nombre", i, v), "Nombre", value = ev$evento)
          , numericInput(id_ev("monto", i, v), "Monto total ($)", value = ev$monto, min = 0, step = 1000)
          , selectizeInput(
              id_ev("festejados", i, v)
              , "Festejado(s): no pagan"
              , choices = opciones
              , selected = festejados
              , multiple = TRUE
            )
          , selectizeInput(
              id_ev("no_participan", i, v)
              , "No participan"
              , choices = opciones
              , selected = no_participan
              , multiple = TRUE
            )
        )
    )
  }

  # Agrega o quita tarjetas sin tocar las que ya existen
  observeEvent(list(input$n_eventos, version()), {
    n <- input$n_eventos
    req(is.numeric(n), !is.na(n), n >= 1)
    n <- min(floor(n), 30)
    v <- version()
    actual <- n_render()

    if (n > actual) {
      for (i in (actual + 1):n) {
        insertUI(
          "#contenedor_eventos"
          , where = "beforeEnd"
          , ui = tarjeta_evento(i, v, evento_inicial(i), isolate(personas()))
        )
      }
    }
    if (n < actual) {
      for (i in actual:(n + 1)) removeUI(paste0("#tarjeta_", v, "_", i))
    }
    n_render(n)
  })

  # Si cambia la lista de personas, actualizar opciones sin perder lo elegido
  observeEvent(personas(), {
    for (i in seq_len(n_render())) {
      for (campo in c("festejados", "no_participan")) {
        id <- id_ev(campo, i)
        elegido <- if (id %in% names(input)) input[[id]] else separar_nombres(evento_inicial(i)[[campo]])
        updateSelectizeInput(
          session
          , id
          , choices = personas()
          , selected = intersect(elegido, personas())
        )
      }
    }
  }, ignoreInit = TRUE)

  # 5.5 Configurar: cargar Excel ------
  observeEvent(input$cargar, {
    cfg <- tryCatch(
      leer_config(input$cargar$datapath)
      , error = function(e) {
          showNotification(conditionMessage(e), type = "error")
          NULL
        }
    )
    req(cfg)

    for (i in seq_len(n_render())) removeUI(paste0("#tarjeta_", version(), "_", i))
    n_render(0)
    estado_config(cfg)
    pagos_cargados(cfg$pagos)
    updateSelectizeInput(session, "personas", choices = cfg$personas, selected = cfg$personas)
    updateNumericInput(session, "n_eventos", value = nrow(cfg$eventos))
    updateSelectInput(session, "digitos", selected = cfg$digitos)
    version(version() + 1)
    showNotification("Excel cargado. Revisa y presiona 'Guardar y publicar'.", type = "message")
  })

  # 5.6 Configurar: vista previa ------
  eventos_form <- reactive({
    req(n_render() > 0)
    v <- version()

    purrr::map(seq_len(n_render()), function(i) {
      tibble::tibble(
        evento = trimws(input[[id_ev("nombre", i, v)]] %||% "")
        , monto = as.numeric(input[[id_ev("monto", i, v)]] %||% NA_real_)
        , festejados = unir_nombres(input[[id_ev("festejados", i, v)]])
        , no_participan = unir_nombres(input[[id_ev("no_participan", i, v)]])
      )
    }) %>%
      dplyr::bind_rows()
  })

  calculo_form <- reactive({
    tryCatch(
      calcular_reparto(personas(), eventos_form(), as.numeric(input$digitos))
      , error = function(e) e
    )
  })

  calculo_form_ok <- reactive({
    d <- calculo_form()
    validate(need(!inherits(d, "error"), if (inherits(d, "error")) conditionMessage(d)))
    d
  })

  output$tabla_preview <- renderUI({
    tabla <- tabla_reparto(calculo_form_ok())
    total <- tabla %>%
      dplyr::summarise(dplyr::across(-Persona, sum)) %>%
      dplyr::mutate(Persona = "Total", .before = 1)
    tabla_html(dplyr::bind_rows(tabla, total), columnas_pesos = names(tabla)[-1], fila_total = TRUE)
  })

  output$resumen_preview <- renderUI({
    resumen_eventos(calculo_form_ok(), eventos_form()) %>%
      dplyr::rename(
        Evento = evento
        , Festejados = festejados
        , `No participan` = no_participan
        , Monto = monto
        , `N° que pagan` = n_pagadores
        , Cuota = cuota
        , Recaudado = recaudado
        , Diferencia = diferencia
      ) %>%
      tabla_html(columnas_pesos = c("Monto", "Cuota", "Recaudado", "Diferencia"))
  })

  # 5.7 Configurar: guardar y reiniciar ------
  observeEvent(input$guardar, {
    req(admin_ok())
    d <- calculo_form()
    if (inherits(d, "error")) {
      showNotification(conditionMessage(d), type = "error")
      return()
    }

    # Conserva los pagos ya marcados (o los del Excel cargado)
    pagos_base <- pagos_cargados() %||% tryCatch(leer_estado()$pagos, error = function(e) NULL)
    nuevo <- nuevo_estado(personas(), eventos_form(), as.numeric(input$digitos), pagos_base)

    ok <- tryCatch(
      {
        guardar_estado(nuevo)
        TRUE
      }
      , error = function(e) {
          showNotification(paste("No se pudo guardar:", conditionMessage(e)), type = "error")
          FALSE
        }
    )
    req(ok)
    pagos_cargados(NULL)
    estado_actual(nuevo)
    showNotification("Guardado. Ya se ve en 'Pagos'.", type = "message")
  })

  observeEvent(input$reiniciar_pagos, {
    req(admin_ok())
    showModal(modalDialog(
      title = "¿Reiniciar pagos?"
      , "Todas las personas quedarán como pendientes."
      , footer = tagList(
          modalButton("Cancelar")
          , actionButton("confirmar_reinicio", "Sí, reiniciar", class = "btn-danger")
        )
    ))
  })

  observeEvent(input$confirmar_reinicio, {
    req(admin_ok())
    removeModal()
    e <- leer_estado()
    if (is.null(e)) {
      showNotification("Todavía no hay un reparto guardado.", type = "warning")
      return()
    }
    e$pagos <- normalizar_pagos(NULL, e$personas)
    guardar_estado(e, hojas = "Pagos")
    estado_actual(e)
    showNotification("Pagos reiniciados.", type = "message")
  })
}

# 6. Correr ------
shinyApp(ui, server)
