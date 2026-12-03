# Cobro de regalos: reparte regalos entre compañeros y exporta el Excel de cobro
# Ejecutar desde la carpeta del proyecto: shiny::runApp()

# 1. Paquetes y funciones ------
pacman::p_load(shiny, bslib)
source("R/reparto.R")

# 2. Configuración inicial ------
ejemplo <- list(
  personas = c("Ana", "Bea", "Caro", "Dani", "Ema", "Fede", "Gabi", "Hugo", "Iván", "Juli")
  , eventos = tibble::tibble(
      evento = c("Regalo Iván", "Regalo Gabi")
      , monto = c(22000, 24000)
      , festejados = c("Iván", "Gabi")
      , no_participan = c("", "")
    )
  , transferidos = character(0)
)

opciones_redondeo <- c(
  "Al peso" = 0
  , "A la decena ($10)" = -1
  , "A la centena ($100)" = -2
  , "Al mil ($1.000)" = -3
)

etiquetas_transferencia <- c(
  "nombre" = "Nombre"
  , "rut" = "RUT"
  , "banco" = "Banco"
  , "tipo_cuenta" = "Tipo de cuenta"
  , "numero_cuenta" = "N° de cuenta"
  , "correo" = "Correo"
)

transferencia_inicial <- transferencia_renviron()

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

# 3. UI ------
ui <- page_sidebar(
  title = "Cobro de regalos"
  , theme = bs_theme(version = 5, bootswatch = "flatly")
  , sidebar = sidebar(
      width = 340
      , fileInput(
          "cargar"
          , "Seguir desde un Excel de cobro (opcional)"
          , accept = ".xlsx"
          , buttonLabel = "Buscar..."
          , placeholder = "Ningún archivo"
        )
      , selectizeInput(
          "personas"
          , "Personas"
          , choices = ejemplo$personas
          , selected = ejemplo$personas
          , multiple = TRUE
          , options = list(
              create = TRUE
              , persist = FALSE
              , plugins = list("remove_button")
              , placeholder = "Escribe un nombre y presiona Enter"
            )
        )
      , p(class = "text-muted small mt-n2", "Escribe un nombre y Enter para agregar; la ✕ para sacar.")
      , selectizeInput(
          "transferidos"
          , "Ya transfirieron"
          , choices = ejemplo$personas
          , selected = ejemplo$transferidos
          , multiple = TRUE
          , options = list(plugins = list("remove_button"), placeholder = "Nadie todavía")
        )
      , selectInput(
          "digitos"
          , "Redondear la cuota (mitad hacia arriba)"
          , choices = opciones_redondeo
          , selected = 0
        )
      , accordion(
          open = FALSE
          , accordion_panel(
              "Datos de transferencia"
              , icon = icon("building-columns")
              , purrr::imap(
                  etiquetas_transferencia
                  , ~ textInput(paste0("tr_", .y), .x, value = transferencia_inicial[[.y]])
                )
            )
        )
      , downloadButton("descargar", "Descargar Excel", class = "btn-success")
    )
  , uiOutput("acusete")
  , div(
      class = "d-flex align-items-center justify-content-between"
      , h5(class = "mb-0", "Regalos")
      , div(
          class = "d-flex gap-2"
          , actionButton("nuevo_cobro", "Nuevo cobro", icon = icon("rotate"), class = "btn-outline-secondary btn-sm")
          , actionButton("agregar", "Agregar regalo", icon = icon("plus"), class = "btn-primary btn-sm")
        )
    )
  , p(class = "text-muted small", "Los festejados y quienes no participan no pagan ese regalo; el monto se divide entre el resto.")
  , div(id = "contenedor_regalos", class = "d-flex flex-wrap gap-3 mb-2")
  , card(
      card_header("Cuánto pone cada persona")
      , uiOutput("tabla")
    )
  , card(
      card_header("Resumen por regalo")
      , uiOutput("resumen")
    )
)

# 4. Server ------
server <- function(input, output, session) {

  # 4.1 Regalos dinámicos ------
  # Cada tarjeta tiene un número k; "activos" guarda las que están en pantalla
  activos <- reactiveVal(integer(0))
  contador <- reactiveVal(0)

  id_ev <- function(campo, k) paste0("ev_", campo, "_", k)

  personas <- reactive(trimws(input$personas %||% character(0)))

  tarjeta_regalo <- function(k, ev, opciones) {
    festejados <- separar_nombres(ev$festejados)
    no_participan <- separar_nombres(ev$no_participan)
    opciones <- unique(c(opciones, festejados, no_participan))

    div(
      id = paste0("tarjeta_", k)
      , style = "flex: 1 1 260px; max-width: 340px;"
      , card(
          card_header(
            class = "d-flex justify-content-between align-items-center"
            , span(icon("gift"), " Regalo")
            , actionButton(id_ev("quitar", k), NULL, icon = icon("xmark"), class = "btn-sm btn-outline-danger", title = "Quitar regalo")
          )
          , selectizeInput(
              id_ev("festejados", k)
              , "¿Para quién?"
              , choices = opciones
              , selected = festejados
              , multiple = TRUE
            )
          , textInput(id_ev("nombre", k), "Nombre de la columna", value = ev$evento)
          , numericInput(id_ev("monto", k), "Monto total ($)", value = ev$monto, min = 0, step = 1000)
          , selectizeInput(
              id_ev("no_participan", k)
              , "No participan (opcional)"
              , choices = opciones
              , selected = no_participan
              , multiple = TRUE
            )
        )
    )
  }

  # Lo elegido en festejados / no participan de cada tarjeta, guardado en el servidor.
  # (Si se usara solo input[[id]], al cargar un Excel se pierde: la tarjeta recién
  # creada todavía no informa su valor cuando se actualiza la lista de personas.)
  seleccion <- new.env()

  agregar_tarjeta <- function(ev) {
    k <- isolate(contador()) + 1
    contador(k)
    seleccion[[id_ev("festejados", k)]] <- separar_nombres(ev$festejados)
    seleccion[[id_ev("no_participan", k)]] <- separar_nombres(ev$no_participan)
    insertUI(
      "#contenedor_regalos"
      , where = "beforeEnd"
      , ui = tarjeta_regalo(k, ev, isolate(personas()))
    )
    activos(c(isolate(activos()), k))

    for (campo in c("festejados", "no_participan")) {
      local({
        id <- id_ev(campo, k)
        observeEvent(input[[id]], {
          seleccion[[id]] <- input[[id]] %||% character(0)
        }, ignoreInit = TRUE, ignoreNULL = FALSE)
      })
    }

    # Quitar esta tarjeta
    observeEvent(input[[id_ev("quitar", k)]], {
      removeUI(paste0("#tarjeta_", k))
      activos(setdiff(activos(), k))
    }, ignoreInit = TRUE, once = TRUE)

    # Al elegir festejado, sugerir el nombre de la columna si no lo han cambiado
    observeEvent(input[[id_ev("festejados", k)]], {
      nombre <- input[[id_ev("nombre", k)]] %||% ""
      fest <- input[[id_ev("festejados", k)]]
      if (length(fest) > 0 && (nombre == "" || grepl("^Regalo( |$)", nombre))) {
        updateTextInput(session, id_ev("nombre", k), value = paste("Regalo", paste(fest, collapse = " y ")))
      }
    }, ignoreInit = TRUE, ignoreNULL = FALSE)
  }

  quitar_todas <- function() {
    for (k in isolate(activos())) removeUI(paste0("#tarjeta_", k))
    activos(integer(0))
  }

  # Tarjetas iniciales
  observeEvent(TRUE, {
    for (i in seq_len(nrow(ejemplo$eventos))) agregar_tarjeta(as.list(ejemplo$eventos[i, ]))
  }, once = TRUE)

  regalo_vacio <- list(evento = "Regalo", monto = NA_real_, festejados = "", no_participan = "")

  nuevo_cobro <- function() {
    quitar_todas()
    updateSelectizeInput(session, "transferidos", selected = character(0))
    agregar_tarjeta(regalo_vacio)
  }

  # Si ya hay transferencias, agregar un regalo cambiaría lo que deben: preguntar
  observeEvent(input$agregar, {
    if (length(input$transferidos) == 0) {
      agregar_tarjeta(regalo_vacio)
      return()
    }
    showModal(modalDialog(
      title = "Este cobro ya tiene transferencias"
      , p(length(input$transferidos), " persona(s) ya transfirieron lo de este cobro.")
      , p(
          strong("Cobro nuevo (recomendado): "), "deja los regalos actuales en el Excel que ya descargaste "
          , "y empieza otro solo con el regalo nuevo. Se mantienen las personas y los datos de transferencia."
        )
      , p(
          strong("Agregar a este cobro: "), "el total de cada persona incluirá todos los regalos "
          , "y todos vuelven a quedar como pendientes."
        )
      , footer = tagList(
          modalButton("Cancelar")
          , actionButton("agregar_mismo", "Agregar a este cobro", class = "btn-outline-secondary")
          , actionButton("agregar_nuevo", "Cobro nuevo", class = "btn-primary")
        )
      , easyClose = TRUE
    ))
  })

  observeEvent(input$agregar_nuevo, {
    removeModal()
    nuevo_cobro()
  })

  observeEvent(input$agregar_mismo, {
    removeModal()
    updateSelectizeInput(session, "transferidos", selected = character(0))
    agregar_tarjeta(regalo_vacio)
  })

  observeEvent(input$nuevo_cobro, {
    showModal(modalDialog(
      title = "¿Empezar un cobro nuevo?"
      , "Se quitan los regalos y las transferencias marcadas. Se mantienen las personas y los datos de transferencia. "
      , "Descarga antes el Excel si lo necesitas."
      , footer = tagList(
          modalButton("Cancelar")
          , actionButton("confirmar_nuevo", "Empezar cobro nuevo", class = "btn-primary")
        )
      , easyClose = TRUE
    ))
  })

  observeEvent(input$confirmar_nuevo, {
    removeModal()
    nuevo_cobro()
  })

  # Si cambia la lista de personas, actualizar opciones sin perder lo elegido.
  # Si alguien ya transfirió, quien entra ahora no participa de los regalos existentes
  # (así no cambian las cuotas que otros ya pagaron).
  personas_previas <- reactiveVal(ejemplo$personas)

  observeEvent(personas(), {
    nuevas <- setdiff(personas(), personas_previas())
    personas_previas(personas())
    excluir_nuevas <- length(nuevas) > 0 && length(input$transferidos) > 0 && length(activos()) > 0

    for (k in activos()) {
      for (campo in c("festejados", "no_participan")) {
        id <- id_ev(campo, k)
        elegidas <- intersect(seleccion[[id]], personas())
        if (campo == "no_participan" && excluir_nuevas) elegidas <- union(elegidas, nuevas)
        seleccion[[id]] <- elegidas
        updateSelectizeInput(session, id, choices = personas(), selected = elegidas)
      }
    }
    if (excluir_nuevas) {
      showNotification(
        paste0(paste(nuevas, collapse = ", "), " quedó en 'No participan' de los regalos actuales, porque ya hay transferencias. Puedes cambiarlo en cada regalo.")
        , type = "warning"
        , duration = 8
      )
    }
    updateSelectizeInput(
      session, "transferidos"
      , choices = personas()
      , selected = intersect(input$transferidos, personas())
    )
  }, ignoreInit = TRUE)

  # 4.2 Cargar un Excel de cobro ------
  observeEvent(input$cargar, {
    cfg <- tryCatch(
      leer_excel(input$cargar$datapath)
      , error = function(e) {
          showNotification(conditionMessage(e), type = "error")
          NULL
        }
    )
    req(cfg)

    quitar_todas()
    personas_previas(cfg$personas)
    updateSelectizeInput(session, "personas", choices = cfg$personas, selected = cfg$personas)
    updateSelectizeInput(session, "transferidos", choices = cfg$personas, selected = cfg$transferidos)
    for (i in seq_len(nrow(cfg$eventos))) agregar_tarjeta(as.list(cfg$eventos[i, ]))
    showNotification("Excel cargado. Revisa los regalos y agrega los nuevos.", type = "message")
  })

  # 4.3 Cálculo ------
  eventos <- reactive({
    req(length(activos()) > 0)
    purrr::map(activos(), function(k) {
      tibble::tibble(
        evento = trimws(input[[id_ev("nombre", k)]] %||% "")
        , monto = as.numeric(input[[id_ev("monto", k)]] %||% NA_real_)
        , festejados = unir_nombres(input[[id_ev("festejados", k)]])
        , no_participan = unir_nombres(input[[id_ev("no_participan", k)]])
      )
    }) %>%
      dplyr::bind_rows()
  })

  detalle <- reactive({
    tryCatch(
      calcular_reparto(personas(), eventos(), as.numeric(input$digitos))
      , error = function(e) e
    )
  })

  detalle_ok <- reactive({
    d <- detalle()
    validate(need(!inherits(d, "error"), if (inherits(d, "error")) conditionMessage(d)))
    d
  })

  transferencia <- reactive({
    names(etiquetas_transferencia) %>%
      purrr::set_names() %>%
      purrr::map(~ input[[paste0("tr_", .x)]] %||% "")
  })

  # 4.4 Salidas ------
  output$acusete <- renderUI({
    d <- detalle()
    req(!inherits(d, "error"))
    faltan <- faltan_por_transferir(d, input$transferidos)
    div(
      class = paste("alert mb-3", if (length(faltan) > 0) "alert-danger" else "alert-success")
      , icon(if (length(faltan) > 0) "triangle-exclamation" else "circle-check")
      , " ", strong(texto_faltan(faltan))
    )
  })

  output$tabla <- renderUI({
    d <- detalle_ok()
    tabla <- tabla_reparto(d)
    total <- tibble::tibble(Persona = "Total") %>%
      dplyr::bind_cols(
        resumen_eventos(d, eventos()) %>%
          dplyr::select(evento, monto) %>%
          tidyr::pivot_wider(names_from = evento, values_from = monto)
      ) %>%
      dplyr::mutate(`Total a transferir` = rowSums(dplyr::across(-Persona)))

    tabla %>%
      dplyr::mutate(Transferido = dplyr::if_else(Persona %in% input$transferidos, "si", "no")) %>%
      dplyr::bind_rows(total %>% dplyr::mutate(Transferido = "")) %>%
      tabla_html(columnas_pesos = setdiff(names(tabla), "Persona"), fila_total = TRUE)
  })

  output$resumen <- renderUI({
    resumen_eventos(detalle_ok(), eventos()) %>%
      dplyr::rename(
        Regalo = evento
        , Monto = monto
        , `N° que pagan` = n_pagadores
        , Cuota = cuota
        , Recaudado = recaudado
        , Diferencia = diferencia
      ) %>%
      tabla_html(columnas_pesos = c("Monto", "Cuota", "Recaudado", "Diferencia"))
  })

  output$descargar <- downloadHandler(
    filename = function() paste0("cobro_regalos_", Sys.Date(), ".xlsx")
    , content = function(file) {
        d <- detalle()
        if (inherits(d, "error")) {
          showNotification(conditionMessage(d), type = "error")
          req(FALSE)
        }
        exportar_excel(
          personas()
          , eventos()
          , as.numeric(input$digitos)
          , file
          , transferidos = input$transferidos
          , transferencia = transferencia()
        )
      }
  )
}

# 5. Correr ------
shinyApp(ui, server)
