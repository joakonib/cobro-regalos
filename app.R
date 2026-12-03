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

# 3. Estilo: paleta gatito naranjo y mascota ------
tema <- bs_theme(
  version = 5
  , bg = paleta$crema
  , fg = paleta$tinta
  , primary = paleta$naranja
  , secondary = paleta$naranja_oscuro
  , success = "#2F7D4A"
  , danger = "#C2410C"
  , base_font = font_collection(font_google("Archivo", local = FALSE), "Arial Narrow", "Arial", "sans-serif")
  , heading_font = font_collection(font_google("Archivo", local = FALSE), "Arial Narrow", "Arial", "sans-serif")
  , "border-color" = paleta$linea
)

estilos <- tags$style(HTML(sprintf("
  :root { --naranja: %s; --naranja-osc: %s; --durazno: %s; --linea: %s; }
  .bslib-page-title, .navbar { background: var(--naranja) !important; color: #fff !important; }
  .bslib-page-title { font-weight: 800; font-stretch: 80%%; letter-spacing: -0.01em; }
  h5, .card-header, .tile-valor { font-stretch: 80%%; font-weight: 800; }
  .card { border-color: var(--linea); }
  .card-header { background: var(--durazno); border-bottom-color: var(--linea); }
  .table thead th { border-bottom: 2px solid var(--naranja); }
  .btn-primary { color: #fff; }
  .btn-primary:hover { background: var(--naranja-osc); border-color: var(--naranja-osc); }
  .accordion-button:not(.collapsed) { background: var(--durazno); color: inherit; }

  /* Ficha técnica (como en escuchas_last): cifras en franja, separadas por líneas finas */
  .portada { display: flex; gap: 20px; align-items: center; margin-bottom: 1rem; }
  .portada-texto { flex: 1; min-width: 0; }
  .tiles { display: grid; grid-template-columns: repeat(4, minmax(0, 1fr)); column-gap: 20px;
           border-bottom: 1px solid var(--linea); margin-top: 12px; }
  .tile { padding: 8px 12px 8px 0; border-top: 1px solid var(--linea); }
  .tile-valor { font-size: 1.7rem; line-height: 1.05; font-variant-numeric: tabular-nums; }
  .tile-etiqueta { font-size: 0.8rem; opacity: 0.75; margin-top: 2px; }

  /* Acusete */
  .acusete { border-left: 6px solid; border-radius: 8px; padding: 12px 16px; font-weight: 700; }
  .acusete-pendiente { background: %s; color: %s; border-color: #C2410C; }
  .acusete-listo { background: %s; color: %s; border-color: #2F7D4A; }

  img.mascota { width: 96px; height: auto; flex: none; }
  @media (max-width: 700px) {
    .tiles { grid-template-columns: repeat(2, minmax(0, 1fr)); }
    img.mascota { width: 64px; }
  }
"
  , paleta$naranja, paleta$naranja_oscuro, paleta$durazno, paleta$linea
  , paleta$pendiente_fondo, paleta$pendiente_texto, paleta$listo_fondo, paleta$listo_texto
)))

# Mascota de cobros: cualquier imagen llamada www/mascota.(webp|png|jpg|svg|gif).
# Para cambiarla, reemplaza el archivo. Si no hay ninguna, no se muestra nada.
mascota <- function() {
  archivo <- list.files("www", pattern = "^mascota\\.(webp|png|jpe?g|svg|gif)$", ignore.case = TRUE)
  if (length(archivo) == 0) return(NULL)
  tags$img(src = archivo[1], class = "mascota", alt = "Mascota de cobros")
}

# 4. UI ------
ui <- page_sidebar(
  title = "Cobro de regalos"
  , theme = tema
  , tags$head(estilos)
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
      , downloadButton("descargar", "Descargar Excel", class = "btn-primary")
    )
  , div(
      class = "portada"
      , mascota()
      , div(
          class = "portada-texto"
          , uiOutput("acusete")
          , uiOutput("ficha")
        )
    )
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

# 5. Server ------
server <- function(input, output, session) {

  # 5.1 Regalos dinámicos ------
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

  # 5.2 Cargar un Excel de cobro ------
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

  # 5.3 Cálculo ------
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

  # 5.4 Salidas ------
  output$acusete <- renderUI({
    d <- detalle()
    req(!inherits(d, "error"))
    faltan <- faltan_por_transferir(d, input$transferidos)
    div(
      class = paste("acusete", if (length(faltan) > 0) "acusete-pendiente" else "acusete-listo")
      , icon(if (length(faltan) > 0) "triangle-exclamation" else "circle-check")
      , " ", texto_faltan(faltan)
    )
  })

  output$ficha <- renderUI({
    d <- detalle()
    req(!inherits(d, "error"))
    totales <- d %>%
      dplyr::group_by(persona) %>%
      dplyr::summarise(total = sum(aporte), .groups = "drop")
    deben <- totales %>% dplyr::filter(total > 0)
    pendientes <- deben %>% dplyr::filter(!persona %in% input$transferidos)

    tile <- function(valor, etiqueta) {
      div(class = "tile", div(class = "tile-valor", valor), div(class = "tile-etiqueta", etiqueta))
    }
    div(
      class = "tiles"
      , tile(formato_pesos(sum(eventos()$monto)), paste(nrow(eventos()), if (nrow(eventos()) == 1) "regalo" else "regalos"))
      , tile(length(personas()), "personas")
      , tile(paste(nrow(deben) - nrow(pendientes), "de", nrow(deben)), "ya transfirieron")
      , tile(formato_pesos(sum(pendientes$total)), "por recaudar")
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

# 6. Correr ------
shinyApp(ui, server)
