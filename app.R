# Cobro de regalos: quien cobra arma los regalos y genera un Excel por regalo.
# Los pagos se marcan en la app o en el Excel compartido en Teams.
# Ejecutar desde la carpeta del proyecto: shiny::runApp()

# 1. Paquetes y funciones ------
pacman::p_load(shiny, bslib, zip)
source("R/reparto.R")

# 2. Configuración inicial ------
# La app parte vacía. En tu computador puedes precargar tu equipo con
# REPARTO_PERSONAS="Nombre1; Nombre2; ..." en .Renviron (no se sube al repo ni al sitio).
if (file.exists(".Renviron")) readRenviron(".Renviron")

inicial <- list(
  personas = separar_nombres(Sys.getenv("REPARTO_PERSONAS"))
  , digitos = 0
)

regalo_vacio <- function() {
  list(
    evento = "Regalo", monto = NA_real_, festejados = "", no_participan = ""
    , transferidos = "", datos_transferencia = transferencia_por_defecto(), pagado = FALSE
  )
}

opciones_redondeo <- c(
  "Al peso" = 0
  , "A la decena ($10)" = -1
  , "A la centena ($100)" = -2
  , "Al mil ($1.000)" = -3
)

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
  :root { --naranja: %s; --naranja-osc: %s; --durazno: %s; --linea: %s;
          --pendiente-fondo: %s; --pendiente-texto: %s; --listo-fondo: %s; --listo-texto: %s; }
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
  .acusete-guia { background: #fff; color: inherit; border-color: var(--naranja); font-weight: 600; }

  img.mascota { width: 96px; height: auto; flex: none; }
  .estado-regalo { border-left: 4px solid; border-radius: 6px; padding: 6px 10px; font-size: 0.85rem; font-weight: 600; }
  .estado-regalo.pendiente { background: var(--pendiente-fondo); color: var(--pendiente-texto); border-color: #C2410C; }
  .estado-regalo.listo { background: var(--listo-fondo); color: var(--listo-texto); border-color: #2F7D4A; }
  .acusete ul { margin: 4px 0 0; padding-left: 1.1rem; font-weight: 500; }
  @media (max-width: 700px) {
    .tiles { grid-template-columns: repeat(2, minmax(0, 1fr)); }
    img.mascota { width: 64px; }
  }
"
  , paleta$naranja, paleta$naranja_oscuro, paleta$durazno, paleta$linea
  , paleta$pendiente_fondo, paleta$pendiente_texto, paleta$listo_fondo, paleta$listo_texto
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
      width = 330
      , fileInput(
          "cargar"
          , "Seguir desde Excel de regalos (uno o varios)"
          , accept = ".xlsx"
          , multiple = TRUE
          , buttonLabel = "Buscar..."
          , placeholder = "Ningún archivo"
        )
      , p(class = "text-muted small mt-n2", "Carga los Excel de Teams: se conservan los \"si\" que ya marcaron.")
      , selectizeInput(
          "personas"
          , "Personas"
          , choices = inicial$personas
          , selected = inicial$personas
          , multiple = TRUE
          , options = list(
              create = TRUE
              , persist = FALSE
              , plugins = list("remove_button")
              , placeholder = "Escribe un nombre y presiona Enter"
            )
        )
      , p(class = "text-muted small mt-n2", "Escribe un nombre y Enter para agregar; la ✕ para sacar.")
      , selectInput(
          "digitos"
          , "Redondear la cuota (mitad hacia arriba)"
          , choices = opciones_redondeo
          , selected = inicial$digitos
        )
      , downloadButton("descargar_todos", "Descargar todos (.zip)", class = "btn-primary")
      , p(class = "text-muted small", "Cada regalo también tiene su botón para bajar solo ese Excel.")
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
      , actionButton("agregar", "Agregar regalo", icon = icon("plus"), class = "btn-primary btn-sm")
    )
  , p(
      class = "text-muted small"
      , "Cada regalo es un Excel aparte, con su propia cuenta. Los festejados y quienes no participan no pagan; "
      , "el monto se divide entre el resto."
    )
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
  # Cada tarjeta tiene un número k; "activos" guarda las que están en pantalla.
  activos <- reactiveVal(integer(0))
  contador <- reactiveVal(0)

  id_ev <- function(campo, k) paste0("ev_", campo, "_", k)

  personas <- reactive(trimws(input$personas %||% character(0)))

  # Guardado en el servidor: lo elegido en cada tarjeta y quiénes ya transfirieron.
  # Si se usara solo input[[id]], al cargar un Excel se pierde: la tarjeta recién
  # creada todavía no informa su valor cuando se actualiza la lista de personas.
  seleccion <- new.env()
  transferidos <- reactiveValues()

  tarjeta_regalo <- function(k, ev, opciones) {
    festejados <- separar_nombres(ev$festejados)
    no_participan <- separar_nombres(ev$no_participan)
    pagan <- pagadores(opciones, ev$festejados, ev$no_participan)
    transferidos_ev <- separar_nombres(ev$transferidos)
    opciones <- unique(c(opciones, festejados, no_participan))

    div(
      id = paste0("tarjeta_", k)
      , style = "flex: 1 1 270px; max-width: 350px;"
      , card(
          card_header(
            class = "d-flex justify-content-between align-items-center"
            , span(icon("gift"), " Regalo")
            , actionButton(id_ev("quitar", k), NULL, icon = icon("xmark"), class = "btn-sm btn-outline-danger", title = "Quitar regalo")
          )
          , uiOutput(id_ev("estado", k))
          , selectizeInput(id_ev("festejados", k), "¿Para quién?", choices = opciones, selected = festejados, multiple = TRUE)
          , textInput(id_ev("nombre", k), "Nombre del regalo", value = ev$evento)
          , numericInput(id_ev("monto", k), "Monto total ($)", value = ev$monto, min = 0, step = 1000)
          , selectizeInput(
              id_ev("no_participan", k)
              , "No participan (opcional)"
              , choices = opciones
              , selected = no_participan
              , multiple = TRUE
            )
          , textAreaInput(
              id_ev("datos", k)
              , "Datos de transferencia de este regalo"
              , value = ev$datos_transferencia
              , rows = 4
              , placeholder = "Nombre\nRUT\nBanco\nTipo de cuenta\nN° de cuenta\nCorreo"
              , resize = "vertical"
            )
          , selectizeInput(
              id_ev("transferidos", k)
              , "Ya transfirieron"
              , choices = unique(c(pagan, transferidos_ev))
              , selected = transferidos_ev
              , multiple = TRUE
              , options = list(plugins = list("remove_button"), placeholder = "Nadie todavía")
            )
          , checkboxInput(id_ev("pagado", k), "Pagado (todo cancelado)", value = isTRUE(ev$pagado))
          , downloadButton(id_ev("descargar", k), "Descargar Excel de este regalo", class = "btn-outline-primary btn-sm w-100")
        )
    )
  }

  agregar_tarjeta <- function(ev) {
    k <- isolate(contador()) + 1
    contador(k)
    seleccion[[id_ev("festejados", k)]] <- separar_nombres(ev$festejados)
    seleccion[[id_ev("no_participan", k)]] <- separar_nombres(ev$no_participan)
    transferidos[[as.character(k)]] <- separar_nombres(ev$transferidos)

    insertUI(
      "#contenedor_regalos"
      , where = "beforeEnd"
      , ui = tarjeta_regalo(k, ev, isolate(personas()))
    )
    activos(c(isolate(activos()), k))

    for (campo in c("festejados", "no_participan")) {
      local({
        id <- id_ev(campo, k)
        # priority alta: se guarda antes de que otros observadores lo lean
        observeEvent(input[[id]], {
          seleccion[[id]] <- input[[id]] %||% character(0)
        }, ignoreInit = TRUE, ignoreNULL = FALSE, priority = 10)
      })
    }

    observeEvent(input[[id_ev("transferidos", k)]], {
      transferidos[[as.character(k)]] <- input[[id_ev("transferidos", k)]] %||% character(0)
    }, ignoreInit = TRUE, ignoreNULL = FALSE, priority = 10)

    # "Ya transfirieron" solo ofrece a quienes pagan este regalo
    observeEvent(list(personas(), input[[id_ev("festejados", k)]], input[[id_ev("no_participan", k)]]), {
      pagan <- pagadores(
        personas()
        , unir_nombres(seleccion[[id_ev("festejados", k)]])
        , unir_nombres(seleccion[[id_ev("no_participan", k)]])
      )
      marcados <- intersect(isolate(transferidos[[as.character(k)]]), pagan)
      transferidos[[as.character(k)]] <- marcados
      updateSelectizeInput(session, id_ev("transferidos", k), choices = pagan, selected = marcados)
    }, ignoreInit = TRUE)

    # Quitar esta tarjeta
    observeEvent(input[[id_ev("quitar", k)]], {
      removeUI(paste0("#tarjeta_", k))
      activos(setdiff(activos(), k))
    }, ignoreInit = TRUE, once = TRUE)

    # Al cambiar el festejado, sugerir el nombre del regalo si no lo han personalizado
    # (no se dispara cuando la tarjeta solo informa el valor con que se creó)
    festejados_previos <- separar_nombres(ev$festejados)
    observeEvent(input[[id_ev("festejados", k)]], {
      nombre <- input[[id_ev("nombre", k)]] %||% ""
      fest <- input[[id_ev("festejados", k)]] %||% character(0)
      if (setequal(fest, festejados_previos)) return()
      festejados_previos <<- fest
      if (length(fest) > 0 && (nombre == "" || grepl("^Regalo( |$)", nombre))) {
        updateTextInput(session, id_ev("nombre", k), value = paste("Regalo", paste(fest, collapse = " y ")))
      }
    }, ignoreInit = TRUE, ignoreNULL = FALSE)

    # Estado del regalo (solo lectura): el acusete de esta tarjeta
    output[[id_ev("estado", k)]] <- renderUI({
      d <- detalle()
      nombre <- trimws(input[[id_ev("nombre", k)]] %||% "")
      req(!inherits(d, "error"), nombre %in% d$evento)
      pagado <- isTRUE(input[[id_ev("pagado", k)]])
      faltan <- faltan_por_transferir(d, nombre)
      div(
        class = paste("estado-regalo mb-2", if (pagado || length(faltan) == 0) "listo" else "pendiente")
        , texto_faltan(faltan, pagado)
      )
    })

    # Excel de este regalo
    output[[id_ev("descargar", k)]] <- downloadHandler(
      filename = function() nombre_archivo(input[[id_ev("nombre", k)]] %||% "regalo")
      , content = function(file) {
          d <- detalle()
          if (inherits(d, "error")) {
            showNotification(conditionMessage(d), type = "error")
            req(FALSE)
          }
          exportar_regalo(personas(), evento_tarjeta(k), as.numeric(input$digitos), file)
        }
    )
  }

  quitar_todas <- function() {
    for (k in isolate(activos())) removeUI(paste0("#tarjeta_", k))
    activos(integer(0))
  }

  # Parte con un regalo en blanco
  observeEvent(TRUE, agregar_tarjeta(regalo_vacio()), once = TRUE)

  observeEvent(input$agregar, agregar_tarjeta(regalo_vacio()))

  # Si cambia la lista de personas: actualizar opciones sin perder lo elegido.
  # Quien entra a un regalo en el que ya hay transferencias queda en "No participan"
  # (así no cambian las cuotas que otros ya pagaron).
  personas_previas <- reactiveVal(inicial$personas)

  observeEvent(personas(), {
    nuevas <- setdiff(personas(), personas_previas())
    personas_previas(personas())
    excluidas_en <- character(0)

    for (k in isolate(activos())) isolate({
      con_transferencias <- length(isolate(transferidos[[as.character(k)]])) > 0 ||
        isTRUE(input[[id_ev("pagado", k)]])
      for (campo in c("festejados", "no_participan")) {
        id <- id_ev(campo, k)
        elegidas <- intersect(seleccion[[id]], personas())
        if (campo == "no_participan" && con_transferencias && length(nuevas) > 0) {
          elegidas <- union(elegidas, nuevas)
          excluidas_en <- c(excluidas_en, input[[id_ev("nombre", k)]])
        }
        seleccion[[id]] <- elegidas
        updateSelectizeInput(session, id, choices = personas(), selected = elegidas)
      }
    })
    if (length(excluidas_en) > 0) {
      showNotification(
        paste0(
          paste(nuevas, collapse = ", "), " quedó en 'No participan' de: ", paste(excluidas_en, collapse = ", ")
          , ", porque ahí ya hay transferencias. Puedes cambiarlo en cada regalo."
        )
        , type = "warning"
        , duration = 8
      )
    }
  }, ignoreInit = TRUE)

  # 5.2 Cargar Excel de regalos ------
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
    updateSelectInput(session, "digitos", selected = cfg$digitos)
    for (i in seq_len(nrow(cfg$eventos))) agregar_tarjeta(as.list(cfg$eventos[i, ]))
    showNotification(
      paste0(nrow(cfg$eventos), if (nrow(cfg$eventos) == 1) " regalo cargado." else " regalos cargados.")
      , type = "message"
    )
  })

  # 5.3 Cálculo ------
  # Un regalo tal como está en su tarjeta
  evento_tarjeta <- function(k) {
    tibble::tibble(
      evento = trimws(input[[id_ev("nombre", k)]] %||% "")
      , monto = as.numeric(input[[id_ev("monto", k)]] %||% NA_real_)
      , festejados = unir_nombres(input[[id_ev("festejados", k)]])
      , no_participan = unir_nombres(input[[id_ev("no_participan", k)]])
      , transferidos = unir_nombres(transferidos[[as.character(k)]])
      , datos_transferencia = input[[id_ev("datos", k)]] %||% ""
      , pagado = isTRUE(input[[id_ev("pagado", k)]])
    ) %>%
      normalizar_eventos()
  }

  eventos <- reactive({
    req(length(activos()) > 0)
    purrr::map(activos(), evento_tarjeta) %>%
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

  # 5.4 Salidas ------

  # Acusete general: los regalos abiertos con gente pendiente
  output$acusete <- renderUI({
    d <- detalle()
    if (inherits(d, "error")) {
      return(div(
        class = "acusete acusete-guia"
        , icon("circle-info"), " Para empezar: agrega a las personas en la barra lateral y completa el regalo. "
        , span(class = "fw-normal", paste0("(", conditionMessage(d), ")"))
      ))
    }
    pendientes <- resumen_eventos(d, eventos()) %>%
      dplyr::filter(!pagado, lengths(faltan) > 0)

    if (nrow(pendientes) == 0) {
      return(div(class = "acusete acusete-listo", icon("circle-check"), " Todos transfirieron"))
    }
    div(
      class = "acusete acusete-pendiente"
      , icon("triangle-exclamation"), " Faltan por transferir"
      , tags$ul(purrr::map2(
          pendientes$evento, pendientes$faltan
          , ~ tags$li(strong(.x), ": ", paste(.y, collapse = ", "))
        ))
    )
  })

  output$ficha <- renderUI({
    d <- detalle()
    req(!inherits(d, "error"))
    ev <- eventos()
    pares <- d %>% dplyr::filter(paga)

    tile <- function(valor, etiqueta) {
      div(class = "tile", div(class = "tile-valor", valor), div(class = "tile-etiqueta", etiqueta))
    }
    div(
      class = "tiles"
      , tile(formato_pesos(sum(ev$monto)), paste(nrow(ev), if (nrow(ev) == 1) "regalo" else "regalos"))
      , tile(sum(ev$pagado), if (sum(ev$pagado) == 1) "pagado" else "pagados")
      , tile(paste(sum(pares$transfirio), "de", nrow(pares)), "transferencias")
      , tile(formato_pesos(sum(d$pendiente)), "por recaudar")
    )
  })

  output$tabla <- renderUI({
    d <- detalle_ok()
    tabla <- tabla_reparto(d)
    total <- tabla %>%
      dplyr::summarise(dplyr::across(-Persona, sum)) %>%
      dplyr::mutate(Persona = "Total", .before = 1)

    dplyr::bind_rows(tabla, total) %>%
      tabla_html(columnas_pesos = setdiff(names(tabla), "Persona"), fila_total = TRUE)
  })

  output$resumen <- renderUI({
    resumen_eventos(detalle_ok(), eventos()) %>%
      dplyr::transmute(
        Regalo = evento
        , Monto = monto
        , `N° que pagan` = n_pagadores
        , Cuota = cuota
        , Transfirieron = paste(n_transfirieron, "de", n_pagadores)
        , `Por recaudar` = por_recaudar
        , Estado = dplyr::if_else(pagado, "Pagado", "Pendiente")
      ) %>%
      tabla_html(columnas_pesos = c("Monto", "Cuota", "Por recaudar"))
  })

  output$descargar_todos <- downloadHandler(
    filename = function() paste0("regalos_", Sys.Date(), ".zip")
    , content = function(file) {
        d <- detalle()
        if (inherits(d, "error")) {
          showNotification(conditionMessage(d), type = "error")
          req(FALSE)
        }
        carpeta <- file.path(tempdir(), paste0("regalos_", as.integer(Sys.time())))
        archivos <- exportar_regalos(personas(), eventos(), as.numeric(input$digitos), carpeta)
        zip::zipr(file, archivos)
      }
  )
}

# 6. Correr ------
shinyApp(ui, server)
