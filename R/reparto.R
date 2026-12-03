# Funciones para repartir regalos entre compañeros de trabajo
# Lógica pura (sin Shiny): la usan app.R, script_reparto.R y los tests.

# 1. Paquetes ------
pacman::p_load(dplyr, tidyr, purrr, tibble, janitor, openxlsx, readxl)

# 2. Utilidades ------

# "Ana; Bea" -> c("Ana", "Bea")
separar_nombres <- function(x) {
  if (length(x) == 0 || is.na(x[1]) || !nzchar(trimws(x[1]))) {
    return(character(0))
  }
  x[1] %>%
    strsplit(";") %>%
    unlist() %>%
    trimws() %>%
    purrr::discard(~ .x == "")
}

# c("Ana", "Bea") -> "Ana; Bea"
unir_nombres <- function(x) {
  if (length(x) == 0) return("")
  paste(x, collapse = "; ")
}

# Texto libre (una persona por línea o separadas por coma) -> vector limpio
limpiar_personas <- function(texto) {
  if (is.null(texto)) return(character(0))
  texto %>%
    strsplit("\n|,") %>%
    unlist() %>%
    trimws() %>%
    purrr::discard(~ .x == "")
}

# digitos = 0 al peso, -1 a la decena, -2 a la centena, -3 al mil
redondear_cuota <- function(x, digitos = 0) {
  janitor::round_half_up(x, digits = digitos)
}

# Tabla larga -> ancha (variables sin comillas)
a_ancho <- function(df, columna, valor) {
  df %>%
    tidyr::pivot_wider(
      names_from = {{ columna }}
      , values_from = {{ valor }}
    )
}

# Datos de transferencia desde .Renviron (variables TRANSF_*)
# Devuelve un tibble campo/valor solo con los campos que tienen valor
datos_transferencia <- function(archivo_renviron = ".Renviron") {
  if (file.exists(archivo_renviron)) readRenviron(archivo_renviron)

  campos <- c(
    "Nombre" = "TRANSF_NOMBRE"
    , "RUT" = "TRANSF_RUT"
    , "Banco" = "TRANSF_BANCO"
    , "Tipo de cuenta" = "TRANSF_TIPO_CUENTA"
    , "N° de cuenta" = "TRANSF_NUMERO_CUENTA"
    , "Correo" = "TRANSF_CORREO"
  )

  tibble::tibble(
    campo = names(campos)
    , valor = unname(Sys.getenv(campos))
  ) %>%
    filter(nzchar(valor))
}

# 3. Validación ------
validar_insumos <- function(personas, eventos) {
  if (length(personas) == 0) stop("Agrega al menos una persona.")

  duplicadas <- unique(personas[duplicated(personas)])
  if (length(duplicadas) > 0) {
    stop("Personas repetidas: ", unir_nombres(duplicadas))
  }

  if (nrow(eventos) == 0) stop("Agrega al menos un evento.")

  if (any(is.na(eventos$evento) | !nzchar(trimws(eventos$evento)))) {
    stop("Todos los eventos necesitan un nombre.")
  }

  ev_dup <- unique(eventos$evento[duplicated(eventos$evento)])
  if (length(ev_dup) > 0) {
    stop("Eventos con el mismo nombre: ", unir_nombres(ev_dup))
  }

  if (any(is.na(eventos$monto) | eventos$monto <= 0)) {
    stop("Todos los eventos necesitan un monto mayor a 0.")
  }

  for (i in seq_len(nrow(eventos))) {
    ev <- eventos$evento[i]
    nombres <- c(separar_nombres(eventos$festejados[i]), separar_nombres(eventos$no_participan[i]))
    fuera <- setdiff(nombres, personas)
    if (length(fuera) > 0) {
      stop("En '", ev, "' hay nombres que no están en la lista de personas: ", unir_nombres(fuera), call. = FALSE)
    }
    if (length(setdiff(personas, nombres)) == 0) {
      stop("En '", ev, "' no queda nadie que pague.", call. = FALSE)
    }
  }

  invisible(TRUE)
}

# 4. Cálculo ------

# personas: vector de nombres
# eventos: tibble con evento, monto, festejados, no_participan
#          (festejados y no_participan como texto separado por ";")
# Devuelve una tabla larga: una fila por persona x evento
calcular_reparto <- function(personas, eventos, digitos = 0) {
  eventos <- eventos %>%
    mutate(
      festejados = dplyr::coalesce(as.character(festejados), "")
      , no_participan = dplyr::coalesce(as.character(no_participan), "")
      , monto = as.numeric(monto)
    )

  validar_insumos(personas, eventos)

  cuotas <- eventos %>%
    mutate(
      lista_festejados = purrr::map(festejados, separar_nombres)
      , lista_no_participan = purrr::map(no_participan, separar_nombres)
      , pagadores = purrr::map2(
          lista_festejados
          , lista_no_participan
          , ~ setdiff(personas, c(.x, .y))
        )
      , n_pagadores = lengths(pagadores)
      , cuota = redondear_cuota(monto / n_pagadores, digitos)
    )

  tidyr::expand_grid(
    persona = personas
    , evento = eventos$evento
  ) %>%
    left_join(cuotas, by = "evento") %>%
    mutate(
      rol = dplyr::case_when(
        purrr::map2_lgl(persona, lista_festejados, `%in%`) ~ "festejado"
        , purrr::map2_lgl(persona, lista_no_participan, `%in%`) ~ "no participa"
        , TRUE ~ "paga"
      )
      , aporte = dplyr::if_else(rol == "paga", cuota, 0)
    ) %>%
    select(persona, evento, rol, aporte, monto, n_pagadores, cuota)
}

# Persona x evento, con total por persona
tabla_reparto <- function(detalle) {
  orden_personas <- unique(detalle$persona)

  detalle %>%
    select(persona, evento, aporte) %>%
    a_ancho(evento, aporte) %>%
    mutate(Total = rowSums(across(-persona))) %>%
    arrange(match(persona, orden_personas)) %>%
    rename(Persona = persona)
}

# Una fila por evento: cuánto se junta y la diferencia por redondeo
resumen_eventos <- function(detalle, eventos) {
  detalle %>%
    group_by(evento) %>%
    summarise(
      monto = first(monto)
      , n_pagadores = first(n_pagadores)
      , cuota = first(cuota)
      , recaudado = sum(aporte)
      , .groups = "drop"
    ) %>%
    mutate(diferencia = recaudado - monto) %>%
    left_join(
      eventos %>% select(evento, festejados, no_participan)
      , by = "evento"
    ) %>%
    arrange(match(evento, eventos$evento)) %>%
    select(evento, festejados, no_participan, monto, n_pagadores, cuota, recaudado, diferencia)
}

# 5. Estado: personas, eventos, redondeo y pagos ------

# estado = list(personas, eventos, digitos, pagos)
# pagos: tibble persona, pagado (lgl), fecha (texto)

# Deja una fila de pagos por persona actual (conserva lo ya marcado)
normalizar_pagos <- function(pagos, personas) {
  base <- tibble::tibble(persona = personas)
  if (is.null(pagos) || nrow(pagos) == 0) {
    return(base %>% mutate(pagado = FALSE, fecha = ""))
  }
  base %>%
    left_join(
      pagos %>%
        mutate(
          pagado = as.character(pagado) %in% c("TRUE", "si", "sí", "1")
          , fecha = dplyr::coalesce(as.character(fecha), "")
        ) %>%
        distinct(persona, .keep_all = TRUE)
      , by = "persona"
    ) %>%
    mutate(
      pagado = dplyr::coalesce(pagado, FALSE)
      , fecha = dplyr::if_else(pagado, dplyr::coalesce(fecha, ""), "")
    )
}

nuevo_estado <- function(personas, eventos, digitos = 0, pagos = NULL) {
  list(
    personas = personas
    , eventos = eventos %>%
        mutate(
          evento = as.character(evento)
          , monto = as.numeric(monto)
          , festejados = dplyr::coalesce(as.character(festejados), "")
          , no_participan = dplyr::coalesce(as.character(no_participan), "")
        ) %>%
        select(evento, monto, festejados, no_participan)
    , digitos = as.numeric(digitos)
    , pagos = normalizar_pagos(pagos, personas)
  )
}

# Estado -> tablas planas (mismas hojas en Excel y en Google Sheets)
estado_a_tablas <- function(estado) {
  list(
    Personas = tibble::tibble(persona = estado$personas)
    , Eventos = estado$eventos
    , Parametros = tibble::tibble(
        parametro = c("digitos_redondeo", "metodo_redondeo")
        , valor = c(as.character(estado$digitos), "janitor::round_half_up")
      )
    , Pagos = estado$pagos %>%
        mutate(pagado = dplyr::if_else(pagado, "si", "no"))
  )
}

# Tablas planas (todo como texto) -> estado
tablas_a_estado <- function(tablas) {
  if (is.null(tablas$Personas) || is.null(tablas$Eventos)) {
    stop("Faltan las hojas Personas y/o Eventos.", call. = FALSE)
  }

  personas <- as.character(tablas$Personas$persona) %>%
    trimws() %>%
    purrr::discard(~ is.na(.x) | .x == "")

  digitos <- 0
  if (!is.null(tablas$Parametros)) {
    valor <- tablas$Parametros$valor[tablas$Parametros$parametro == "digitos_redondeo"]
    if (length(valor) == 1 && !is.na(suppressWarnings(as.numeric(valor)))) {
      digitos <- as.numeric(valor)
    }
  }

  nuevo_estado(personas, tablas$Eventos, digitos, tablas$Pagos)
}

# Marca o desmarca el pago de una persona
marcar_pago <- function(estado, persona, pagado = TRUE, fecha = format(Sys.time(), "%d-%m-%Y %H:%M")) {
  if (!persona %in% estado$pagos$persona) {
    stop("'", persona, "' no está en la lista de personas.", call. = FALSE)
  }
  fila <- estado$pagos$persona == persona
  estado$pagos$pagado[fila] <- pagado
  estado$pagos$fecha[fila] <- if (pagado) fecha else ""
  estado
}

# 6. Exportar a Excel ------

# Hojas:
#  - Reparto: persona x evento, Total (fórmula) y Transferido (si/no según pagos)
#  - Resumen: una fila por evento
#  - Personas, Eventos, Parametros, Pagos: el estado, para volver a cargarlo
exportar_excel <- function(estado, archivo, transferencia = datos_transferencia()) {
  personas <- estado$personas
  eventos <- estado$eventos
  detalle <- calcular_reparto(personas, eventos, estado$digitos)
  tabla <- tabla_reparto(detalle)
  resumen <- resumen_eventos(detalle, eventos)
  pagos <- normalizar_pagos(estado$pagos, personas)

  wb <- openxlsx::createWorkbook()
  fmt_pesos <- openxlsx::createStyle(numFmt = "\"$\"#,##0")
  fmt_header <- openxlsx::createStyle(
    textDecoration = "bold"
    , fgFill = "#DDEBF7"
    , border = "bottom"
  )
  fmt_total <- openxlsx::createStyle(textDecoration = "bold", border = "top")

  # 6.1 Reparto ------
  openxlsx::addWorksheet(wb, "Reparto")
  n_ev <- nrow(eventos)
  n_per <- length(personas)
  fila_total <- n_per + 2
  col_total <- n_ev + 2
  col_transf <- n_ev + 3
  letra <- function(i) openxlsx::int2col(i)

  hoja <- tabla %>%
    select(-Total) %>%
    mutate(
      Total = NA_real_
      , Transferido = dplyr::if_else(pagos$pagado[match(Persona, pagos$persona)], "si", "no")
    )
  openxlsx::writeData(wb, "Reparto", hoja, headerStyle = fmt_header)

  # Total por persona como fórmula, para que se recalcule si editan una celda
  formulas_fila <- paste0(
    "SUM(", letra(2), 2:(n_per + 1), ":", letra(n_ev + 1), 2:(n_per + 1), ")"
  )
  openxlsx::writeFormula(wb, "Reparto", formulas_fila, startCol = col_total, startRow = 2)

  # Fila de totales
  openxlsx::writeData(wb, "Reparto", "Total", startCol = 1, startRow = fila_total)
  for (j in 2:col_total) {
    openxlsx::writeFormula(
      wb, "Reparto"
      , paste0("SUM(", letra(j), "2:", letra(j), n_per + 1, ")")
      , startCol = j
      , startRow = fila_total
    )
  }
  openxlsx::addStyle(wb, "Reparto", fmt_total, rows = fila_total, cols = 1:col_transf, gridExpand = TRUE)
  openxlsx::addStyle(
    wb, "Reparto", fmt_pesos
    , rows = 2:fila_total
    , cols = 2:col_total
    , gridExpand = TRUE
    , stack = TRUE
  )

  # Transferido: lista si/no con color
  rango_transf <- paste0(letra(col_transf), "2:", letra(col_transf), n_per + 1)
  openxlsx::addWorksheet(wb, "Listas", visible = FALSE)
  openxlsx::writeData(wb, "Listas", c("si", "no"), colNames = FALSE)
  # suppressWarnings: openxlsx emite un aviso interno de sprintf, el archivo queda bien
  suppressWarnings(
    openxlsx::dataValidation(
      wb, "Reparto"
      , cols = col_transf
      , rows = 2:(n_per + 1)
      , type = "list"
      , value = "'Listas'!$A$1:$A$2"
    )
  )
  openxlsx::conditionalFormatting(
    wb, "Reparto"
    , cols = col_transf
    , rows = 2:(n_per + 1)
    , type = "contains"
    , rule = "si"
    , style = openxlsx::createStyle(bgFill = "#C6EFCE", fontColour = "#006100")
  )
  openxlsx::conditionalFormatting(
    wb, "Reparto"
    , cols = col_transf
    , rows = 2:(n_per + 1)
    , type = "contains"
    , rule = "no"
    , style = openxlsx::createStyle(bgFill = "#FFC7CE", fontColour = "#9C0006")
  )

  # Estado de las transferencias
  col_estado <- col_transf + 2
  openxlsx::writeData(wb, "Reparto", "Estado", startCol = col_estado, startRow = 1)
  openxlsx::addStyle(wb, "Reparto", fmt_header, rows = 1, cols = col_estado)
  openxlsx::writeFormula(
    wb, "Reparto"
    , paste0(
        "IF(COUNTIF(", rango_transf, ",\"no\")=0,\"Todos transfirieron\",\"Faltan \"&COUNTIF("
        , rango_transf, ",\"no\")&\" por transferir\")"
      )
    , startCol = col_estado
    , startRow = 2
  )

  # Datos de transferencia (desde .Renviron), debajo del estado
  if (nrow(transferencia) > 0) {
    openxlsx::writeData(
      wb, "Reparto"
      , transferencia %>% rename(`Datos transferencia` = campo, ` ` = valor)
      , startCol = col_estado
      , startRow = 4
      , headerStyle = fmt_header
    )
  }

  openxlsx::setColWidths(wb, "Reparto", cols = 1:col_transf, widths = "auto")
  openxlsx::setColWidths(wb, "Reparto", cols = col_estado, widths = 22)
  openxlsx::setColWidths(wb, "Reparto", cols = col_estado + 1, widths = 34)
  openxlsx::freezePane(wb, "Reparto", firstRow = TRUE, firstCol = TRUE)

  # 6.2 Resumen ------
  openxlsx::addWorksheet(wb, "Resumen")
  resumen_xl <- resumen %>%
    rename(
      Evento = evento
      , Festejados = festejados
      , `No participan` = no_participan
      , Monto = monto
      , `N° que pagan` = n_pagadores
      , Cuota = cuota
      , Recaudado = recaudado
      , Diferencia = diferencia
    )
  openxlsx::writeData(wb, "Resumen", resumen_xl, headerStyle = fmt_header)
  openxlsx::addStyle(
    wb, "Resumen", fmt_pesos
    , rows = 2:(nrow(resumen) + 1)
    , cols = c(4, 6, 7, 8)
    , gridExpand = TRUE
  )
  openxlsx::setColWidths(wb, "Resumen", cols = 1:ncol(resumen_xl), widths = "auto")

  # 6.3 Estado (para volver a cargarlo) ------
  tablas <- estado_a_tablas(nuevo_estado(personas, eventos, estado$digitos, pagos))
  for (nombre in names(tablas)) {
    openxlsx::addWorksheet(wb, nombre)
    openxlsx::writeData(wb, nombre, tablas[[nombre]], headerStyle = fmt_header)
    openxlsx::setColWidths(wb, nombre, cols = 1:ncol(tablas[[nombre]]), widths = "auto")
  }

  openxlsx::saveWorkbook(wb, archivo, overwrite = TRUE)
  invisible(archivo)
}

# 7. Leer estado desde un Excel (exportado o de guardado local) ------
leer_tablas_excel <- function(archivo) {
  hojas <- readxl::excel_sheets(archivo)
  c("Personas", "Eventos", "Parametros", "Pagos") %>%
    intersect(hojas) %>%
    purrr::set_names() %>%
    purrr::map(~ readxl::read_excel(archivo, sheet = .x, col_types = "text"))
}

leer_config <- function(archivo) {
  tablas_a_estado(leer_tablas_excel(archivo))
}
