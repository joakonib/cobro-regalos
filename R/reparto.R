# Funciones para repartir regalos entre compañeros de trabajo
# Lógica pura (sin Shiny): la usan app.R, script_reparto.R y los tests.

# 1. Paquetes ------
pacman::p_load(dplyr, tidyr, purrr, tibble, janitor, openxlsx, readxl)

# Paleta "gatito naranjo" (la usan la app y el Excel)
paleta <- list(
  naranja = "#E8832A"
  , naranja_oscuro = "#B85C14"
  , durazno = "#FBE3CB"
  , crema = "#FFF8F1"
  , tinta = "#3B2A1E"
  , linea = "#F0DCC6"
  , pendiente_fondo = "#FDE2D3"
  , pendiente_texto = "#9A3412"
  , listo_fondo = "#E3F1E7"
  , listo_texto = "#1E5B34"
)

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
  x <- x[!is.na(x) & nzchar(x)]
  if (length(x) == 0) return("")
  paste(x, collapse = "; ")
}

# Redondeo escolar: la mitad sube. round() de R redondea al par (round(2.5) = 2).
# digitos = 0 al peso, -1 a la decena, -2 a la centena, -3 al mil
redondear_cuota <- function(x, digitos = 0) {
  janitor::round_half_up(x, digits = digitos)
}

formato_pesos <- function(x) {
  signo <- ifelse(x < 0, "-$", "$")
  paste0(signo, format(abs(round(x)), big.mark = ".", decimal.mark = ",", scientific = FALSE, trim = TRUE))
}

# Tabla larga -> ancha (variables sin comillas)
a_ancho <- function(df, columna, valor) {
  df %>%
    tidyr::pivot_wider(
      names_from = {{ columna }}
      , values_from = {{ valor }}
    )
}

# 3. Regalos y datos de transferencia ------

# Columnas de cada regalo. Cada uno tiene sus propios datos de transferencia
# y su propia lista de quienes ya transfirieron.
#   evento, monto, festejados, no_participan, transferidos, datos_transferencia, cerrado
# (festejados, no_participan y transferidos: nombres separados por ";")
# cerrado = TRUE: regalo cerrado, todo cancelado (todos cuentan como transferidos)
normalizar_eventos <- function(eventos) {
  texto <- c("festejados", "no_participan", "transferidos", "datos_transferencia")
  for (col in texto) {
    if (!col %in% names(eventos)) eventos[[col]] <- ""
  }
  if (!"cerrado" %in% names(eventos)) eventos$cerrado <- FALSE
  eventos %>%
    mutate(
      evento = trimws(as.character(evento))
      , monto = as.numeric(monto)
      , across(all_of(texto), ~ dplyr::coalesce(as.character(.x), ""))
      , cerrado = dplyr::coalesce(as.character(cerrado) %in% c("TRUE", "si", "sí", "1"), FALSE)
    ) %>%
    select(evento, monto, all_of(texto), cerrado)
}

campos_transferencia <- c(
  "nombre" = "TRANSF_NOMBRE"
  , "rut" = "TRANSF_RUT"
  , "banco" = "TRANSF_BANCO"
  , "tipo_cuenta" = "TRANSF_TIPO_CUENTA"
  , "numero_cuenta" = "TRANSF_NUMERO_CUENTA"
  , "correo" = "TRANSF_CORREO"
)

# Datos de transferencia por defecto para regalos nuevos (variables TRANSF_* de .Renviron),
# una línea por dato, como en el recuadro del Excel original
transferencia_por_defecto <- function(archivo = ".Renviron") {
  if (file.exists(archivo)) readRenviron(archivo)
  lineas <- unname(Sys.getenv(campos_transferencia))
  paste(lineas[nzchar(trimws(lineas))], collapse = "\n")
}

texto_transferencia <- function(datos) {
  datos <- trimws(dplyr::coalesce(datos, ""))
  if (!nzchar(datos)) return("DATOS TRANSFERENCIA\n(sin datos)")
  paste0("DATOS TRANSFERENCIA\n", datos)
}

# 4. Validación ------
validar_insumos <- function(personas, eventos) {
  if (length(personas) == 0) stop("Agrega al menos una persona.", call. = FALSE)

  duplicadas <- unique(personas[duplicated(personas)])
  if (length(duplicadas) > 0) {
    stop("Personas repetidas: ", unir_nombres(duplicadas), call. = FALSE)
  }

  if (nrow(eventos) == 0) stop("Agrega al menos un regalo.", call. = FALSE)

  if (any(is.na(eventos$evento) | !nzchar(trimws(eventos$evento)))) {
    stop("Todos los regalos necesitan un nombre.", call. = FALSE)
  }

  ev_dup <- unique(eventos$evento[duplicated(eventos$evento)])
  if (length(ev_dup) > 0) {
    stop("Regalos con el mismo nombre: ", unir_nombres(ev_dup), call. = FALSE)
  }

  if (any(is.na(eventos$monto) | eventos$monto <= 0)) {
    stop("Todos los regalos necesitan un monto mayor a 0.", call. = FALSE)
  }

  for (i in seq_len(nrow(eventos))) {
    ev <- eventos$evento[i]
    no_pagan <- c(separar_nombres(eventos$festejados[i]), separar_nombres(eventos$no_participan[i]))
    fuera <- setdiff(no_pagan, personas)
    if (length(fuera) > 0) {
      stop("En '", ev, "' hay nombres que no están en la lista de personas: ", unir_nombres(fuera), call. = FALSE)
    }
    if (length(setdiff(personas, no_pagan)) == 0) {
      stop("En '", ev, "' no queda nadie que pague.", call. = FALSE)
    }
  }

  invisible(TRUE)
}

# 5. Cálculo ------

# Quiénes pagan un regalo
pagadores <- function(personas, festejados, no_participan) {
  setdiff(personas, c(separar_nombres(festejados), separar_nombres(no_participan)))
}

# personas: vector de nombres; eventos: ver normalizar_eventos()
# Devuelve una fila por persona x regalo
calcular_reparto <- function(personas, eventos, digitos = 0) {
  eventos <- normalizar_eventos(eventos)
  validar_insumos(personas, eventos)

  cuotas <- eventos %>%
    mutate(
      lista_pagan = purrr::map2(festejados, no_participan, ~ pagadores(personas, .x, .y))
      , n_pagadores = lengths(lista_pagan)
      , cuota = redondear_cuota(monto / n_pagadores, digitos)
      , lista_transfirieron = purrr::map(transferidos, separar_nombres)
    )

  tidyr::expand_grid(
    persona = personas
    , evento = eventos$evento
  ) %>%
    left_join(cuotas, by = "evento") %>%
    mutate(
      paga = purrr::map2_lgl(persona, lista_pagan, `%in%`)
      , aporte = dplyr::if_else(paga, cuota, 0)
      , transfirio = paga & (cerrado | purrr::map2_lgl(persona, lista_transfirieron, `%in%`))
      , pendiente = dplyr::if_else(paga & !transfirio, cuota, 0)
    ) %>%
    select(persona, evento, paga, aporte, transfirio, pendiente, monto, n_pagadores, cuota, cerrado)
}

# Persona x regalo + Total a transferir + Pendiente
tabla_reparto <- function(detalle) {
  orden_personas <- unique(detalle$persona)
  pendiente <- detalle %>%
    group_by(persona) %>%
    summarise(Pendiente = sum(pendiente), .groups = "drop")

  detalle %>%
    select(persona, evento, aporte) %>%
    a_ancho(evento, aporte) %>%
    mutate(`Total a transferir` = rowSums(across(-persona))) %>%
    left_join(pendiente, by = "persona") %>%
    arrange(match(persona, orden_personas)) %>%
    rename(Persona = persona)
}

# Una fila por regalo: cuota, cuánto se junta, quiénes faltan
resumen_eventos <- function(detalle, eventos) {
  detalle %>%
    group_by(evento) %>%
    summarise(
      monto = first(monto)
      , n_pagadores = first(n_pagadores)
      , cuota = first(cuota)
      , recaudado = sum(aporte)
      , n_transfirieron = sum(transfirio)
      , faltan = list(persona[paga & !transfirio])
      , por_recaudar = sum(pendiente)
      , cerrado = first(cerrado)
      , .groups = "drop"
    ) %>%
    mutate(diferencia = recaudado - monto) %>%
    arrange(match(evento, eventos$evento))
}

# El acusete de un regalo
faltan_por_transferir <- function(detalle, ev) {
  detalle %>%
    filter(evento == ev, paga, !transfirio) %>%
    pull(persona)
}

texto_faltan <- function(faltan, cerrado = FALSE) {
  if (cerrado) return("Cerrado: todo cancelado")
  if (length(faltan) == 0) return("Todos transfirieron")
  paste0("Faltan por transferir: ", paste(faltan, collapse = ", "))
}

# 6. Exportar Excel: una pestaña por regalo + Resumen ------
#
# Cada pestaña de regalo tiene la estructura de la hoja original:
#   A: Persona | B: Monto a transferir | C: Transferido (si/no); fila Total = monto
#   E1: para quién; E4: "Faltan por transferir: ..." (se actualiza solo); E14: DATOS TRANSFERENCIA
# Resumen: cuánto pone cada persona en total, lo pendiente (fórmulas que leen cada
# pestaña) y el estado de cada regalo.

# Nombre de pestaña válido en Excel (máx. 31 caracteres, sin []:*?/\) y único
nombres_hojas <- function(eventos) {
  base <- eventos %>%
    gsub("[\\[\\]:*?/\\\\]", "", ., perl = TRUE) %>%
    trimws() %>%
    substr(1, 28)
  base[!nzchar(base)] <- "Regalo"
  reservados <- c("Resumen", "Listas", "_personas", "_regalos")
  hojas <- character(0)
  for (b in base) {
    nombre <- b
    i <- 2
    while (tolower(nombre) %in% tolower(c(hojas, reservados))) {
      nombre <- paste0(b, " ", i)
      i <- i + 1
    }
    hojas <- c(hojas, nombre)
  }
  hojas
}

ref_hoja <- function(hoja) paste0("'", gsub("'", "''", hoja), "'!")

exportar_excel <- function(personas, eventos, digitos, archivo) {
  eventos <- normalizar_eventos(eventos)
  detalle <- calcular_reparto(personas, eventos, digitos)
  hojas <- nombres_hojas(eventos$evento)
  letra <- function(i) openxlsx::int2col(i)

  wb <- openxlsx::createWorkbook()

  fmt_header <- openxlsx::createStyle(
    textDecoration = "bold"
    , fgFill = paleta$durazno
    , fontColour = paleta$tinta
    , border = "bottom"
    , borderColour = paleta$naranja
    , borderStyle = "medium"
  )
  fmt_total <- openxlsx::createStyle(textDecoration = "bold", border = "top", borderColour = paleta$naranja)
  fmt_pesos <- openxlsx::createStyle(numFmt = "\"$\"#,##0")
  fmt_caja <- openxlsx::createStyle(
    wrapText = TRUE
    , valign = "top"
    , border = "TopBottomLeftRight"
    , borderColour = paleta$naranja
  )
  fmt_titulo <- openxlsx::createStyle(textDecoration = "bold", fontSize = 13, fontColour = paleta$naranja_oscuro)
  estilo_si <- openxlsx::createStyle(bgFill = paleta$listo_fondo, fontColour = paleta$listo_texto)
  estilo_no <- openxlsx::createStyle(bgFill = paleta$pendiente_fondo, fontColour = paleta$pendiente_texto)

  colorear <- function(hoja, cols, rows, si = "si", no = "no") {
    openxlsx::conditionalFormatting(wb, hoja, cols = cols, rows = rows, type = "contains", rule = si, style = estilo_si)
    openxlsx::conditionalFormatting(wb, hoja, cols = cols, rows = rows, type = "contains", rule = no, style = estilo_no)
  }

  # 6.1 Resumen (se llena al final, pero va primero) ------
  openxlsx::addWorksheet(wb, "Resumen", tabColour = paleta$naranja)
  openxlsx::addWorksheet(wb, "Listas", visible = FALSE)
  openxlsx::writeData(wb, "Listas", c("si", "no"), colNames = FALSE)

  # 6.2 Una pestaña por regalo ------
  for (j in seq_len(nrow(eventos))) {
    ev <- eventos[j, ]
    hoja <- hojas[j]
    d <- detalle %>% filter(evento == ev$evento, paga)
    n <- nrow(d)
    filas <- 2:(n + 1)
    fila_total <- n + 2

    openxlsx::addWorksheet(wb, hoja, tabColour = if (ev$cerrado) paleta$listo_texto else paleta$durazno)
    openxlsx::writeData(wb, hoja, t(c("Persona", "Monto a transferir", "Transferido")), colNames = FALSE)
    openxlsx::addStyle(wb, hoja, fmt_header, rows = 1, cols = 1:3)
    openxlsx::writeData(wb, hoja, c(d$persona, "Total"), startCol = 1, startRow = 2)

    formula <- paste0("ROUND(B$", fila_total, "/", n, ",", digitos, ")")
    openxlsx::writeFormula(wb, hoja, rep(formula, n), startCol = 2, startRow = 2)
    openxlsx::writeData(wb, hoja, ev$monto, startCol = 2, startRow = fila_total)
    openxlsx::addStyle(wb, hoja, fmt_pesos, rows = 2:fila_total, cols = 2)
    openxlsx::addStyle(wb, hoja, fmt_total, rows = fila_total, cols = 1:3, stack = TRUE)

    openxlsx::writeData(wb, hoja, dplyr::if_else(d$transfirio, "si", "no"), startCol = 3, startRow = 2)
    # suppressWarnings: openxlsx emite un aviso interno de sprintf, el archivo queda bien
    suppressWarnings(openxlsx::dataValidation(
      wb, hoja, cols = 3, rows = filas, type = "list", value = "'Listas'!$A$1:$A$2"
    ))
    colorear(hoja, cols = 3, rows = filas)

    # Para quién
    para <- paste0("Regalo para: ", paste(separar_nombres(ev$festejados), collapse = ", "))
    no_part <- separar_nombres(ev$no_participan)
    openxlsx::writeData(wb, hoja, para, startCol = 5, startRow = 1)
    openxlsx::addStyle(wb, hoja, fmt_titulo, rows = 1, cols = 5)
    if (length(no_part) > 0) {
      openxlsx::writeData(wb, hoja, paste0("No participan: ", paste(no_part, collapse = ", ")), startCol = 5, startRow = 2)
    }

    # Acusete: "Faltan por transferir: ..." (se actualiza al cambiar si/no)
    r_nom <- paste0("A2:A", n + 1)
    r_tr <- paste0("C2:C", n + 1)
    if (ev$cerrado) {
      openxlsx::writeData(wb, hoja, texto_faltan(character(0), cerrado = TRUE), startCol = 5, startRow = 4)
    } else {
      openxlsx::writeFormula(
        wb, hoja
        , paste0(
            "IF(COUNTIF(", r_tr, ",\"no\")=0,\"Todos transfirieron\","
            , "\"Faltan por transferir: \"&_xlfn.TEXTJOIN(\", \",TRUE,IF(", r_tr, "=\"no\",", r_nom, ",\"\")))"
          )
        , startCol = 5
        , startRow = 4
        , array = TRUE
      )
    }
    openxlsx::addStyle(wb, hoja, fmt_caja, rows = 4, cols = 5)
    colorear(hoja, cols = 5, rows = 4, si = "transfirieron", no = "Faltan")
    if (ev$cerrado) {
      openxlsx::addStyle(
        wb, hoja
        , openxlsx::createStyle(fgFill = paleta$listo_fondo, fontColour = paleta$listo_texto, textDecoration = "bold", wrapText = TRUE)
        , rows = 4, cols = 5, stack = TRUE
      )
    }

    # Datos de transferencia de este regalo
    openxlsx::writeData(wb, hoja, "datos", startCol = 5, startRow = 13)
    openxlsx::writeData(wb, hoja, texto_transferencia(ev$datos_transferencia), startCol = 5, startRow = 14)
    openxlsx::addStyle(wb, hoja, fmt_caja, rows = 14, cols = 5)

    openxlsx::setColWidths(wb, hoja, cols = 1:3, widths = c(18, 20, 13))
    openxlsx::setColWidths(wb, hoja, cols = 5, widths = 45)
    openxlsx::setRowHeights(wb, hoja, rows = 4, heights = 45)
    openxlsx::setRowHeights(wb, hoja, rows = 14, heights = 100)
  }

  # 6.3 Resumen ------
  n_per <- length(personas)
  n_ev <- nrow(eventos)
  fila_total <- n_per + 2
  col_total <- n_ev + 2
  col_pend <- n_ev + 3
  col_estado <- col_pend + 2

  openxlsx::writeData(wb, "Resumen", t(c("Persona", eventos$evento, "Total a transferir", "Pendiente")), colNames = FALSE)
  openxlsx::addStyle(wb, "Resumen", fmt_header, rows = 1, cols = 1:col_pend)
  openxlsx::writeData(wb, "Resumen", c(personas, "Total"), startCol = 1, startRow = 2)

  for (j in seq_len(n_ev)) {
    aportes <- detalle %>% filter(evento == eventos$evento[j]) %>% arrange(match(persona, personas))
    openxlsx::writeData(wb, "Resumen", aportes$aporte, startCol = j + 1, startRow = 2)
  }

  for (i in c(2:(n_per + 1), fila_total)) {
    openxlsx::writeFormula(
      wb, "Resumen"
      , paste0("SUM(", letra(2), i, ":", letra(n_ev + 1), i, ")")
      , startCol = col_total
      , startRow = i
    )
  }
  for (j in 2:(n_ev + 1)) {
    openxlsx::writeFormula(
      wb, "Resumen"
      , paste0("SUM(", letra(j), "2:", letra(j), n_per + 1, ")")
      , startCol = j
      , startRow = fila_total
    )
  }

  # Pendiente: suma, en cada pestaña, lo que la persona aún tiene en "no"
  for (i in 2:(n_per + 1)) {
    partes <- purrr::map_chr(hojas, function(h) {
      r <- ref_hoja(h)
      paste0("SUMIFS(", r, "$B:$B,", r, "$A:$A,$A", i, ",", r, "$C:$C,\"no\")")
    })
    openxlsx::writeFormula(wb, "Resumen", paste(partes, collapse = "+"), startCol = col_pend, startRow = i)
  }
  openxlsx::writeFormula(
    wb, "Resumen"
    , paste0("SUM(", letra(col_pend), "2:", letra(col_pend), n_per + 1, ")")
    , startCol = col_pend
    , startRow = fila_total
  )
  openxlsx::addStyle(wb, "Resumen", fmt_pesos, rows = 2:fila_total, cols = 2:col_pend, gridExpand = TRUE)
  openxlsx::addStyle(wb, "Resumen", fmt_total, rows = fila_total, cols = 1:col_pend, gridExpand = TRUE, stack = TRUE)
  openxlsx::conditionalFormatting(
    wb, "Resumen", cols = col_pend, rows = 2:(n_per + 1), rule = ">0", style = estilo_no
  )

  # Estado de cada regalo (enlazado a su pestaña)
  openxlsx::writeData(wb, "Resumen", t(c("Regalo", "Estado")), startCol = col_estado, startRow = 1, colNames = FALSE)
  openxlsx::addStyle(wb, "Resumen", fmt_header, rows = 1, cols = col_estado + 0:1)
  openxlsx::writeData(wb, "Resumen", eventos$evento, startCol = col_estado, startRow = 2)
  openxlsx::writeFormula(wb, "Resumen", paste0(ref_hoja(hojas), "E4"), startCol = col_estado + 1, startRow = 2)
  openxlsx::addStyle(
    wb, "Resumen", openxlsx::createStyle(wrapText = TRUE, valign = "top")
    , rows = 2:(n_ev + 1), cols = col_estado + 1, gridExpand = TRUE
  )
  colorear("Resumen", cols = col_estado + 1, rows = 2:(n_ev + 1), si = "transfirieron", no = "Faltan")
  openxlsx::conditionalFormatting(
    wb, "Resumen", cols = col_estado + 1, rows = 2:(n_ev + 1), type = "contains", rule = "Cerrado", style = estilo_si
  )

  openxlsx::setColWidths(wb, "Resumen", cols = 1:col_pend, widths = "auto")
  openxlsx::setColWidths(wb, "Resumen", cols = col_estado + 0:1, widths = c(22, 55))
  openxlsx::freezePane(wb, "Resumen", firstRow = TRUE, firstCol = TRUE)

  # 6.4 Datos para volver a cargar el cobro en la app (ocultos) ------
  openxlsx::addWorksheet(wb, "_personas", visible = FALSE)
  openxlsx::writeData(wb, "_personas", tibble::tibble(persona = personas))
  openxlsx::addWorksheet(wb, "_regalos", visible = FALSE)
  openxlsx::writeData(
    wb, "_regalos"
    , eventos %>%
        select(evento, monto, festejados, no_participan, datos_transferencia) %>%
        mutate(cerrado = dplyr::if_else(eventos$cerrado, "si", "no"), hoja = hojas, digitos = digitos)
  )

  openxlsx::activeSheet(wb) <- 1
  openxlsx::saveWorkbook(wb, archivo, overwrite = TRUE)
  invisible(archivo)
}

# 7. Leer un Excel de cobro ------
#
# Lee el formato nuevo (una pestaña por regalo) y también la hoja única original
# (Persona | regalos | Total a transferir | Transferido).
# Lo que se haya marcado "si" directamente en el Excel se respeta.
leer_excel <- function(archivo) {
  hojas <- readxl::excel_sheets(archivo)
  if (all(c("_personas", "_regalos") %in% hojas)) {
    return(leer_excel_por_regalo(archivo))
  }
  leer_excel_hoja_unica(archivo, hojas[1])
}

leer_excel_por_regalo <- function(archivo) {
  personas <- readxl::read_excel(archivo, sheet = "_personas", col_types = "text")$persona %>%
    trimws() %>%
    purrr::discard(~ is.na(.x) | .x == "")
  config <- readxl::read_excel(archivo, sheet = "_regalos", col_types = "text")

  eventos <- purrr::map_dfr(seq_len(nrow(config)), function(j) {
    hoja <- readxl::read_excel(archivo, sheet = config$hoja[j], range = readxl::cell_cols("A:C"), col_types = "text")
    fila_total <- which(trimws(hoja[[1]]) == "Total")[1]
    pagan <- hoja[seq_len(fila_total - 1), ]
    monto <- suppressWarnings(as.numeric(hoja[[2]][fila_total]))

    tibble::tibble(
      evento = config$evento[j]
      , monto = dplyr::coalesce(monto, as.numeric(config$monto[j]))
      , festejados = config$festejados[j]
      , no_participan = config$no_participan[j]
      , transferidos = unir_nombres(pagan[[1]][tolower(trimws(pagan[[3]])) %in% c("si", "sí")])
      , datos_transferencia = config$datos_transferencia[j]
      , cerrado = if ("cerrado" %in% names(config)) config$cerrado[j] else "no"
    )
  })

  digitos <- suppressWarnings(as.numeric(config$digitos[1]))
  list(personas = personas, eventos = normalizar_eventos(eventos), digitos = dplyr::coalesce(digitos, 0))
}

# Hoja única original. Quien tiene 0 en un regalo queda como festejado (no paga).
# El "si" de Transferido se aplica a todos los regalos de esa hoja.
leer_excel_hoja_unica <- function(archivo, hoja) {
  datos <- readxl::read_excel(archivo, sheet = hoja, col_names = FALSE, col_types = "text", .name_repair = "minimal")
  encabezado <- as.character(unlist(datos[1, ]))
  col_total <- which(trimws(encabezado) == "Total a transferir")
  col_transf <- which(trimws(encabezado) == "Transferido")
  if (length(col_total) != 1 || col_total < 3) {
    stop("No reconozco el formato: falta la columna 'Total a transferir' o las pestañas de regalos.", call. = FALSE)
  }

  nombres_col_a <- as.character(datos[[1]])
  fila_total <- which(trimws(nombres_col_a) == "Total")[1]
  if (is.na(fila_total)) stop("No encontré la fila 'Total' en la columna A.", call. = FALSE)

  filas <- 2:(fila_total - 1)
  personas <- trimws(nombres_col_a[filas])

  transferidos <- character(0)
  if (length(col_transf) == 1) {
    estado <- tolower(trimws(as.character(datos[[col_transf]][filas])))
    transferidos <- personas[estado %in% c("si", "sí")]
  }

  eventos <- purrr::map_dfr(2:(col_total - 1), function(col) {
    valores <- suppressWarnings(as.numeric(datos[[col]][filas]))
    no_pagan <- personas[!is.na(valores) & valores == 0]
    tibble::tibble(
      evento = encabezado[col]
      , monto = suppressWarnings(as.numeric(datos[[col]][fila_total]))
      , festejados = unir_nombres(no_pagan)
      , no_participan = ""
      , transferidos = unir_nombres(setdiff(transferidos, no_pagan))
      , datos_transferencia = ""
    )
  })

  list(personas = personas, eventos = normalizar_eventos(eventos), digitos = 0)
}
