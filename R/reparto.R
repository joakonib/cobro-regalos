# Funciones para repartir regalos entre compañeros de trabajo
# Lógica pura (sin Shiny): la usan app.R, script_reparto.R y los tests.

# 1. Paquetes ------
pacman::p_load(dplyr, tidyr, purrr, tibble, janitor, openxlsx, readxl, zip)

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
#   evento, monto, festejados, no_participan, transferidos, datos_transferencia, pagado
# (festejados, no_participan y transferidos: nombres separados por ";")
# pagado = TRUE: regalo pagado, todo cancelado (todos cuentan como transferidos)
normalizar_eventos <- function(eventos) {
  texto <- c("festejados", "no_participan", "transferidos", "datos_transferencia")
  for (col in texto) {
    if (!col %in% names(eventos)) eventos[[col]] <- ""
  }
  if (!"pagado" %in% names(eventos)) eventos$pagado <- FALSE
  eventos %>%
    mutate(
      evento = trimws(as.character(evento))
      , monto = as.numeric(monto)
      , across(all_of(texto), ~ dplyr::coalesce(as.character(.x), ""))
      , pagado = dplyr::coalesce(as.character(pagado) %in% c("TRUE", "si", "sí", "1"), FALSE)
    ) %>%
    select(evento, monto, all_of(texto), pagado)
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
      , transfirio = paga & (pagado | purrr::map2_lgl(persona, lista_transfirieron, `%in%`))
      , pendiente = dplyr::if_else(paga & !transfirio, cuota, 0)
    ) %>%
    select(persona, evento, paga, aporte, transfirio, pendiente, monto, n_pagadores, cuota, pagado)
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
      , pagado = first(pagado)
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

texto_pagado <- "Pagado: todo cancelado"

texto_faltan <- function(faltan, pagado = FALSE) {
  if (pagado) return(texto_pagado)
  if (length(faltan) == 0) return("Todos transfirieron")
  paste0("Faltan por transferir: ", paste(faltan, collapse = ", "))
}

# 6. Exportar: un Excel por regalo ------
#
# Hoja visible (la estructura de la hoja original, para un regalo):
#   A: Persona | B: Monto a transferir | C: Transferido (si/no) | fila Total = monto
#   E1: para quién | E3/F3: ¿Pagado? (si/no)
#   E4: acusete con fórmula ("Faltan por transferir: ..." / "Todos transfirieron" / "Pagado: ...")
#   E14: DATOS TRANSFERENCIA de este regalo
# Hojas ocultas: Listas (validación si/no), _personas y _regalo (para volver a cargarlo en la app).

# Nombre de hoja válido en Excel: máx. 31 caracteres, sin []:*?/\
nombre_hoja <- function(x) {
  x <- trimws(substr(gsub("[\\[\\]:*?/\\\\]", "", x, perl = TRUE), 1, 31))
  if (!nzchar(x) || tolower(x) %in% c("listas", "_personas", "_regalo")) x <- "Regalo"
  x
}

# Nombre de archivo: solo letras sin tildes, números y guiones bajos
nombre_archivo <- function(evento, fecha = Sys.Date()) {
  base <- iconv(evento, to = "ASCII//TRANSLIT")
  base <- gsub("[^A-Za-z0-9]+", "_", dplyr::coalesce(base, "regalo"))
  base <- gsub("^_+|_+$", "", tolower(base))
  if (!nzchar(base)) base <- "regalo"
  paste0(base, "_", format(fecha, "%Y-%m-%d"), ".xlsx")
}

# Guarda en el archivo el valor ya calculado de las fórmulas (openxlsx no lo hace).
# Sin esto, Excel en Vista protegida, la vista previa de Teams o el celular muestran
# las celdas vacías. También le pide a Excel recalcular todo al abrir.
# numeros: c(B2 = 2444, ...); textos: c(E4 = "Faltan por transferir: ...")
fijar_valores <- function(archivo, numeros = numeric(0), textos = character(0), hoja_xml = "sheet1.xml") {
  temporal <- file.path(tempdir(), paste0("xlsx_", as.integer(stats::runif(1, 1, 1e9))))
  dir.create(temporal)
  on.exit(unlink(temporal, recursive = TRUE), add = TRUE)
  utils::unzip(archivo, exdir = temporal)

  escapar <- function(x) {
    x %>%
      gsub("&", "&amp;", ., fixed = TRUE) %>%
      gsub("<", "&lt;", ., fixed = TRUE) %>%
      gsub(">", "&gt;", ., fixed = TRUE)
  }

  ruta_hoja <- file.path(temporal, "xl", "worksheets", hoja_xml)
  xml <- paste(readLines(ruta_hoja, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  for (celda in names(numeros)) {
    # número: se quita t="str" (openxlsx marca toda fórmula como texto) y se agrega el valor
    xml <- sub(paste0('(<c r="', celda, '"[^>]*?) t="str"'), "\\1", xml, perl = TRUE)
    xml <- sub(
      paste0('(<c r="', celda, '"[^>]*>)(<f[^>]*>.*?</f>)(</c>)')
      , paste0("\\1\\2<v>", format(numeros[[celda]], scientific = FALSE, trim = TRUE), "</v>\\3")
      , xml
      , perl = TRUE
    )
  }
  for (celda in names(textos)) {
    xml <- sub(
      paste0('(<c r="', celda, '"[^>]*>)(<f[^>]*>.*?</f>)(</c>)')
      , paste0("\\1\\2<v>", gsub("\\", "\\\\", escapar(textos[[celda]]), fixed = TRUE), "</v>\\3")
      , xml
      , perl = TRUE
    )
  }
  writeLines(enc2utf8(xml), ruta_hoja, useBytes = TRUE)

  ruta_libro <- file.path(temporal, "xl", "workbook.xml")
  libro <- paste(readLines(ruta_libro, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  if (!grepl("<calcPr", libro, fixed = TRUE)) {
    ancla <- if (grepl("</definedNames>", libro, fixed = TRUE)) "</definedNames>" else "</sheets>"
    libro <- sub(ancla, paste0(ancla, '<calcPr fullCalcOnLoad="1"/>'), libro, fixed = TRUE)
    writeLines(enc2utf8(libro), ruta_libro, useBytes = TRUE)
  }

  unlink(archivo)
  zip::zip(
    archivo
    , files = list.files(temporal, recursive = TRUE, all.files = TRUE)
    , root = temporal
    , include_directories = FALSE
  )
  invisible(archivo)
}

exportar_regalo <- function(personas, evento, digitos, archivo) {
  ev <- normalizar_eventos(evento)
  if (nrow(ev) != 1) stop("exportar_regalo() recibe un solo regalo.", call. = FALSE)
  d <- calcular_reparto(personas, ev, digitos) %>% filter(paga)

  hoja <- nombre_hoja(ev$evento)
  n <- nrow(d)
  filas <- 2:(n + 1)
  fila_total <- n + 2
  r_nom <- paste0("$A$2:$A$", n + 1)
  r_tr <- paste0("$C$2:$C$", n + 1)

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
    , textDecoration = "bold"
  )
  fmt_titulo <- openxlsx::createStyle(textDecoration = "bold", fontSize = 13, fontColour = paleta$naranja_oscuro)
  estilo_si <- openxlsx::createStyle(bgFill = paleta$listo_fondo, fontColour = paleta$listo_texto)
  estilo_no <- openxlsx::createStyle(bgFill = paleta$pendiente_fondo, fontColour = paleta$pendiente_texto)

  # 6.1 Tabla de cobro ------
  openxlsx::addWorksheet(wb, hoja, tabColour = paleta$naranja)
  openxlsx::writeData(wb, hoja, t(c("Persona", "Monto a transferir", "Transferido")), colNames = FALSE)
  openxlsx::addStyle(wb, hoja, fmt_header, rows = 1, cols = 1:3)
  openxlsx::writeData(wb, hoja, c(d$persona, "Total"), startCol = 1, startRow = 2)

  formula_cuota <- paste0("ROUND(B$", fila_total, "/", n, ",", digitos, ")")
  openxlsx::writeFormula(wb, hoja, rep(formula_cuota, n), startCol = 2, startRow = 2)
  openxlsx::writeData(wb, hoja, ev$monto, startCol = 2, startRow = fila_total)
  openxlsx::addStyle(wb, hoja, fmt_pesos, rows = 2:fila_total, cols = 2)
  openxlsx::addStyle(wb, hoja, fmt_total, rows = fila_total, cols = 1:3, gridExpand = TRUE, stack = TRUE)
  openxlsx::writeData(wb, hoja, dplyr::if_else(d$transfirio, "si", "no"), startCol = 3, startRow = 2)

  # 6.2 Para quién y ¿Pagado? ------
  openxlsx::writeData(wb, hoja, paste0("Regalo para: ", paste(separar_nombres(ev$festejados), collapse = ", ")), startCol = 5, startRow = 1)
  openxlsx::addStyle(wb, hoja, fmt_titulo, rows = 1, cols = 5)
  no_part <- separar_nombres(ev$no_participan)
  if (length(no_part) > 0) {
    openxlsx::writeData(wb, hoja, paste0("No participan: ", paste(no_part, collapse = ", ")), startCol = 5, startRow = 2)
  }
  openxlsx::writeData(wb, hoja, "¿Pagado? (todo cancelado)", startCol = 5, startRow = 3)
  openxlsx::writeData(wb, hoja, if (ev$pagado) "si" else "no", startCol = 6, startRow = 3)
  openxlsx::addStyle(wb, hoja, openxlsx::createStyle(textDecoration = "bold", halign = "right"), rows = 3, cols = 5)

  # 6.3 Acusete (fórmula) ------
  openxlsx::writeFormula(
    wb, hoja
    , paste0(
        "IF($F$3=\"si\",\"", texto_pagado, "\","
        , "IF(COUNTIF(", r_tr, ",\"no\")=0,\"Todos transfirieron\","
        , "\"Faltan por transferir: \"&_xlfn.TEXTJOIN(\", \",TRUE,IF(", r_tr, "=\"no\",", r_nom, ",\"\"))))"
      )
    , startCol = 5
    , startRow = 4
    , array = TRUE
  )
  openxlsx::mergeCells(wb, hoja, cols = 5:6, rows = 4)
  openxlsx::addStyle(wb, hoja, fmt_caja, rows = 4, cols = 5:6, gridExpand = TRUE)

  # 6.4 Datos de transferencia ------
  openxlsx::writeData(wb, hoja, "datos", startCol = 5, startRow = 13)
  openxlsx::writeData(wb, hoja, texto_transferencia(ev$datos_transferencia), startCol = 5, startRow = 14)
  openxlsx::mergeCells(wb, hoja, cols = 5:6, rows = 14)
  openxlsx::addStyle(
    wb, hoja
    , openxlsx::createStyle(wrapText = TRUE, valign = "top", border = "TopBottomLeftRight", borderColour = paleta$naranja)
    , rows = 14, cols = 5:6, gridExpand = TRUE
  )

  # 6.5 Validación y colores (listas en hoja oculta) ------
  openxlsx::addWorksheet(wb, "Listas", visible = FALSE)
  openxlsx::writeData(wb, "Listas", c("si", "no"), colNames = FALSE)
  # suppressWarnings: openxlsx emite un aviso interno de sprintf, el archivo queda bien
  suppressWarnings({
    openxlsx::dataValidation(wb, hoja, cols = 3, rows = filas, type = "list", value = "'Listas'!$A$1:$A$2")
    openxlsx::dataValidation(wb, hoja, cols = 6, rows = 3, type = "list", value = "'Listas'!$A$1:$A$2")
  })
  for (celda in list(list(cols = 3, rows = filas), list(cols = 6, rows = 3))) {
    openxlsx::conditionalFormatting(wb, hoja, cols = celda$cols, rows = celda$rows, type = "contains", rule = "si", style = estilo_si)
    openxlsx::conditionalFormatting(wb, hoja, cols = celda$cols, rows = celda$rows, type = "contains", rule = "no", style = estilo_no)
  }
  openxlsx::conditionalFormatting(wb, hoja, cols = 5, rows = 4, type = "contains", rule = "Faltan", style = estilo_no)
  openxlsx::conditionalFormatting(wb, hoja, cols = 5, rows = 4, type = "contains", rule = "transfirieron", style = estilo_si)
  openxlsx::conditionalFormatting(wb, hoja, cols = 5, rows = 4, type = "contains", rule = "Pagado", style = estilo_si)

  openxlsx::setColWidths(wb, hoja, cols = c(1:3, 5:6), widths = c(18, 20, 13, 30, 15))
  openxlsx::setRowHeights(wb, hoja, rows = 4, heights = 45)
  openxlsx::setRowHeights(wb, hoja, rows = 14, heights = 100)

  # 6.6 Datos para volver a cargarlo en la app (ocultos) ------
  openxlsx::addWorksheet(wb, "_personas", visible = FALSE)
  openxlsx::writeData(wb, "_personas", tibble::tibble(persona = personas))
  openxlsx::addWorksheet(wb, "_regalo", visible = FALSE)
  openxlsx::writeData(
    wb, "_regalo"
    , ev %>%
        select(evento, monto, festejados, no_participan, datos_transferencia) %>%
        mutate(hoja = hoja, digitos = digitos)
  )

  openxlsx::activeSheet(wb) <- 1
  openxlsx::saveWorkbook(wb, archivo, overwrite = TRUE)

  # 6.7 Valores ya calculados (para que se vean sin recalcular) ------
  fijar_valores(
    archivo
    , numeros = purrr::set_names(d$cuota, paste0("B", filas))
    , textos = c(E4 = texto_faltan(d$persona[!d$transfirio], ev$pagado))
  )
}

# Todos los regalos, cada uno en su archivo. Devuelve las rutas.
exportar_regalos <- function(personas, eventos, digitos, carpeta, fecha = Sys.Date()) {
  eventos <- normalizar_eventos(eventos)
  calcular_reparto(personas, eventos, digitos)   # valida todo antes de escribir
  dir.create(carpeta, showWarnings = FALSE, recursive = TRUE)
  archivos <- file.path(carpeta, make.unique(purrr::map_chr(eventos$evento, nombre_archivo, fecha = fecha), sep = "_"))
  archivos <- sub("\\.xlsx_(\\d+)$", "_\\1.xlsx", archivos)
  for (j in seq_len(nrow(eventos))) {
    exportar_regalo(personas, eventos[j, ], digitos, archivos[j])
  }
  archivos
}

# 7. Leer Excel de regalos ------
#
# Acepta uno o varios archivos: los exportados por la app (uno por regalo) y también
# la hoja única original (Persona | regalos | Total a transferir | Transferido).
# Lo que se haya marcado "si" directamente en el Excel se respeta.
leer_excel <- function(archivos) {
  partes <- purrr::map(archivos, function(archivo) {
    if ("_regalo" %in% readxl::excel_sheets(archivo)) {
      leer_excel_regalo(archivo)
    } else {
      leer_excel_hoja_unica(archivo)
    }
  })

  personas <- unique(unlist(purrr::map(partes, "personas")))
  eventos <- purrr::map_dfr(partes, "eventos")
  digitos <- partes[[1]]$digitos
  list(personas = personas, eventos = normalizar_eventos(eventos), digitos = digitos)
}

leer_excel_regalo <- function(archivo) {
  personas <- readxl::read_excel(archivo, sheet = "_personas", col_types = "text")$persona %>%
    trimws() %>%
    purrr::discard(~ is.na(.x) | .x == "")
  config <- readxl::read_excel(archivo, sheet = "_regalo", col_types = "text")

  tabla <- readxl::read_excel(archivo, sheet = config$hoja[1], range = readxl::cell_cols("A:C"), col_types = "text")
  fila_total <- which(trimws(tabla[[1]]) == "Total")[1]
  pagan <- tabla[seq_len(fila_total - 1), ]
  monto <- suppressWarnings(as.numeric(tabla[[2]][fila_total]))
  pagado <- readxl::read_excel(archivo, sheet = config$hoja[1], range = "F3", col_names = FALSE, col_types = "text", .name_repair = "minimal")

  eventos <- tibble::tibble(
    evento = config$evento[1]
    , monto = dplyr::coalesce(monto, as.numeric(config$monto[1]))
    , festejados = config$festejados[1]
    , no_participan = config$no_participan[1]
    , transferidos = unir_nombres(pagan[[1]][tolower(trimws(pagan[[3]])) %in% c("si", "sí")])
    , datos_transferencia = config$datos_transferencia[1]
    , pagado = if (nrow(pagado) > 0) pagado[[1]][1] else "no"
  )

  digitos <- suppressWarnings(as.numeric(config$digitos[1]))
  list(personas = personas, eventos = normalizar_eventos(eventos), digitos = dplyr::coalesce(digitos, 0))
}

# Hoja única original. Quien tiene 0 en un regalo queda como festejado (no paga).
# El "si" de Transferido se aplica a todos los regalos de esa hoja.
leer_excel_hoja_unica <- function(archivo) {
  hoja <- readxl::excel_sheets(archivo)[1]
  datos <- readxl::read_excel(archivo, sheet = hoja, col_names = FALSE, col_types = "text", .name_repair = "minimal")
  encabezado <- as.character(unlist(datos[1, ]))
  col_total <- which(trimws(encabezado) == "Total a transferir")
  col_transf <- which(trimws(encabezado) == "Transferido")
  if (length(col_total) != 1 || col_total < 3) {
    stop("No reconozco el formato de ", basename(archivo), ".", call. = FALSE)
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
