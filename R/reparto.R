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

# 3. Datos de transferencia ------
campos_transferencia <- c(
  "nombre" = "TRANSF_NOMBRE"
  , "rut" = "TRANSF_RUT"
  , "banco" = "TRANSF_BANCO"
  , "tipo_cuenta" = "TRANSF_TIPO_CUENTA"
  , "numero_cuenta" = "TRANSF_NUMERO_CUENTA"
  , "correo" = "TRANSF_CORREO"
)

# Valores por defecto desde .Renviron (variables TRANSF_*)
transferencia_renviron <- function(archivo = ".Renviron") {
  if (file.exists(archivo)) readRenviron(archivo)
  as.list(Sys.getenv(campos_transferencia)) %>%
    purrr::set_names(names(campos_transferencia))
}

# Texto del recuadro, igual que en el Excel original
texto_transferencia <- function(datos) {
  lineas <- unlist(datos[names(campos_transferencia)])
  lineas <- lineas[!is.na(lineas) & nzchar(trimws(lineas))]
  paste(c("DATOS TRANSFERENCIA", lineas), collapse = "\n")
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

# personas: vector de nombres
# eventos: tibble con evento, monto, festejados, no_participan
#          (festejados y no_participan como texto separado por ";")
# Devuelve una fila por persona x regalo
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
      no_pagan = purrr::map2(festejados, no_participan, ~ c(separar_nombres(.x), separar_nombres(.y)))
      , n_pagadores = purrr::map_int(no_pagan, ~ length(setdiff(personas, .x)))
      , cuota = redondear_cuota(monto / n_pagadores, digitos)
    )

  tidyr::expand_grid(
    persona = personas
    , evento = eventos$evento
  ) %>%
    left_join(cuotas, by = "evento") %>%
    mutate(
      paga = !purrr::map2_lgl(persona, no_pagan, `%in%`)
      , aporte = dplyr::if_else(paga, cuota, 0)
    ) %>%
    select(persona, evento, paga, aporte, monto, n_pagadores, cuota)
}

# Persona x regalo + Total a transferir (como la hoja original)
tabla_reparto <- function(detalle) {
  orden_personas <- unique(detalle$persona)

  detalle %>%
    select(persona, evento, aporte) %>%
    a_ancho(evento, aporte) %>%
    mutate(`Total a transferir` = rowSums(across(-persona))) %>%
    arrange(match(persona, orden_personas)) %>%
    rename(Persona = persona)
}

# Una fila por regalo: cuota, cuánto se junta y la diferencia por redondeo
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
    arrange(match(evento, eventos$evento))
}

# El acusete: quiénes deben algo y no han marcado que transfirieron
faltan_por_transferir <- function(detalle, transferidos) {
  detalle %>%
    group_by(persona) %>%
    summarise(total = sum(aporte), .groups = "drop") %>%
    filter(total > 0, !persona %in% transferidos) %>%
    arrange(match(persona, unique(detalle$persona))) %>%
    pull(persona)
}

texto_faltan <- function(faltan) {
  if (length(faltan) == 0) return("Todos transfirieron")
  paste0("Faltan por transferir: ", paste(faltan, collapse = ", "))
}

# 6. Exportar Excel (estructura de la hoja original) ------
#
#   A: Persona | B..: un regalo por columna | Total a transferir | Transferido (si/no)
#   Fila "Total": monto de cada regalo; las cuotas son fórmulas que lo dividen
#   G4 (o la columna equivalente): "Faltan por transferir: ..." se actualiza solo
#   Bajo eso: DATOS TRANSFERENCIA
exportar_excel <- function(
  personas
  , eventos
  , digitos
  , archivo
  , transferidos = character(0)
  , transferencia = transferencia_renviron()
  , hoja = "Hoja1"
) {
  detalle <- calcular_reparto(personas, eventos, digitos)
  n_per <- length(personas)
  n_ev <- nrow(eventos)
  letra <- function(i) openxlsx::int2col(i)

  fila_total <- n_per + 2
  col_total <- n_ev + 2
  col_transf <- n_ev + 3
  col_info <- col_transf + 2
  filas_personas <- 2:(n_per + 1)
  rango <- function(col) paste0(letra(col), "2:", letra(col), n_per + 1)

  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, hoja)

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

  # 6.1 Encabezados y nombres ------
  encabezado <- c("Persona", eventos$evento, "Total a transferir", "Transferido")
  openxlsx::writeData(wb, hoja, t(encabezado), colNames = FALSE)
  openxlsx::addStyle(wb, hoja, fmt_header, rows = 1, cols = seq_along(encabezado))
  openxlsx::writeData(wb, hoja, c(personas, "Total"), startCol = 1, startRow = 2)

  # 6.2 Cuotas: fórmula si paga, 0 si no paga ------
  for (j in seq_len(n_ev)) {
    col <- j + 1
    ev <- eventos$evento[j]
    d <- detalle %>% filter(evento == ev)
    formula <- paste0("ROUND(", letra(col), "$", fila_total, "/", d$n_pagadores[1], ",", digitos, ")")

    for (i in seq_len(n_per)) {
      if (d$paga[d$persona == personas[i]]) {
        openxlsx::writeFormula(wb, hoja, formula, startCol = col, startRow = i + 1)
      } else {
        openxlsx::writeData(wb, hoja, 0, startCol = col, startRow = i + 1)
      }
    }
    # Fila Total: el monto del regalo
    openxlsx::writeData(wb, hoja, eventos$monto[j], startCol = col, startRow = fila_total)
  }

  # 6.3 Total a transferir ------
  for (i in c(filas_personas, fila_total)) {
    openxlsx::writeFormula(
      wb, hoja
      , paste0("SUM(", letra(2), i, ":", letra(n_ev + 1), i, ")")
      , startCol = col_total
      , startRow = i
    )
  }
  openxlsx::addStyle(wb, hoja, fmt_pesos, rows = 2:fila_total, cols = 2:col_total, gridExpand = TRUE)
  openxlsx::addStyle(wb, hoja, fmt_total, rows = fila_total, cols = 1:col_transf, gridExpand = TRUE, stack = TRUE)

  # 6.4 Transferido: si/no con lista y colores ------
  openxlsx::writeData(
    wb, hoja
    , dplyr::if_else(personas %in% transferidos, "si", "no")
    , startCol = col_transf
    , startRow = 2
  )
  openxlsx::addWorksheet(wb, "Listas", visible = FALSE)
  openxlsx::writeData(wb, "Listas", c("si", "no"), colNames = FALSE)
  # suppressWarnings: openxlsx emite un aviso interno de sprintf, el archivo queda bien
  suppressWarnings(
    openxlsx::dataValidation(
      wb, hoja
      , cols = col_transf
      , rows = filas_personas
      , type = "list"
      , value = "'Listas'!$A$1:$A$2"
    )
  )
  openxlsx::conditionalFormatting(
    wb, hoja, cols = col_transf, rows = filas_personas, type = "contains", rule = "si"
    , style = openxlsx::createStyle(bgFill = paleta$listo_fondo, fontColour = paleta$listo_texto)
  )
  openxlsx::conditionalFormatting(
    wb, hoja, cols = col_transf, rows = filas_personas, type = "contains", rule = "no"
    , style = openxlsx::createStyle(bgFill = paleta$pendiente_fondo, fontColour = paleta$pendiente_texto)
  )

  # 6.5 Recuadro "Faltan por transferir" (se actualiza solo) ------
  # Quien no paga nada (total 0) no aparece aunque diga "no"
  r_nombres <- rango(1)
  r_transf <- rango(col_transf)
  r_total <- rango(col_total)
  condicion <- paste0("(", r_transf, "=\"no\")*(", r_total, ">0)")
  openxlsx::writeFormula(
    wb, hoja
    , paste0(
        "IF(SUMPRODUCT(", condicion, ")=0,\"Todos transfirieron\","
        , "\"Faltan por transferir: \"&_xlfn.TEXTJOIN(\", \",TRUE,IF(", condicion, "=1,", r_nombres, ",\"\")))"
      )
    , startCol = col_info
    , startRow = 4
    , array = TRUE
  )
  openxlsx::addStyle(wb, hoja, fmt_caja, rows = 4, cols = col_info)
  openxlsx::conditionalFormatting(
    wb, hoja, cols = col_info, rows = 4, type = "contains", rule = "Faltan"
    , style = openxlsx::createStyle(bgFill = paleta$pendiente_fondo, fontColour = paleta$pendiente_texto)
  )
  openxlsx::conditionalFormatting(
    wb, hoja, cols = col_info, rows = 4, type = "contains", rule = "Todos"
    , style = openxlsx::createStyle(bgFill = paleta$listo_fondo, fontColour = paleta$listo_texto)
  )

  # 6.6 Datos de transferencia ------
  openxlsx::writeData(wb, hoja, "datos", startCol = col_info, startRow = 13)
  openxlsx::writeData(wb, hoja, texto_transferencia(transferencia), startCol = col_info, startRow = 14)
  openxlsx::addStyle(wb, hoja, fmt_caja, rows = 14, cols = col_info)
  openxlsx::setRowHeights(wb, hoja, rows = 14, heights = 100)

  openxlsx::setColWidths(wb, hoja, cols = 1:col_transf, widths = "auto")
  openxlsx::setColWidths(wb, hoja, cols = col_info, widths = 45)
  openxlsx::setRowHeights(wb, hoja, rows = 4, heights = 45)

  openxlsx::saveWorkbook(wb, archivo, overwrite = TRUE)
  invisible(archivo)
}

# 7. Leer un Excel con esta estructura (el original o uno exportado) ------
#
# Personas: columna A hasta la fila "Total"
# Regalos: columnas entre "Persona" y "Total a transferir"; monto en la fila Total
# Quien tiene 0 en un regalo queda como "no paga" (festejado)
leer_excel <- function(archivo, hoja = 1) {
  datos <- readxl::read_excel(archivo, sheet = hoja, col_names = FALSE, col_types = "text", .name_repair = "minimal")
  encabezado <- as.character(unlist(datos[1, ]))
  col_total <- which(trimws(encabezado) == "Total a transferir")
  col_transf <- which(trimws(encabezado) == "Transferido")
  if (length(col_total) != 1 || col_total < 3) {
    stop("No encontré la columna 'Total a transferir' en la primera fila.", call. = FALSE)
  }

  nombres_col_a <- as.character(datos[[1]])
  fila_total <- which(trimws(nombres_col_a) == "Total")[1]
  if (is.na(fila_total)) stop("No encontré la fila 'Total' en la columna A.", call. = FALSE)

  filas <- 2:(fila_total - 1)
  personas <- trimws(nombres_col_a[filas])
  cols_ev <- 2:(col_total - 1)

  eventos <- purrr::map_dfr(cols_ev, function(col) {
    valores <- suppressWarnings(as.numeric(datos[[col]][filas]))
    no_pagan <- personas[!is.na(valores) & valores == 0]
    tibble::tibble(
      evento = encabezado[col]
      , monto = suppressWarnings(as.numeric(datos[[col]][fila_total]))
      , festejados = unir_nombres(no_pagan)
      , no_participan = ""
    )
  })

  transferidos <- character(0)
  if (length(col_transf) == 1) {
    estado <- tolower(trimws(as.character(datos[[col_transf]][filas])))
    transferidos <- personas[estado %in% c("si", "sí")]
  }

  list(personas = personas, eventos = eventos, transferidos = transferidos)
}
