# Dónde se guarda el estado compartido (personas, eventos, redondeo y pagos)
#
# Se elige con la variable REPARTO_ALMACEN en .Renviron:
#  - "local" (por defecto): un Excel en REPARTO_CARPETA (cobro_regalos/reparto_estado.xlsx).
#    Sirve para correr la app en tu computador o en un servidor con disco propio.
#  - "googlesheets": un Google Sheet (REPARTO_GSHEET_ID), usando una cuenta de
#    servicio (REPARTO_GSHEET_CREDENCIAL: ruta al .json o el contenido del .json).
#    Es lo que hay que usar al publicar en Posit Connect Cloud o shinyapps.io,
#    porque ahí los archivos que escribe la app se pierden al reiniciarse.
#
# En ambos casos se usan las mismas hojas: Personas, Eventos, Parametros y Pagos.

# 1. Configuración ------
cargar_renviron <- function(archivo = ".Renviron") {
  if (file.exists(archivo)) readRenviron(archivo)
  invisible(TRUE)
}

almacen_tipo <- function() {
  tipo <- tolower(Sys.getenv("REPARTO_ALMACEN", "local"))
  if (!tipo %in% c("local", "googlesheets")) {
    stop("REPARTO_ALMACEN debe ser 'local' o 'googlesheets'.", call. = FALSE)
  }
  tipo
}

# Carpeta donde se guarda y exporta todo (ajustable en .Renviron)
carpeta_salida <- function() Sys.getenv("REPARTO_CARPETA", "cobro_regalos")

archivo_local <- function() file.path(carpeta_salida(), "reparto_estado.xlsx")

# 2. Google Sheets ------
gs_conectar <- function() {
  pacman::p_load(googlesheets4)

  credencial <- Sys.getenv("REPARTO_GSHEET_CREDENCIAL")
  id <- Sys.getenv("REPARTO_GSHEET_ID")
  if (!nzchar(credencial) || !nzchar(id)) {
    stop("Faltan REPARTO_GSHEET_ID y/o REPARTO_GSHEET_CREDENCIAL en .Renviron.", call. = FALSE)
  }

  if (!googlesheets4::gs4_has_token()) {
    googlesheets4::gs4_auth(path = credencial)
  }
  googlesheets4::as_sheets_id(id)
}

# 3. Leer y guardar ------

# Devuelve el estado guardado, o NULL si todavía no hay nada guardado
leer_estado <- function() {
  if (almacen_tipo() == "local") {
    archivo <- archivo_local()
    if (!file.exists(archivo)) return(NULL)
    return(leer_config(archivo))
  }

  ss <- gs_conectar()
  hojas <- googlesheets4::sheet_names(ss)
  if (!all(c("Personas", "Eventos") %in% hojas)) return(NULL)

  c("Personas", "Eventos", "Parametros", "Pagos") %>%
    intersect(hojas) %>%
    purrr::set_names() %>%
    purrr::map(~ googlesheets4::read_sheet(ss, sheet = .x, col_types = "c")) %>%
    tablas_a_estado()
}

# hojas: qué hojas escribir (para marcar un pago basta con "Pagos")
guardar_estado <- function(estado, hojas = c("Personas", "Eventos", "Parametros", "Pagos")) {
  tablas <- estado_a_tablas(estado)

  if (almacen_tipo() == "local") {
    archivo <- archivo_local()
    dir.create(dirname(archivo), showWarnings = FALSE, recursive = TRUE)

    wb <- openxlsx::createWorkbook()
    for (nombre in names(tablas)) {
      openxlsx::addWorksheet(wb, nombre)
      openxlsx::writeData(wb, nombre, tablas[[nombre]])
    }
    # Escribir en un temporal y renombrar: así nunca queda un archivo a medias
    temporal <- paste0(archivo, ".tmp.xlsx")
    openxlsx::saveWorkbook(wb, temporal, overwrite = TRUE)
    file.rename(temporal, archivo)
    return(invisible(estado))
  }

  ss <- gs_conectar()
  for (nombre in hojas) {
    googlesheets4::sheet_write(tablas[[nombre]], ss = ss, sheet = nombre)
  }
  invisible(estado)
}

# Lee lo último guardado, marca el pago y guarda (minimiza choques entre personas)
guardar_pago <- function(persona, pagado) {
  estado <- leer_estado()
  if (is.null(estado)) stop("Todavía no hay un reparto guardado.", call. = FALSE)
  estado <- marcar_pago(estado, persona, pagado)
  guardar_estado(estado, hojas = "Pagos")
}

# 4. Detectar cambios (para refrescar la app de todos) ------
firma_estado <- function() {
  if (almacen_tipo() == "local") {
    archivo <- archivo_local()
    if (!file.exists(archivo)) return("sin-archivo")
    info <- file.info(archivo)
    return(paste(info$mtime, info$size))
  }
  # En Google Sheets se vuelve a leer cada 15 segundos
  as.integer(Sys.time()) %/% 15
}
