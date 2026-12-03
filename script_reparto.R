# Cobro de regalos sin Shiny
# Útil para regenerar un reparto o exportarlo desde lo guardado por la app

# 1. Funciones ------
source("R/reparto.R")
source("R/almacen.R")
cargar_renviron()

# 2. Datos ------
# Opción A: lo que guardó la app (local o Google Sheets, según .Renviron)
# estado <- leer_estado()

# Opción B: un Excel exportado antes
# estado <- leer_config("cobro_regalos/cobro_regalos_2026-12-03.xlsx")

# Opción C: escribirlos acá
estado <- nuevo_estado(
  personas = c("Ana", "Bea", "Caro", "Dani", "Ema", "Fede", "Gabi", "Hugo", "Iván", "Juli")
  , eventos = tibble::tibble(
      evento = c("Regalo Iván", "Regalo Gabi")
      , monto = c(22000, 24000)
      , festejados = c("Iván", "Gabi")
      , no_participan = c("", "")
    )
  , digitos = 0
)

# 3. Cálculo ------
detalle <- calcular_reparto(estado$personas, estado$eventos, estado$digitos)

tabla_reparto(detalle)
resumen_eventos(detalle, estado$eventos)

# 4. Exportar ------
dir.create(carpeta_salida(), showWarnings = FALSE, recursive = TRUE)
exportar_excel(
  estado
  , file.path(carpeta_salida(), paste0("cobro_regalos_", Sys.Date(), ".xlsx"))
)

# Para dejarlo como reparto vigente de la app:
# guardar_estado(estado)
