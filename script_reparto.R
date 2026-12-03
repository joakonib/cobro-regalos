# Cobro de regalos sin Shiny: mismo cálculo y mismo Excel que la app

# 1. Funciones ------
source("R/reparto.R")

# 2. Datos ------
# Opción A: seguir desde un Excel de cobro (el original o uno exportado)
# cfg <- leer_excel("cobro_regalos/cobro_regalos_2026-12-03.xlsx")

# Opción B: escribirlos acá
cfg <- list(
  personas = c("Ana", "Bea", "Caro", "Dani", "Ema", "Fede", "Gabi", "Hugo", "Iván", "Juli")
  , eventos = tibble::tibble(
      evento = c("Regalo Iván", "Regalo Gabi")
      , monto = c(22000, 24000)
      , festejados = c("Iván", "Gabi")
      , no_participan = c("", "")
    )
  , transferidos = character(0)
)
digitos <- 0   # 0 al peso, -1 decena, -2 centena, -3 mil

# 3. Cálculo ------
detalle <- calcular_reparto(cfg$personas, cfg$eventos, digitos)

tabla_reparto(detalle)
resumen_eventos(detalle, cfg$eventos)
texto_faltan(faltan_por_transferir(detalle, cfg$transferidos))

# 4. Exportar ------
# Carpeta de salida (ajustable en .Renviron con REPARTO_CARPETA)
carpeta <- Sys.getenv("REPARTO_CARPETA", "cobro_regalos")
dir.create(carpeta, showWarnings = FALSE, recursive = TRUE)

exportar_excel(
  cfg$personas
  , cfg$eventos
  , digitos
  , file.path(carpeta, paste0("cobro_regalos_", Sys.Date(), ".xlsx"))
  , transferidos = cfg$transferidos
)
