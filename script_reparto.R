# Cobro de regalos sin Shiny: mismo cálculo y mismos Excel (uno por regalo) que la app

# 1. Funciones ------
source("R/reparto.R")

# 2. Datos ------
# Opción A: seguir desde los Excel de regalos (o desde la hoja única original)
# cfg <- leer_excel(list.files("cobro_regalos", pattern = "\\.xlsx$", full.names = TRUE))

# Opción B: escribirlos acá
cfg <- list(
  personas = c("Ana", "Bea", "Caro", "Dani", "Ema", "Fede", "Gabi", "Hugo", "Iván", "Juli")
  , eventos = normalizar_eventos(tibble::tibble(
      evento = c("Regalo Iván", "Regalo Gabi")
      , monto = c(22000, 24000)
      , festejados = c("Iván", "Gabi")
      , transferidos = c("Ana; Bea", "")
      , datos_transferencia = c(transferencia_por_defecto(), "")
      , pagado = c(FALSE, FALSE)
    ))
  , digitos = 0   # 0 al peso, -1 decena, -2 centena, -3 mil
)

# 3. Cálculo ------
detalle <- calcular_reparto(cfg$personas, cfg$eventos, cfg$digitos)

tabla_reparto(detalle)
resumen_eventos(detalle, cfg$eventos)

# 4. Exportar: un Excel por regalo ------
# Carpeta de salida (ajustable en .Renviron con REPARTO_CARPETA)
carpeta <- Sys.getenv("REPARTO_CARPETA", "cobro_regalos")
dir.create(carpeta, showWarnings = FALSE, recursive = TRUE)

exportar_regalos(cfg$personas, cfg$eventos, cfg$digitos, carpeta)
