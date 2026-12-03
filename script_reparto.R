# Cobro de regalos sin Shiny (opcional)
# Las personas y los regalos se ingresan en la app. Este script solo vuelve a
# leer los Excel que generó la app y los regenera (por ejemplo, para recalcular
# con otro redondeo). No hay que escribir nombres aquí.

# 1. Funciones ------
source("R/reparto.R")

# 2. Leer los Excel de regalos ------
# Carpeta con los Excel (ajustable en .Renviron con REPARTO_CARPETA)
carpeta <- Sys.getenv("REPARTO_CARPETA", "cobro_regalos")
archivos <- list.files(carpeta, pattern = "\\.xlsx$", full.names = TRUE)
if (length(archivos) == 0) stop("No hay Excel de regalos en la carpeta '", carpeta, "'.")

cfg <- leer_excel(archivos)

# 3. Revisar ------
detalle <- calcular_reparto(cfg$personas, cfg$eventos, cfg$digitos)

tabla_reparto(detalle)
resumen_eventos(detalle, cfg$eventos)

# 4. Regenerar: un Excel por regalo ------
exportar_regalos(cfg$personas, cfg$eventos, cfg$digitos, file.path(carpeta, "regenerados"))
