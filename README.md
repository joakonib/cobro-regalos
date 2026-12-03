# Cobro de regalos

App Shiny para repartir regalos entre compañeros de trabajo y llevar el registro de quién pagó.

- **Pagos** (para todos): cuánto le toca a cada persona, datos para transferir y un botón "Ya pagué". Se actualiza sola para todos.
- **Configurar** (organizador, con clave opcional): personas (escribir y Enter para agregar, ✕ para sacar), uno o más eventos con su monto, festejados (no pagan su regalo) y quienes no participan.
- **Descargar Excel**: reparto con fórmulas, columna Transferido (si/no), resumen por evento y el estado completo. Ese mismo Excel se puede volver a cargar en la app.

La cuota de cada evento es `monto / personas que pagan`, redondeada con `janitor::round_half_up` (la mitad sube: 2444,5 → 2445). `round()` de R no sirve para esto porque redondea al par (`round(2.5)` da 2).

## Estructura

```
app.R                 App Shiny
R/reparto.R           Cálculo, validaciones y exportación a Excel (sin Shiny)
R/almacen.R           Dónde se guarda el estado: Excel local o Google Sheets
script_reparto.R      Mismo cálculo sin Shiny
tests/testthat/       Tests de la lógica
.Renviron.example     Variables de configuración (copiar como .Renviron)
```

## Correr en tu computador

```r
# 1. Copiar .Renviron.example como .Renviron y completar los datos
# 2. Desde la carpeta del proyecto:
shiny::runApp()

# Tests
testthat::test_dir("tests/testthat")
```

Con `REPARTO_ALMACEN="local"` todo queda en `cobro_regalos/reparto_estado.xlsx` (carpeta ajustable con `REPARTO_CARPETA`).

Para fijar versiones de paquetes (reproducibilidad), una vez:

```r
renv::init()      # crea renv.lock con las versiones que usas
renv::snapshot()  # cada vez que agregues o actualices paquetes
```

## Publicar online (Posit Connect Cloud)

Los servicios gratuitos borran los archivos que escribe la app al reiniciarse, así que online los datos van en un Google Sheet.

1. **Google Sheet y cuenta de servicio**
   - Crear un Google Sheet vacío y copiar su ID desde la URL.
   - En Google Cloud Console: crear un proyecto, habilitar "Google Sheets API", crear una cuenta de servicio y descargar su clave `.json`.
   - Compartir el Sheet con el correo de la cuenta de servicio (`...@...iam.gserviceaccount.com`) como **Editor**.
2. **Probar local con Google Sheets**: en `.Renviron` poner `REPARTO_ALMACEN="googlesheets"`, `REPARTO_GSHEET_ID` y `REPARTO_GSHEET_CREDENCIAL` (ruta al `.json`). Correr la app, entrar a Configurar y presionar "Guardar y publicar".
3. **Manifest**: en tu computador, desde la carpeta del proyecto:
   ```r
   rsconnect::writeManifest()
   ```
   y subir `manifest.json` al repo.
4. **Publicar**: en connect.posit.cloud → Publish → Shiny → elegir el repo, rama y `app.R`. En *Advanced settings* agregar como variables (secrets) todo lo de `.Renviron`; en `REPARTO_GSHEET_CREDENCIAL` pegar el **contenido** del `.json`.

Ojo: en el plan gratuito el repo debe ser público. Por eso nada sensible va en el código: datos bancarios, clave y credenciales viven solo en `.Renviron` / secrets, y personas y montos en el Sheet.
