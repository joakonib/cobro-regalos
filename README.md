# Cobro de regalos

App Shiny para que quien cobra arme los regalos de la oficina y genere el **Excel de gastos**:

- **Una pestaña por regalo**, con la estructura de siempre: Persona | Monto a transferir | Transferido (si/no) | fila Total. Al lado van el recuadro **"Faltan por transferir: …"**, que se actualiza solo al cambiar si/no, y los **DATOS TRANSFERENCIA** de ese regalo (la cuenta puede cambiar en cada uno).
- **Resumen**: cuánto pone cada persona en total, cuánto le queda pendiente (lee las pestañas) y el estado de cada regalo.

## Flujo

1. **Quien cobra, en la app:**
   - Agrega a las personas (escribir y Enter; la ✕ para sacar).
   - Crea los regalos: para quién (no paga), monto, quién no participa y la cuenta.
   - Marca los pagos en "Ya transfirieron", y "Cerrado (todo cancelado)" cuando el regalo está pagado.
   - Descarga el Excel de gastos.
2. **El Excel va a Teams.** Cada uno puede cambiar su "no" por "si" en la pestaña del regalo, y el acusete se actualiza solo.
3. **Para seguir:** se carga ese Excel en la app (se conservan los "si"), se agregan regalos o pagos y se vuelve a descargar.

Quien se suma a la lista cuando un regalo ya tiene transferencias queda en "No participan" de ese regalo, para no cambiar las cuotas ya pagadas.

También lee la hoja única original (Persona | regalos | Total a transferir | Transferido).

## Cálculo

Cuota = monto / personas que pagan, redondeada con `janitor::round_half_up` (la mitad sube: 2444,5 → 2445). `round()` de R redondea al par (`round(2.5)` da 2), por eso no se usa. En el Excel la cuota es la fórmula `ROUND(Total/n, 0)`, que da lo mismo.

## Estructura

```
app.R                 App Shiny
R/reparto.R           Cálculo, validaciones, exportar y leer el Excel (sin Shiny)
script_reparto.R      Lo mismo sin Shiny
publicar_sitio.R      Exporta el sitio estático (Shinylive) para pages.dev / GitHub Pages
abrir_app.bat         Abre la app con doble clic (Windows)
www/mascota.webp      Mascota de cobros (reemplazable)
tests/testthat/       Tests
.Renviron.example     Carpeta de salida y datos de transferencia por defecto
```

## Correr

- **Windows:** doble clic en `abrir_app.bat` (usa `C:\Program Files\R\R-4.6.1`; si no está, el `Rscript` del PATH).
- **Desde R**, en la carpeta del proyecto: `shiny::runApp()`. Tests: `testthat::test_dir("tests/testthat")`.

## Publicar gratis (pages.dev)

`source("publicar_sitio.R")` exporta la app a `../cobro_regalos_site` y la abre en el navegador para probarla. Después: Cloudflare → Workers & Pages → Create → Pages → subir esa carpeta. La app corre en el navegador de cada persona (webR): no necesita tu R abierto ni guarda datos en ningún lado.

## Estilo

Paleta "gatito naranjo" definida en `paleta` (`R/reparto.R`); la usan la app y el Excel. Tipografía Archivo. La mascota es `www/mascota.webp`: para cambiarla, reemplaza ese archivo (también sirve `.png`, `.jpg`, `.svg` o `.gif`).

Para fijar versiones de paquetes, una vez: `renv::init()`. Después, `renv::snapshot()` al agregar o actualizar paquetes.
