# Cobro de regalos

App Shiny para que quien cobra arme los regalos de la oficina y genere **un Excel por regalo**, con la estructura de siempre:

- Persona | Monto a transferir | Transferido (si/no) | fila Total con el monto.
- **¿Pagado?** (si/no) y el acusete con fórmula: **"Faltan por transferir: …"**, "Todos transfirieron" o "Pagado: todo cancelado". Se actualiza solo al cambiar las celdas.
- **DATOS TRANSFERENCIA** de ese regalo (la cuenta puede cambiar en cada uno).
- Hojas ocultas: la lista si/no de la validación y los datos para volver a cargarlo en la app.

## Flujo

1. **Quien cobra, en la app:**
   - Agrega a las personas (escribir y Enter; la ✕ para sacar).
   - Crea los regalos: para quién (no paga), monto, quién no participa y la cuenta.
   - Marca los pagos en "Ya transfirieron", y "Pagado (todo cancelado)" cuando el regalo está listo.
   - Descarga el Excel de cada regalo, o todos juntos en un .zip.
2. **Los Excel van a Teams.** Cada uno puede cambiar su "no" por "si", y el acusete se actualiza solo.
3. **Para seguir:** se cargan esos Excel en la app (uno o varios; se conservan los "si"), se agregan regalos o pagos y se vuelven a descargar.

La app parte vacía. En tu computador puedes precargar tu equipo con `REPARTO_PERSONAS="Nombre1; Nombre2"` en `.Renviron` (no se sube al repo ni al sitio).

Quien se suma a la lista cuando un regalo ya tiene transferencias queda en "No participan" de ese regalo, para no cambiar las cuotas ya pagadas.

También lee la hoja única original (Persona | regalos | Total a transferir | Transferido).

## Cálculo

Cuota = monto / personas que pagan, redondeada con `janitor::round_half_up` (la mitad sube: 2444,5 → 2445). `round()` de R redondea al par (`round(2.5)` da 2), por eso no se usa. En el Excel la cuota es la fórmula `ROUND(Total/n, 0)`, que da lo mismo.

## Estructura

```
app.R                 App Shiny
R/reparto.R           Cálculo, validaciones, exportar y leer el Excel (sin Shiny)
script_reparto.R      Opcional: relee y regenera los Excel de la app (sin Shiny)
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

Paleta "gatito naranjo" definida en `paleta` (`R/reparto.R`); la usan la app y los Excel. Tipografía Archivo. La mascota es `www/mascota.webp`: para cambiarla, reemplaza ese archivo (también sirve `.png`, `.jpg`, `.svg` o `.gif`).

Para fijar versiones de paquetes, una vez: `renv::init()`. Después, `renv::snapshot()` al agregar o actualizar paquetes.
