# Cobro de regalos

App Shiny para repartir regalos entre compañeros de trabajo y exportar el Excel de cobro con la estructura de siempre:

| Persona | Regalo X | Regalo Y | Total a transferir | Transferido |
|---|---|---|---|---|
| ... | cuota | cuota | suma | si / no |
| **Total** | monto | monto | suma | |

Al lado van el recuadro **"Faltan por transferir: …"**, que se actualiza solo al cambiar si/no, y el bloque **DATOS TRANSFERENCIA**.

## Uso

1. Personas: escribir un nombre y Enter para agregar; la ✕ para sacar.
2. **Agregar regalo**: para quién (no paga), monto y, si corresponde, quién no participa. El nombre de la columna se sugiere solo.
3. Marcar en **Ya transfirieron** a quienes pagaron (o hacerlo después en el Excel).
4. **Descargar Excel**.

Para seguir un cobro, se carga el Excel (el original o uno exportado) en "Seguir desde un Excel de cobro".

Al agregar un regalo a un cobro que ya tiene transferencias, la app ofrece empezar un **cobro nuevo** (recomendado), que mantiene las personas y los datos de transferencia. Quien se suma a la lista cuando ya hay transferencias queda en "No participan" de los regalos existentes, para no cambiar las cuotas que otros ya pagaron.

## Cálculo

Cuota = monto / personas que pagan, redondeada con `janitor::round_half_up` (la mitad sube: 2444,5 → 2445). `round()` de R redondea al par (`round(2.5)` da 2), por eso no se usa. En el Excel la cuota es la fórmula `ROUND(Total/n, 0)`, que da lo mismo.

## Estructura

```
app.R                 App Shiny
R/reparto.R           Cálculo, validaciones, exportar y leer el Excel (sin Shiny)
script_reparto.R      Lo mismo sin Shiny
tests/testthat/       Tests
.Renviron.example     Carpeta de salida y datos de transferencia por defecto
```

## Correr

```r
# Copiar .Renviron.example como .Renviron y completarlo (opcional)
shiny::runApp()
testthat::test_dir("tests/testthat")
```

Para fijar versiones de paquetes, una vez: `renv::init()`. Después, `renv::snapshot()` al agregar o actualizar paquetes.
