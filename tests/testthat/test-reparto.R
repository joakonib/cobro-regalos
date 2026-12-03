# Correr desde la carpeta del proyecto: testthat::test_dir("tests/testthat")

# 1. Preparación ------
source(file.path("..", "..", "R", "reparto.R"), chdir = TRUE)

personas <- c("Ana", "Bea", "Caro", "Dani", "Ema", "Fede", "Gabi", "Hugo", "Iván", "Juli")
eventos <- tibble::tibble(
  evento = c("Regalo Iván", "Regalo Gabi")
  , monto = c(22000, 24000)
  , festejados = c("Iván", "Gabi")
  , no_participan = c("", "")
)

# 2. Redondeo ------
test_that("redondea la mitad hacia arriba, no al par como round()", {
  expect_equal(redondear_cuota(c(0.5, 1.5, 2.5, 2444.5)), c(1, 2, 3, 2445))
  expect_equal(redondear_cuota(2450, -2), 2500)
  expect_equal(redondear_cuota(2449.9, -2), 2400)
})

# 3. Reparto ------
test_that("el festejado no paga su regalo pero sí el del otro", {
  d <- calcular_reparto(personas, eventos)
  fila <- function(p, e) d[d$persona == p & d$evento == e, ]

  expect_equal(fila("Iván", "Regalo Iván")$aporte, 0)
  expect_equal(fila("Gabi", "Regalo Gabi")$aporte, 0)
  expect_equal(fila("Iván", "Regalo Gabi")$aporte, 2667)   # 24000 / 9 = 2666,67
  expect_equal(fila("Gabi", "Regalo Iván")$aporte, 2444)   # 22000 / 9 = 2444,44
  expect_equal(unique(d$n_pagadores), 9)
})

test_that("varios festejados y gente que no participa", {
  ev <- tibble::tibble(
    evento = "Matrimonio"
    , monto = 30000
    , festejados = "Gabi; Iván"
    , no_participan = "Juli"
  )
  d <- calcular_reparto(personas, ev)
  expect_equal(unique(d$n_pagadores), 7)
  expect_equal(sum(d$aporte > 0), 7)
  expect_equal(d$rol[d$persona == "Juli"], "no participa")
})

test_that("el resumen cuadra con el detalle", {
  d <- calcular_reparto(personas, eventos)
  r <- resumen_eventos(d, eventos)
  expect_equal(r$recaudado, c(2444 * 9, 2667 * 9))
  expect_equal(r$diferencia, r$recaudado - r$monto)
})

# 4. Errores ------
test_that("avisa errores de ingreso", {
  ev_mal <- eventos
  ev_mal$festejados[1] <- "Ivana"
  expect_error(calcular_reparto(personas, ev_mal), "no están en la lista")
  expect_error(calcular_reparto(c(personas, "Ana"), eventos), "repetidas")

  ev_todos <- eventos[1, ]
  ev_todos$no_participan <- unir_nombres(setdiff(personas, "Iván"))
  expect_error(calcular_reparto(personas, ev_todos), "no queda nadie")
})

# 5. Estado y pagos ------
test_that("marcar y desmarcar pagos", {
  e <- nuevo_estado(personas, eventos)
  expect_false(any(e$pagos$pagado))

  e <- marcar_pago(e, "Dani", TRUE, fecha = "03-12-2026 16:00")
  expect_true(e$pagos$pagado[e$pagos$persona == "Dani"])
  expect_equal(e$pagos$fecha[e$pagos$persona == "Dani"], "03-12-2026 16:00")

  e <- marcar_pago(e, "Dani", FALSE)
  expect_false(e$pagos$pagado[e$pagos$persona == "Dani"])
  expect_equal(e$pagos$fecha[e$pagos$persona == "Dani"], "")

  expect_error(marcar_pago(e, "Pepe"), "no está en la lista")
})

test_that("al cambiar personas se conservan los pagos de quienes siguen", {
  e <- nuevo_estado(personas, eventos) %>% marcar_pago("Juli", TRUE)
  e2 <- nuevo_estado(c(setdiff(personas, "Ana"), "Nueva"), eventos, pagos = e$pagos)
  expect_true(e2$pagos$pagado[e2$pagos$persona == "Juli"])
  expect_false(e2$pagos$pagado[e2$pagos$persona == "Nueva"])
  expect_false("Ana" %in% e2$pagos$persona)
})

# 6. Excel ------
test_that("exportar y volver a cargar da el mismo estado", {
  archivo <- tempfile(fileext = ".xlsx")
  transf <- tibble::tibble(campo = "Banco", valor = "Banco de prueba")
  e <- nuevo_estado(personas, eventos, -1) %>% marcar_pago("Caro", TRUE, fecha = "x")
  exportar_excel(e, archivo, transf)

  cfg <- leer_config(archivo)
  expect_equal(cfg$personas, personas)
  expect_equal(cfg$digitos, -1)
  expect_equal(cfg$pagos, e$pagos)
  expect_equal(
    calcular_reparto(cfg$personas, cfg$eventos, cfg$digitos)
    , calcular_reparto(personas, eventos, -1)
  )
})

# 7. Almacén local ------
test_that("guardar y leer en la carpeta local", {
  source(file.path("..", "..", "R", "almacen.R"), chdir = TRUE)
  withr::local_envvar(REPARTO_ALMACEN = "local", REPARTO_CARPETA = tempfile("cobro_"))

  expect_null(leer_estado())
  guardar_estado(nuevo_estado(personas, eventos))
  guardar_pago("Ema", TRUE)

  e <- leer_estado()
  expect_true(e$pagos$pagado[e$pagos$persona == "Ema"])
  expect_equal(sum(e$pagos$pagado), 1)
})
