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
transf <- list(nombre = "Nombre de prueba", banco = "Banco de prueba")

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
  ev <- tibble::tibble(evento = "Matrimonio", monto = 30000, festejados = "Gabi; Iván", no_participan = "Juli")
  d <- calcular_reparto(personas, ev)
  expect_equal(unique(d$n_pagadores), 7)
  expect_equal(sum(d$paga), 7)
})

test_that("avisa errores de ingreso", {
  ev_mal <- eventos
  ev_mal$festejados[1] <- "Ivana"
  expect_error(calcular_reparto(personas, ev_mal), "no están en la lista")
  expect_error(calcular_reparto(c(personas, "Ana"), eventos), "repetidas")
  ev_todos <- eventos[1, ]
  ev_todos$no_participan <- unir_nombres(setdiff(personas, "Iván"))
  expect_error(calcular_reparto(personas, ev_todos), "no queda nadie")
})

# 4. Acusete ------
test_that("faltan por transferir: solo quien debe algo y no ha transferido", {
  d <- calcular_reparto(personas, eventos)
  expect_equal(faltan_por_transferir(d, setdiff(personas, c("Bea", "Dani"))), c("Bea", "Dani"))
  expect_equal(texto_faltan(c("Bea", "Dani")), "Faltan por transferir: Bea, Dani")
  expect_equal(texto_faltan(character(0)), "Todos transfirieron")

  # Quien no paga nada no aparece aunque no haya transferido
  ev <- tibble::tibble(evento = "Regalo Ana", monto = 9000, festejados = "Ana", no_participan = "")
  d2 <- calcular_reparto(personas, ev)
  expect_false("Ana" %in% faltan_por_transferir(d2, character(0)))
})

# 5. Excel ------
test_that("exportar y volver a leer da lo mismo", {
  archivo <- tempfile(fileext = ".xlsx")
  exportar_excel(personas, eventos, 0, archivo, transferidos = c("Ana", "Bea"), transferencia = transf)

  cfg <- leer_excel(archivo)
  expect_equal(cfg$personas, personas)
  expect_equal(cfg$eventos, eventos)
  expect_equal(cfg$transferidos, c("Ana", "Bea"))

  hoja <- readxl::read_excel(archivo, sheet = "Hoja1", col_names = FALSE, col_types = "text", .name_repair = "minimal")
  expect_equal(as.character(unlist(hoja[1, 1:5])), c("Persona", "Regalo Iván", "Regalo Gabi", "Total a transferir", "Transferido"))
  expect_equal(hoja[[1]][length(personas) + 2], "Total")
})

test_that("lee el Excel con la estructura original (valores en vez de fórmulas)", {
  archivo <- tempfile(fileext = ".xlsx")
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "Hoja1")
  original <- data.frame(
    Persona = c("Ana", "Bea", "Iván", "Total")
    , `Regalo Iván` = c(5000, 5000, 0, 10000)
    , `Total a transferir` = c(5000, 5000, 0, 10000)
    , Transferido = c("si", "no", "si", NA)
    , check.names = FALSE
  )
  openxlsx::writeData(wb, "Hoja1", original)
  openxlsx::saveWorkbook(wb, archivo)

  cfg <- leer_excel(archivo)
  expect_equal(cfg$personas, c("Ana", "Bea", "Iván"))
  expect_equal(cfg$eventos$festejados, "Iván")
  expect_equal(cfg$eventos$monto, 10000)
  expect_equal(cfg$transferidos, c("Ana", "Iván"))
})
