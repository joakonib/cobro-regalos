# Correr desde la carpeta del proyecto: testthat::test_dir("tests/testthat")

# 1. Preparación ------
source(file.path("..", "..", "R", "reparto.R"), chdir = TRUE)

personas <- c("Ana", "Bea", "Caro", "Dani", "Ema", "Fede", "Gabi", "Hugo", "Iván", "Juli")
eventos <- normalizar_eventos(tibble::tibble(
  evento = c("Regalo Iván", "Regalo Gabi")
  , monto = c(22000, 24000)
  , festejados = c("Iván", "Gabi")
  , transferidos = c("Ana; Bea", "")
  , datos_transferencia = c("Hugo\nBanco X", "Ana\nBanco Y")
))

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

# 4. Transferencias, acusete y regalos pagados ------
test_that("cada regalo tiene sus propias transferencias", {
  d <- calcular_reparto(personas, eventos)
  expect_equal(faltan_por_transferir(d, "Regalo Iván"), setdiff(personas, c("Iván", "Ana", "Bea")))
  expect_equal(faltan_por_transferir(d, "Regalo Gabi"), setdiff(personas, "Gabi"))
  expect_equal(texto_faltan(c("Bea", "Dani")), "Faltan por transferir: Bea, Dani")
  expect_equal(texto_faltan(character(0)), "Todos transfirieron")

  t <- tabla_reparto(d)
  expect_equal(t$Pendiente[t$Persona == "Ana"], 2667)
  expect_equal(t$Pendiente[t$Persona == "Caro"], 2444 + 2667)
})

test_that("un regalo pagado no tiene pendientes", {
  ev <- eventos
  ev$pagado[1] <- TRUE
  d <- calcular_reparto(personas, ev)
  expect_length(faltan_por_transferir(d, "Regalo Iván"), 0)
  expect_equal(texto_faltan(character(0), pagado = TRUE), "Pagado: todo cancelado")
  r <- resumen_eventos(d, ev)
  expect_equal(r$por_recaudar[r$evento == "Regalo Iván"], 0)
})

# 5. Excel: uno por regalo ------
test_that("un archivo por regalo, una hoja visible, y se vuelven a leer igual", {
  carpeta <- tempfile("regalos_")
  ev <- eventos
  ev$pagado[2] <- TRUE
  archivos <- exportar_regalos(personas, ev, 0, carpeta, fecha = as.Date("2026-12-03"))
  expect_equal(basename(archivos), c("regalo_ivan_2026-12-03.xlsx", "regalo_gabi_2026-12-03.xlsx"))

  expect_equal(readxl::excel_sheets(archivos[1]), c("Regalo Iván", "Listas", "_personas", "_regalo"))
  hoja <- readxl::read_excel(archivos[1], sheet = "Regalo Iván", range = readxl::cell_cols("A:C"), col_types = "text")
  expect_equal(names(hoja), c("Persona", "Monto a transferir", "Transferido"))
  expect_equal(hoja$Transferido[hoja$Persona == "Ana"], "si")
  expect_false("Iván" %in% hoja$Persona)

  cfg <- leer_excel(archivos)
  expect_equal(cfg$personas, personas)
  expect_equal(cfg$eventos, ev %>% mutate(transferidos = c("Ana; Bea", unir_nombres(setdiff(personas, "Gabi")))))
})

test_that("nombres de hoja y de archivo válidos", {
  expect_equal(nombre_hoja("Regalo: [Ana]"), "Regalo Ana")
  expect_lte(nchar(nombre_hoja(strrep("x", 50))), 31)
  expect_equal(nombre_archivo("Regalo José y Ñuñoa!", as.Date("2026-12-03")), "regalo_jose_y_nunoa_2026-12-03.xlsx")

  carpeta <- tempfile("regalos_")
  dos <- normalizar_eventos(tibble::tibble(evento = c("Regalo Ana", "Regalo Ana!"), monto = 1000, festejados = "Ana"))
  archivos <- exportar_regalos(personas, dos, 0, carpeta, fecha = as.Date("2026-12-03"))
  expect_equal(basename(archivos), c("regalo_ana_2026-12-03.xlsx", "regalo_ana_2026-12-03_1.xlsx"))
})

test_that("lee la hoja única original (valores en vez de fórmulas)", {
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
  expect_equal(cfg$eventos$transferidos, "Ana")
})

test_that("los montos y el acusete vienen calculados (se ven sin recalcular)", {
  archivo <- tempfile(fileext = ".xlsx")
  exportar_regalo(personas, eventos[1, ], 0, archivo)
  tabla <- readxl::read_excel(archivo, range = readxl::cell_cols("A:B"))
  expect_equal(tabla[[2]][tabla$Persona == "Caro"], 2444)
  acusete <- readxl::read_excel(archivo, range = "E4", col_names = FALSE, .name_repair = "minimal")[[1]]
  expect_match(acusete, "^Faltan por transferir: Caro")
})
