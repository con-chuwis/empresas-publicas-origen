test_that("los balances de la OFEP: 67 empresas, 2006-2025, sin filas vacías", {
  b <- RES$balances
  expect_equal(length(unique(b$sigla)), 67)
  expect_equal(range(b$anio), c(2006L, 2025L))
  valores <- as.matrix(b[, unname(CAMPOS_OFEP)])
  expect_true(all(rowSums(!is.na(valores) & valores != 0) > 0))
  expect_false(anyDuplicated(paste(b$sigla, b$anio)) > 0)
})

test_that("la hoja de vencidos se pasa de millones a bolivianos", {
  x <- hoja_creditos(file.path(CRUDO, OFEP_ARCHIVO), "Creditos vencidos Desagregado")
  total_millones <- sum(as.numeric(x$total_cuota_bo), na.rm = TRUE)
  expect_equal(sum(RES$creditos$vencido), total_millones * 1e6)
})

test_that("los créditos del Banco Central son los del BCB y el FINPRO", {
  cr <- creditos_bcb(RES$creditos)
  x <- RES$creditos[RES$creditos$fuente %in% c("BCB", "FINPRO"), ]
  expect_equal(sum(cr$desembolsado), sum(x$desembolsado))
  expect_true(all(cr$capital_pagado <= cr$desembolsado + 1))
})
