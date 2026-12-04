test_that("el IPC del INE tiene los 12 meses de 2015 a 2025", {
  a <- RES$ipc_anual
  expect_true(all(a$meses[a$anio %in% SERIE_ANIOS] == 12))
  expect_equal(a$ipc_promedio[a$anio == 2025], mean(RES$ipc$ipc[RES$ipc$anio == 2025]))
})

test_that("el factor de 2025 es 1 y los años anteriores valen más", {
  f <- factor_real(SERIE_ANIOS, RES$ipc_anual)
  expect_equal(f[SERIE_ANIOS == 2025], 1)
  expect_true(all(f[SERIE_ANIOS < 2025] > 1))
  expect_error(factor_real(1900, RES$ipc_anual))
})
