test_that("cada empresa de la OFEP tiene catálogo y uno de los cinco orígenes", {
  e <- RES$empresas
  expect_true(all(unique(RES$balances$sigla) %in% e$sigla))
  expect_true(all(e$origen %in% ORIGENES))
  expect_true(all(e$nivel %in% c("matriz", "filial", "independiente")))
  expect_true(all(e$sector %in% names(RUBROS)))
})

test_that("los grupos del artículo: 19 nacionalizadas, 3 que reemplazaron a un privado, 25 creadas desde cero", {
  ev <- RES$evaluacion[RES$evaluacion$nivel != "matriz", ]
  expect_equal(sum(ev$origen == ORIGENES[["nacionalizadas"]]), 19)
  expect_setequal(ev$sigla[ev$origen == ORIGENES[["reemplazo"]]], c("BoA", "GESTORA", "DAB"))
  expect_equal(sum(ev$origen == ORIGENES[["creadas"]]), 25)
})

test_that("las cuatro matrices quedan fuera de la serie y Entel Bolivia SAC del último balance", {
  expect_setequal(RES$empresas$sigla[RES$empresas$nivel == "matriz"],
                  c("YPFB Corporación", "ENDE Corporación", "COMIBOL", "ENTEL S.A."))
  expect_false("ENTEL BOLIVIA S.A.C." %in% RES$evaluacion$sigla)
  expect_equal(nrow(RES$serie), length(SERIE_ANIOS) * length(ORIGENES))
})

test_that("los seis cierres anunciados están en la OFEP", {
  expect_equal(nrow(RES$cierres), 6)
  expect_true(all(RES$cierres$sigla %in% RES$evaluacion$sigla))
})

test_that("el enjambre no pisa círculos", {
  cx <- c(0, 0, 1, 2, 2, 10)
  r <- c(5, 4, 3, 3, 2, 1)
  dy <- enjambre(cx, r)
  d <- as.matrix(dist(cbind(cx, dy)))
  suma <- outer(r, r, "+")
  expect_true(all(d[upper.tri(d)] >= suma[upper.tri(suma)]))
})
