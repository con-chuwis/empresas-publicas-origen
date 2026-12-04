# Con los mismos archivos originales, cada cifra del artículo tiene que salir igual: la diferencia con el valor de
# referencia no puede pasar de media unidad de la cifra publicada, y redondeada como en el texto, tiene que ser lo
# publicado.
test_that("las cifras del artículo concuerdan", {
  cr <- crudos_como_referencia(CRUDO, file.path(DATOS, "referencia"))
  skip_if_not(cr$iguales, "los archivos originales ya no son los del artículo")
  cc <- concordancia(cifras_articulo(RES), leer_referencia(file.path(DATOS, "referencia")))
  expect_false(anyNA(cc$valor_r))
  for (i in seq_len(nrow(cc))) {
    expect_true(cc$coincide[i], info = sprintf("%s: publicado %s, referencia %s, aquí %s", cc$clave[i], cc$publicado[i],
                                               cc$valor_referencia[i], cc$valor_r[i]))
  }
})

test_that("cada cifra de referencia se calcula aquí", {
  ref <- leer_referencia(file.path(DATOS, "referencia"))
  expect_true(all(ref$clave %in% cifras_articulo(RES)$clave))
})

test_that("el formato de números es el del texto", {
  expect_equal(num(1959.94), "1.960")
  expect_equal(num(2.938, 1), "2,9")
  expect_equal(num(-2121.01), "−2.121")
  expect_equal(leer_publicado(c("27.544", "2,9", "618")), c(27544, 2.9, 618))
})
