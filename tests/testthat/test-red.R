test_that("las descargas no identifican a nadie: cabeceras de un navegador común", {
  cabeceras <- tolower(paste(c(UA, CABECERAS), collapse = " "))
  expect_match(UA, "^Mozilla/5\\.0 .*Chrome/[0-9.]+ Safari/[0-9.]+$")
  for (prohibido in c("chuwis", "tecnosocial", "lab", "@", "http", "github", "bot", "curl", "r-project")) {
    expect_false(grepl(prohibido, cabeceras, fixed = TRUE), info = prohibido)
  }
})

test_that("cada archivo original tiene el sha256 de su manifiesto", {
  v <- verificar_manifiesto(CRUDO)
  expect_true(nrow(v) >= 2)
  expect_true(all(v$ok), info = paste(v$archivo[!v$ok], collapse = ", "))
})

test_that("guardar() solo anota en el manifiesto cuando el contenido cambia", {
  tmp <- file.path(tempdir(), "crudo-prueba")
  unlink(tmp, recursive = TRUE)
  dir.create(tmp)
  expect_true(guardar(tmp, "a/x.txt", charToRaw("uno"), "https://ejemplo.org/x", "prueba"))
  expect_false(guardar(tmp, "a/x.txt", charToRaw("uno"), "https://ejemplo.org/x", "prueba"))
  expect_true(guardar(tmp, "a/x.txt", charToRaw("dos"), "https://ejemplo.org/x", "prueba"))
  expect_equal(nrow(leer_manifiesto(tmp)), 2)
  expect_true(all(verificar_manifiesto(tmp)$ok))
  unlink(tmp, recursive = TRUE)
})

test_that("el enlace del IPC se encuentra en la página del INE", {
  html <- paste0('<a href="https://nube.ine.gob.bo/index.php/s/abc123/download">', INE_ENLACE, "</a>")
  expect_equal(enlace_ine(html), "https://nube.ine.gob.bo/index.php/s/abc123/download")
  expect_error(enlace_ine("<html></html>"))
})

test_that("ningún archivo del repositorio pasa de 5 MB", {
  archivos <- list.files(RAIZ, recursive = TRUE, full.names = TRUE)
  archivos <- archivos[!grepl("/renv/", archivos)]
  expect_true(all(file.size(archivos) < 5 * 1024^2), info = paste(archivos[file.size(archivos) >= 5 * 1024^2], collapse = ", "))
})
