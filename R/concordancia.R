# Concordancia con las cifras publicadas en el artículo.
#
# `datos/referencia/cifras_articulo.csv` tiene, para cada cifra del texto, cómo se publicó (`publicado`, con sus
# `decimales`) y el valor del cálculo con que se publicó (`valor`). `datos/referencia/crudos.csv` guarda el sha256 de
# los archivos originales con que se hizo ese cálculo: la comparación solo es estricta si son los mismos.
#
# Tolerancia declarada: media unidad de la última cifra publicada (0,5 para "Bs 618 millones"; 0,05 para "2,9 %").

#' Lee las cifras de referencia del artículo.
leer_referencia <- function(dir = "datos/referencia") {
  x <- utils::read.csv(file.path(dir, "cifras_articulo.csv"), colClasses = "character", encoding = "UTF-8")
  x$decimales <- as.integer(x$decimales)
  x$valor <- as.numeric(x$valor)
  x
}

#' Pasa una cifra escrita como en el texto ("1.960", "2,9") a número.
leer_publicado <- function(x) as.numeric(gsub(",", ".", gsub(".", "", x, fixed = TRUE), fixed = TRUE))

#' ¿Los archivos de `crudo/` son los mismos con que se calcularon las cifras publicadas?
crudos_como_referencia <- function(crudo = "datos/crudo", dir = "datos/referencia") {
  ref <- utils::read.csv(file.path(dir, "crudos.csv"), colClasses = "character")
  actual <- vapply(ref$archivo, function(a) {
    r <- file.path(crudo, a)
    if (file.exists(r)) sha256_archivo(r) else NA_character_
  }, character(1))
  list(iguales = all(!is.na(actual) & actual == ref$sha256), distintos = ref$archivo[is.na(actual) | actual != ref$sha256])
}

#' Compara las cifras calculadas con las de referencia.
#'
#' @param cifras data.frame de `cifras_articulo()`.
#' @return Una fila por cifra de referencia: lo publicado, el valor de referencia, el calculado aquí, la diferencia,
#'   la tolerancia y si coincide (diferencia dentro de la tolerancia y el valor calculado, redondeado como en el texto,
#'   igual a lo publicado).
concordancia <- function(cifras, ref = leer_referencia()) {
  x <- merge(ref, cifras, by = "clave", all.x = TRUE, suffixes = c("_referencia", "_r"), sort = FALSE)
  x <- x[match(ref$clave, x$clave), ]
  x$tolerancia <- 0.5 * 10^(-x$decimales)
  x$diferencia <- x$valor_r - x$valor_referencia
  publicado <- leer_publicado(x$publicado)
  x$coincide <- !is.na(x$valor_r) & abs(x$diferencia) <= x$tolerancia + 1e-9 &
    abs(round(x$valor_r, x$decimales) - publicado) < 1e-9
  rownames(x) <- NULL
  x[, c("clave", "descripcion", "unidad", "publicado", "valor_referencia", "valor_r", "diferencia", "tolerancia",
        "coincide")]
}
