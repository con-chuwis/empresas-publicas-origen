# Descargas con pausa entre peticiones y manifiesto de los archivos originales (url, fecha de captura y sha256).
#
# Las peticiones van con las cabeceras de un navegador común: no llevan el nombre de ninguna persona ni organización.

UA <- paste("Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 (KHTML, like Gecko)",
            "Chrome/131.0.0.0 Safari/537.36")
CABECERAS <- c(
  "Accept" = "text/html,application/xhtml+xml,application/xml;q=0.9,*/*;q=0.8",
  "Accept-Language" = "es-419,es;q=0.9"
)
PAUSA_S <- 3

.red <- new.env()
.red$ultima <- 0

#' Baja una URL con pausa entre peticiones y reintentos con espera creciente.
#' @param url Dirección a bajar.
#' @return El cuerpo de la respuesta, en `raw`.
bajar <- function(url, intentos = 3, timeout = 120) {
  error <- NULL
  for (i in seq_len(intentos)) {
    espera <- PAUSA_S - (as.numeric(Sys.time()) - .red$ultima)
    if (espera > 0) Sys.sleep(espera)
    h <- curl::new_handle(useragent = UA, timeout = timeout, followlocation = TRUE)
    curl::handle_setheaders(h, .list = as.list(CABECERAS))
    r <- tryCatch(curl::curl_fetch_memory(url, handle = h), error = function(e) e)
    .red$ultima <- as.numeric(Sys.time())
    if (inherits(r, "error")) {
      error <- conditionMessage(r)
    } else if (r$status_code != 200) {
      error <- paste("HTTP", r$status_code)
    } else if (length(r$content) == 0) {
      error <- "respuesta vacía"
    } else {
      return(r$content)
    }
    Sys.sleep(5 * i)
  }
  stop("No se pudo bajar ", url, ": ", error)
}

#' sha256 del contenido de un vector `raw` o de un archivo.
sha256 <- function(datos) digest::digest(datos, algo = "sha256", serialize = FALSE)
sha256_archivo <- function(ruta) digest::digest(file = ruta, algo = "sha256")

#' Lee el manifiesto `fuentes.csv` de la carpeta de crudos.
leer_manifiesto <- function(crudo) {
  utils::read.csv(file.path(crudo, "fuentes.csv"), colClasses = "character", encoding = "UTF-8")
}

#' Guarda un archivo original en `crudo/destino` y lo anota en el manifiesto.
#'
#' Si el contenido es idéntico al último registrado para ese archivo, no toca nada (el manifiesto solo crece cuando la
#' fuente cambia). Devuelve TRUE si el archivo cambió.
guardar <- function(crudo, destino, datos, url, descripcion) {
  manifiesto <- file.path(crudo, "fuentes.csv")
  sha <- sha256(datos)
  if (file.exists(manifiesto)) {
    m <- leer_manifiesto(crudo)
    previo <- m$sha256[m$archivo == destino]
    if (length(previo) && utils::tail(previo, 1) == sha && file.exists(file.path(crudo, destino))) return(FALSE)
  }
  ruta <- file.path(crudo, destino)
  dir.create(dirname(ruta), recursive = TRUE, showWarnings = FALSE)
  writeBin(datos, ruta)
  fila <- data.frame(archivo = destino, url = url, fecha_captura = format(Sys.time(), "%Y-%m-%dT%H:%MZ", tz = "UTC"),
                     sha256 = sha, descripcion = descripcion)
  utils::write.table(fila, manifiesto, append = file.exists(manifiesto), sep = ",", row.names = FALSE,
                     col.names = !file.exists(manifiesto), qmethod = "double", fileEncoding = "UTF-8")
  TRUE
}

#' Comprueba que cada archivo del manifiesto exista y tenga el sha256 de su última línea.
#' @return data.frame con una fila por archivo y la columna lógica `ok`.
verificar_manifiesto <- function(crudo) {
  m <- leer_manifiesto(crudo)
  m <- m[!duplicated(m$archivo, fromLast = TRUE), c("archivo", "fecha_captura", "sha256")]
  m$existe <- file.exists(file.path(crudo, m$archivo))
  m$sha256_actual <- vapply(seq_len(nrow(m)), function(i) {
    if (m$existe[i]) sha256_archivo(file.path(crudo, m$archivo[i])) else NA_character_
  }, character(1))
  m$ok <- m$existe & m$sha256_actual == m$sha256
  m
}
