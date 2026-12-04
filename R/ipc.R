# IPC del INE y paso a bolivianos de 2025.
#
# El cuadro 1.1 de la serie empalmada trae una fila "MES" con los años en columnas y una fila por mes. Antes de 2018 el
# INE empalma la serie desde la Base 2007; desde 2018 es la Base 2016.

MESES <- c(ENERO = 1, FEBRERO = 2, MARZO = 3, ABRIL = 4, MAYO = 5, JUNIO = 6, JULIO = 7, AGOSTO = 8,
           SEPTIEMBRE = 9, SETIEMBRE = 9, OCTUBRE = 10, NOVIEMBRE = 11, DICIEMBRE = 12)

#' IPC mensual del INE (cuadro 1.1 de la serie histórica empalmada).
#'
#' @param ruta XLSX del INE.
#' @return data.frame con `anio`, `mes` (1 a 12) e `ipc` (Base 2016=100).
leer_ipc_ine <- function(ruta) {
  hojas <- readxl::excel_sheets(ruta)
  hoja <- hojas[grepl("1\\.1\\b", hojas)]
  if (!length(hoja)) stop("No encontré el cuadro 1.1 en ", ruta)
  x <- suppressMessages(as.data.frame(readxl::read_excel(ruta, sheet = hoja[1], col_names = FALSE)))
  primera <- toupper(trimws(as.character(x[[1]])))
  fila_mes <- which(primera == "MES")[1]
  if (is.na(fila_mes)) stop("No encontré la fila MES en el cuadro 1.1")
  anios <- suppressWarnings(as.integer(unlist(x[fila_mes, -1])))
  filas <- which(primera %in% names(MESES))
  filas <- filas[filas > fila_mes]
  out <- do.call(rbind, lapply(filas, function(i) {
    v <- suppressWarnings(as.numeric(unlist(x[i, -1])))
    data.frame(anio = anios, mes = unname(MESES[primera[i]]), ipc = v)
  }))
  out <- out[!is.na(out$anio) & !is.na(out$ipc), ]
  out <- out[order(out$anio, out$mes), ]
  rownames(out) <- NULL
  out
}

#' IPC promedio de cada año (media simple de los meses publicados).
#' @return data.frame con `anio`, `meses` e `ipc_promedio`.
ipc_anual <- function(ipc) {
  a <- stats::aggregate(ipc ~ anio, data = ipc, FUN = mean)
  n <- stats::aggregate(ipc ~ anio, data = ipc, FUN = length)
  data.frame(anio = a$anio, meses = n$ipc, ipc_promedio = a$ipc)
}

#' Factor para pasar bolivianos de cada año a bolivianos de `base`: IPC promedio de `base` / IPC promedio del año.
factor_real <- function(anios, ipc_a, base = 2025) {
  i <- match(c(base, anios), ipc_a$anio)
  if (anyNA(i)) stop("Falta el IPC de ", paste(c(base, anios)[is.na(i)], collapse = ", "))
  if (ipc_a$meses[i[1]] < 12) stop("El IPC de ", base, " no tiene los 12 meses")
  ipc_a$ipc_promedio[i[1]] / ipc_a$ipc_promedio[i[-1]]
}
