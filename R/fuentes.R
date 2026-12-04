# Dónde está cada fuente y cómo se baja.
#
# - OFEP: "Reporte Centralizador Anual" (página "Información de las Empresas Públicas" de www.ofep.gob.bo), un XLSX con
#   el balance y los resultados de 2006 a 2025 de las 67 empresas públicas del nivel central y tres hojas de créditos.
# - INE: Índice de Precios al Consumidor, serie histórica empalmada (Base 2016=100), cuadro 1.1 (índice mensual). El
#   INE publica el archivo en su nube con un enlace que cambia; se toma de la página de la serie.

OFEP_URL <- "https://www.ofep.gob.bo/sites/default/files/2026-09/Reporte%20OFEP.xlsx"
OFEP_ARCHIVO <- "ofep/reporte_ofep_2026-09.xlsx"
INE_PAGINA <- "https://www.ine.gob.bo/index.php/serie-historica-empalmada/"
INE_ENLACE <- "Índice General, Variación Mensual, Acumulada y a 12 Meses"
INE_ARCHIVO <- "ine/ipc_serie_empalmada.xlsx"

#' Busca en la página del INE el enlace de descarga del índice general (nube.ine.gob.bo).
enlace_ine <- function(html) {
  m <- regmatches(html, regexpr(paste0('href="https://nube\\.ine\\.gob\\.bo/[^"]*">', INE_ENLACE, "<"), html))
  if (!length(m)) stop("No encontré el enlace \"", INE_ENLACE, "\" en ", INE_PAGINA)
  sub('^href="([^"]*)".*$', "\\1", m)
}

#' Baja de nuevo el XLSX de la OFEP y el IPC del INE a `crudo/` y actualiza el manifiesto.
bajar_todo <- function(crudo = "datos/crudo") {
  message("Bajando el reporte de la OFEP…")
  cambio <- guardar(crudo, OFEP_ARCHIVO, bajar(OFEP_URL), OFEP_URL,
                    paste("OFEP, Reporte Centralizador Anual: balance y resultados 2006-2025 de las empresas públicas",
                          "del nivel central, créditos, cuotas vencidas y próximos pagos"))
  message(if (cambio) "  nuevo contenido" else "  sin cambios")
  message("Bajando el IPC del INE…")
  html <- rawToChar(bajar(INE_PAGINA))
  Encoding(html) <- "UTF-8"
  url <- enlace_ine(html)
  cambio <- guardar(crudo, INE_ARCHIVO, bajar(url), url,
                    paste("INE, IPC Bolivia, índice general mensual, serie histórica empalmada (Base 2016=100);",
                          "enlace tomado de", INE_PAGINA))
  message(if (cambio) "  nuevo contenido" else "  sin cambios")
  invisible(TRUE)
}
