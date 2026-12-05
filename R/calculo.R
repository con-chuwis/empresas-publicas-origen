# El cálculo: el último balance de cada empresa, su resultado operativo, sus créditos del Banco Central y la serie
# 2015-2025 por origen en bolivianos de 2025.
#
# Resultado operativo (`utilidad_operativa` de la OFEP): lo que la empresa gana o pierde con su negocio antes de
# intereses, impuestos y otros ingresos, con la depreciación incluida (la OFEP no la publica por empresa). No es el
# "déficit operativo" en el sentido de caja, que deja fuera la depreciación. Se usa en lugar de la utilidad final
# porque esta puede incluir transferencias del Tesoro.

M <- 1e6                       # las cifras van en millones de bolivianos
ANIO_BASE <- 2025              # bolivianos de 2025
SERIE_ANIOS <- 2015:2025       # 2015: primer año completo con todas las nacionalizadas ya en manos del Estado
ULTIMO_MINIMO <- 2024          # empresas con balance hasta 2024 o después (deja fuera a Entel Bolivia SAC, hasta 2020)
SIN_VENTAS <- 0.1 * M          # "nunca vendió": menos de Bs 100.000 de ingresos en todos sus años
# Empresas que registran sus ventas como otros ingresos. EPCORO compra oro y se lo vende al BCB: Bs 1.893 M en 2024 y
# Bs 2.505 M en 2025 en CAL_OTROS_INGRESOS, con la compra en gastos administrativos. Su utilidad operativa ya los neta;
# aquí solo se cuentan como ventas, para que no figure como "nunca vendió" (corrección del 05-12-2026).
VENTAS_EN_OTROS_INGRESOS <- c("EPCORO")

#' Lee todas las entradas: el XLSX de la OFEP, el IPC del INE, el catálogo y la lista de cierres.
#' @param datos Carpeta `datos/` del repositorio.
leer_insumos <- function(datos = "datos") {
  crudo <- file.path(datos, "crudo")
  ipc <- leer_ipc_ine(file.path(crudo, INE_ARCHIVO))
  list(
    balances = leer_ofep_balances(file.path(crudo, OFEP_ARCHIVO)),
    creditos = leer_ofep_creditos(file.path(crudo, OFEP_ARCHIVO)),
    ipc = ipc,
    ipc_anual = ipc_anual(ipc),
    empresas = leer_empresas(file.path(datos, "curado", "empresas.csv")),
    cierres = leer_cierres(file.path(datos, "curado", "cierres_2026-12-02.csv"))
  )
}

#' Una fila por empresa con su último balance (2025, o 2024 si no hay 2025), en millones de bolivianos.
#'
#' Los montos por empresa se redondean a dos decimales (créditos y cuotas, a uno), como en la tabla publicada, y las
#' sumas del artículo se hacen sobre esos valores.
#'
#' @return data.frame con los datos del catálogo, `anio_dato`, `ingresos`, `resultado_operativo`, `utilidad_neta`,
#'   `patrimonio`, `nunca_vendio`, `bcb_recibido`, `bcb_devuelto_pct`, `cuotas_bcb_2026` y `cierre_anunciado`.
evaluar_empresas <- function(balances, empresas, creditos, cierres) {
  faltan <- setdiff(unique(balances$sigla), empresas$sigla)
  if (length(faltan)) stop("Empresas de la OFEP sin fila en el catálogo: ", paste(faltan, collapse = ", "))
  cr <- creditos_bcb(creditos)
  cero <- function(x) ifelse(is.na(x), 0, x)
  filas <- lapply(split(balances, balances$sigla), function(b) {
    ult <- max(b$anio)
    if (ult < ULTIMO_MINIMO) return(NULL)
    r <- b[b$anio == ult, ]
    k <- empresas[empresas$sigla == r$sigla, ]
    c <- cr[cr$sigla == r$sigla, ]
    ventas <- function(x) cero(x$ingresos_operativos) +
      if (r$sigla %in% VENTAS_EN_OTROS_INGRESOS) cero(x$otros_ingresos) else 0
    des <- if (nrow(c)) c$desembolsado else NA_real_
    data.frame(
      sigla = r$sigla, nombre = k$nombre, nombre_completo = k$nombre_completo, que_hace = k$que_hace,
      sector = k$sector, rubro = unname(RUBROS[k$sector]), nivel = k$nivel, corporacion = k$corporacion,
      origen = k$origen, anio_creacion = k$anio_creacion, gobierno_creacion = k$gobierno_creacion, anio_dato = ult,
      ingresos = round(ventas(r) / M, 2),
      resultado_operativo = round(cero(r$utilidad_operativa) / M, 2),
      utilidad_neta = round(cero(r$utilidad_neta) / M, 2),
      patrimonio = round(r$patrimonio / M, 2),
      nunca_vendio = all(ventas(b) < SIN_VENTAS),
      bcb_recibido = if (nrow(c)) round(des / M, 1) else NA_real_,
      bcb_devuelto_pct = if (nrow(c) && des > 0) round(100 * c$capital_pagado / des, 1) else NA_real_,
      cuotas_bcb_2026 = if (nrow(c)) round(c$cuotas_2026 / M, 1) else NA_real_,
      cierre_anunciado = r$sigla %in% cierres$sigla
    )
  })
  out <- do.call(rbind, filas)
  out <- out[order(out$resultado_operativo), ]
  rownames(out) <- NULL
  out
}

#' Resultado operativo de cada origen por año, en millones de bolivianos de 2025, sin las cuatro matrices.
#'
#' Cada año suma a las empresas que reportaron ese año. Se deflacta con el IPC promedio de cada año.
#' @return data.frame con `anio`, `origen` y `resultado_operativo_real` (una fila por año y origen).
serie_por_origen <- function(balances, empresas, ipc_a, anios = SERIE_ANIOS, base = ANIO_BASE) {
  k <- empresas[match(balances$sigla, empresas$sigla), ]
  x <- balances[k$nivel != "matriz" & balances$anio %in% anios & !is.na(balances$utilidad_operativa), ]
  x$origen <- empresas$origen[match(x$sigla, empresas$sigla)]
  x$real <- x$utilidad_operativa * factor_real(x$anio, ipc_a, base) / M
  todo <- expand.grid(anio = anios, origen = unname(ORIGENES), stringsAsFactors = FALSE)
  s <- stats::aggregate(real ~ anio + origen, data = x, FUN = sum)
  out <- merge(todo, s, all.x = TRUE)
  out$real[is.na(out$real)] <- 0
  names(out)[names(out) == "real"] <- "resultado_operativo_real"
  out$origen <- factor(out$origen, levels = ORIGENES)
  out <- out[order(out$origen, out$anio), ]
  out$origen <- as.character(out$origen)
  rownames(out) <- NULL
  out
}

#' Créditos del BCB y del FINPRO por empresa (millones de Bs), para la salida.
tabla_creditos <- function(creditos, empresas) {
  cr <- creditos_bcb(creditos)
  out <- data.frame(sigla = cr$sigla, nombre = empresas$nombre[match(cr$sigla, empresas$sigla)],
                    origen = empresas$origen[match(cr$sigla, empresas$sigla)],
                    desembolsado = round(cr$desembolsado / M, 1), capital_pagado = round(cr$capital_pagado / M, 1),
                    devuelto_pct = ifelse(cr$desembolsado > 0, round(100 * cr$capital_pagado / cr$desembolsado, 1), NA),
                    cuotas_may_dic_2026 = round(cr$cuotas_2026 / M, 1), vencido = round(cr$vencido / M, 1))
  out[order(-out$desembolsado), ]
}

#' Todo el cálculo a partir de la carpeta `datos/`.
#' @return lista con las entradas leídas, `evaluacion` (una fila por empresa) y `serie` (por origen y año).
calcular <- function(datos = "datos") {
  e <- leer_insumos(datos)
  e$evaluacion <- evaluar_empresas(e$balances, e$empresas, e$creditos, e$cierres)
  e$serie <- serie_por_origen(e$balances, e$empresas, e$ipc_anual)
  e
}
