# Lectura del "Reporte Centralizador Anual" de la OFEP.
#
# Hoja "Reporte-Financiero": una fila por empresa y gestión (2006-2025), con las cuentas del balance y del estado de
# resultados en bolivianos corrientes. La OFEP repite las 67 empresas en los 20 años; si una empresa no existía o no
# reportó, su fila trae todo en cero o vacío, y esa fila se descarta.
#
# Hojas de créditos (un crédito por fila, con su acreedor en `fuente`):
#   Creditos_desembolsos_pagos_retr   monto autorizado y desembolsado, capital e interés pagados (bolivianos)
#   cred_proximos_pagos_todos         cuotas programadas de mayo a diciembre de 2026 (bolivianos)
#   Creditos vencidos Desagregado     cuotas vencidas de 2019 a abril de 2026, en MILLONES de bolivianos

# Columnas de la OFEP que se leen y su nombre aquí. Una fila se descarta si todas están en cero o vacías.
CAMPOS_OFEP <- c(
  CAL_ACTIVO = "activo", CAL_ACTIVO_CORRIENTE = "activo_corriente", CAL_ACTIVO_NO_CORRIENTE = "activo_no_corriente",
  CAL_ACTIVO_DISPONIBLE = "disponible", CAL_PASIVO = "pasivo", CAL_PASIVO_CORRIENTE = "pasivo_corriente",
  CAL_PASIVO_NO_CORRIENTE = "pasivo_no_corriente", CAL_PATRIMONIO = "patrimonio",
  CAL_RESULTADO_ACUMULADO = "resultado_acumulado", CAL_DEUDA_FINANCIERA_LP = "deuda_financiera_lp",
  CAL_DEUDA_FINANCIERA_CP = "deuda_financiera_cp", CAL_DEUDAS_FISCALES = "deudas_fiscales",
  CAL_DEUDAS_SOCIALES = "deudas_sociales", CAL_INGRESOS_OPERATIVOS = "ingresos_operativos",
  CAL_COSTO_DE_VENTAS = "costo_ventas", CAL_GASTOS_OPERATIVOS = "gastos_operativos",
  CAL_GASTOS_ADMINISTRATIV = "gastos_administrativos", CAL_GASTOS_COMERCIAL = "gastos_comerciales",
  CAL_GASTOS_PERSONAL = "gastos_personal", CAL_SUELDOS_Y_SALARIOS = "sueldos", CAL_ALQUILERES = "alquileres",
  CAL_GASTOS_FINANCIEROS = "gastos_financieros", CAL_OTROS_GASTOS = "otros_gastos",
  CAL_OTROS_INGRESOS = "otros_ingresos", CAL_IMPUESTOS = "impuestos",
  CAL_UTILIDAD_OPERATIVA = "utilidad_operativa", CAL_UTILIDAD_NETA = "utilidad_neta"
)

# Acreedores que cuentan como "Banco Central": el BCB (créditos directos) y el FINPRO, su fondo para la industria.
ACREEDORES_BCB <- c("BCB", "FINPRO")

#' Balances anuales de la OFEP, una fila por empresa y gestión con datos.
#'
#' @param ruta XLSX de la OFEP.
#' @return data.frame con `sigla` (el nombre con que la OFEP identifica a la empresa), `nombre_legal`, `ministerio`,
#'   `anio` y las cuentas de `CAMPOS_OFEP` en bolivianos corrientes (NA si la celda está vacía).
leer_ofep_balances <- function(ruta) {
  x <- as.data.frame(readxl::read_excel(ruta, sheet = "Reporte-Financiero"))
  x <- x[!is.na(x$EMPRESA) & trimws(x$EMPRESA) != "", ]
  faltan <- setdiff(names(CAMPOS_OFEP), names(x))
  if (length(faltan)) stop("Faltan columnas en la hoja Reporte-Financiero: ", paste(faltan, collapse = ", "))
  out <- data.frame(sigla = trimws(x$EMPRESA), nombre_legal = trimws(x$NOMBRE_LEGAL),
                    ministerio = trimws(x$MINISTERIO), anio = as.integer(x[["GESTIÓN"]]))
  for (col in names(CAMPOS_OFEP)) out[[CAMPOS_OFEP[[col]]]] <- suppressWarnings(as.numeric(x[[col]]))
  valores <- as.matrix(out[, unname(CAMPOS_OFEP)])
  con_dato <- rowSums(!is.na(valores) & valores != 0) > 0
  out <- out[con_dato, ]
  out <- out[order(out$sigla, out$anio), ]
  rownames(out) <- NULL
  out
}

# Lee una hoja de créditos con sus cabeceras normalizadas (sin espacios a los lados).
hoja_creditos <- function(ruta, hoja) {
  x <- as.data.frame(readxl::read_excel(ruta, sheet = hoja))
  names(x) <- trimws(names(x))
  x <- x[rowSums(!is.na(x)) > 0, ]
  x$empresa <- trimws(x$empresa)
  x$fuente <- trimws(x$fuente)
  x
}

# Suma columnas de `x` por empresa y acreedor (los NA cuentan como cero).
sumar_por <- function(x, columnas, nombres) {
  for (c in columnas) x[[c]] <- suppressWarnings(as.numeric(x[[c]]))
  x[columnas][is.na(x[columnas])] <- 0
  a <- stats::aggregate(x[columnas], by = list(empresa = x$empresa, fuente = x$fuente), FUN = sum)
  names(a)[-(1:2)] <- nombres
  a
}

#' Créditos de las empresas públicas por empresa y acreedor, en bolivianos.
#'
#' @param ruta XLSX de la OFEP.
#' @return data.frame con `empresa`, `fuente` (acreedor), `desembolsado`, `capital_pagado`, `interes_pagado`,
#'   `cuotas_2026` (cuotas de mayo a diciembre de 2026) y `vencido` (cuotas vencidas, ya pasadas a bolivianos).
leer_ofep_creditos <- function(ruta) {
  d <- sumar_por(hoja_creditos(ruta, "Creditos_desembolsos_pagos_retr"),
                 c("monto_desembolsado", "capital pagado", "interes pagado"),
                 c("desembolsado", "capital_pagado", "interes_pagado"))
  p <- sumar_por(hoja_creditos(ruta, "cred_proximos_pagos_todos"), "total_cuota_bo", "cuotas_2026")
  v <- sumar_por(hoja_creditos(ruta, "Creditos vencidos Desagregado"), "total_cuota_bo", "vencido")
  v$vencido <- v$vencido * 1e6          # esta hoja viene en millones; las otras dos, en bolivianos
  out <- Reduce(function(a, b) merge(a, b, by = c("empresa", "fuente"), all = TRUE), list(d, p, v))
  num <- c("desembolsado", "capital_pagado", "interes_pagado", "cuotas_2026", "vencido")
  out[num][is.na(out[num])] <- 0
  out[order(out$empresa, out$fuente), c("empresa", "fuente", num)]
}

#' Créditos del Banco Central (BCB y FINPRO) sumados por empresa, en bolivianos.
creditos_bcb <- function(creditos) {
  x <- creditos[creditos$fuente %in% ACREEDORES_BCB, ]
  stats::aggregate(x[c("desembolsado", "capital_pagado", "cuotas_2026", "vencido")], by = list(sigla = x$empresa),
                   FUN = sum)
}
