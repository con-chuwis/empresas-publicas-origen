# Las cifras que cita el artículo, cada una con su clave (la misma de datos/referencia/cifras_articulo.csv).
#
# Las cifras de pérdidas van en positivo, como las dice el texto ("perdió Bs 235 millones").

#' Calcula las cifras del artículo.
#' @param res Resultado de `calcular()`.
#' @return data.frame con `clave` y `valor`.
cifras_articulo <- function(res) {
  ev <- res$evaluacion
  bal <- res$balances
  emp <- res$empresas[res$empresas$sigla %in% bal$sigla, ]     # las 67 de la OFEP
  sin_matriz <- ev[ev$nivel != "matriz", ]
  de_origen <- function(o) sin_matriz[sin_matriz$origen == ORIGENES[[o]], ]
  nac <- de_origen("nacionalizadas")
  cre <- de_origen("creadas")
  op <- function(d) sum(d$resultado_operativo)
  emp_op <- function(s) {
    x <- ev$resultado_operativo[ev$sigla == s]
    if (length(x) != 1) stop("No encontré a ", s, " en el último balance")
    x
  }
  campo <- function(s, col) ev[[col]][ev$sigla == s]
  anual <- function(s) {
    b <- bal[bal$sigla == s & !is.na(bal$utilidad_operativa), ]
    stats::setNames(b$utilidad_operativa / M, b$anio)
  }
  serie <- function(o) {
    s <- res$serie[res$serie$origen == ORIGENES[[o]], ]
    s$resultado_operativo_real[order(s$anio)]
  }

  # Los seis cierres y lo que perdieron todas las empresas en rojo (las 66 con balance reciente, matrices incluidas)
  seis <- ev[ev$cierre_anunciado, ]
  if (nrow(seis) != nrow(res$cierres)) stop("No encontré en la OFEP a todas las empresas del anuncio de cierre")
  perdida_seis <- -sum(seis$resultado_operativo[seis$resultado_operativo < 0])
  perdida_total <- -sum(ev$resultado_operativo[ev$resultado_operativo < 0])

  ylb <- anual("YLB")
  ges <- anual("GESTORA")
  boa <- anual("BoA")
  nac_s <- serie("nacionalizadas")
  cre_s <- serie("creadas")

  v <- c(
    # El contraste del inicio
    "op.ende_transmision" = abs(emp_op("ENDE TRANSMISIÓN S.A.")),
    "op.ylb" = abs(emp_op("YLB")),
    "ylb.anios" = length(ylb),
    "ylb.rojo" = sum(ylb < 0),
    "nac.n" = nrow(nac),
    "nac.op" = op(nac),
    "cre.n" = nrow(cre),
    "cre.perdida" = -op(cre),
    # Los seis cierres
    "seis.creadas" = sum(seis$origen == ORIGENES[["creadas"]]),
    "op.seis" = perdida_seis,
    "op.seis_pct" = 100 * perdida_seis / perdida_total,
    "seis.de_arce" = sum(seis$gobierno_creacion == "Luis Arce"),
    "seis.nunca_vendieron" = sum(seis$nunca_vendio),
    "seis.sin_ventas_patrimonio" = sum(seis$patrimonio[seis$nunca_vendio], na.rm = TRUE),
    # Qué empresas tiene el Estado
    "ofep.empresas" = length(unique(bal$sigla)),
    "matrices" = sum(emp$nivel == "matriz"),
    "filiales" = sum(emp$nivel == "filial"),
    "sector.n" = length(unique(emp$sector)),
    "sector.tradicionales" = sum(emp$sector %in% RUBROS_TRADICIONALES),
    # Once años
    "serie.anios" = length(SERIE_ANIOS),
    "serie.nac_positivos" = sum(nac_s > 0),
    "serie.cre_negativos" = sum(cre_s < 0),
    "serie.nac_suma" = sum(nac_s),
    "serie.cre_suma" = -sum(cre_s),
    # Excepciones
    "op.ypfb_chaco" = abs(emp_op("YPFB CHACO S.A.")),
    "op.vinto" = abs(emp_op("EMV")),
    "cre.ganan" = sum(cre$resultado_operativo > 0),
    "cre.mayor_ganancia" = max(cre$resultado_operativo),
    "op.editorial" = emp_op("EDITORIAL DEL ESTADO"),
    "op.epcoro" = abs(emp_op("EPCORO")),
    # Lo que heredaron
    "gestora.primer_anio" = min(as.integer(names(ges))),
    "gestora.anios_antes" = sum(as.integer(names(ges)) <= 2021),
    "gestora.rojo_antes" = sum(as.integer(names(ges)) <= 2021 & ges < 0),
    "gestora.op_2023" = unname(ges["2023"]),
    "gestora.op_2024" = unname(ges["2024"]),
    "gestora.op_2025" = unname(ges["2025"]),
    "boa.rojo_2018_2021" = sum(boa[as.character(2018:2021)] < 0),
    "serie.ree_positivos" = sum(serie("reemplazo") > 0),
    # Lo que deben
    "cre.bcb" = sum(cre$bcb_recibido, na.rm = TRUE),
    "nac.bcb" = sum(nac$bcb_recibido, na.rm = TRUE),
    "ylb.bcb" = campo("YLB", "bcb_recibido"),
    "ylb.devuelto" = campo("YLB", "bcb_devuelto_pct"),
    "ecebol.bcb" = campo("ECEBOL", "bcb_recibido"),
    "ecebol.devuelto" = campo("ECEBOL", "bcb_devuelto_pct"),
    "op.ecebol" = abs(emp_op("ECEBOL")),
    "costo.cuotas_bcb_2026" = sum(ev$cuotas_bcb_2026, na.rm = TRUE),
    "op.teleferico" = abs(emp_op("MI TELEFÉRICO"))
  )
  data.frame(clave = names(v), valor = unname(v))
}
