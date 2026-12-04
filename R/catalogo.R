# Catálogo de empresas (datos/curado/empresas.csv), origen, rubros y la lista de cierres anunciados.

# Los cinco orígenes, en el orden en que se fueron sumando:
#   históricas               creadas antes de 2006 (YPFB, COMIBOL, ENDE, Entel, empresas militares, de puertos o medios)
#   nacionalizadas           capitalizadas o privadas que el Estado recuperó entre 2006 y 2014
#   filiales nuevas          las que las corporaciones crearon o compraron después
#   reemplazaron a un privado no compraron la empresa, se quedaron con su mercado (BoA, la Gestora y DAB)
#   creadas desde cero       fundadas por el Estado desde 2006
ORIGENES <- c(
  historicas = "Históricas (antes de 2006)",
  nacionalizadas = "Nacionalizadas (2006-2014)",
  filiales = "Filiales nuevas de las corporaciones",
  reemplazo = "Reemplazaron a un privado",
  creadas = "Creadas desde cero (2006-2025)"
)

# Rubros: el sector que la OFEP asigna a cada empresa, con el nombre que usa el artículo.
RUBROS <- c(
  "Minería y metalurgia" = "Minería y metalurgia", "Hidrocarburos" = "Petróleo y gas",
  "Electricidad" = "Electricidad", "Telecomunicaciones" = "Telecomunicaciones", "Medios" = "Medios",
  "Transporte aéreo" = "Transporte aéreo", "Transporte urbano" = "Transporte urbano",
  "Alimentos y agro" = "Alimentos y agro", "Industria" = "Fábricas", "Logística y puertos" = "Puertos y aduana",
  "Construcción" = "Construcción", "Servicios financieros" = "Servicios financieros"
)
# Orden editorial del gráfico de rubros: primero los tradicionales del Estado (recursos naturales y servicios básicos),
# después los que se fueron sumando; los demás van al final, de más a menos empresas.
ORDEN_RUBROS <- c("Minería y metalurgia", "Hidrocarburos", "Electricidad", "Telecomunicaciones", "Medios",
                  "Transporte aéreo", "Transporte urbano", "Alimentos y agro")
RUBROS_TRADICIONALES <- ORDEN_RUBROS[1:4]

#' Catálogo de las empresas públicas: nombre, qué hace, rubro, nivel (matriz, filial o independiente), origen, año y
#' norma de creación, gobierno que la creó y enlace a la fuente.
leer_empresas <- function(ruta = "datos/curado/empresas.csv") {
  x <- utils::read.csv(ruta, colClasses = "character", encoding = "UTF-8", na.strings = character())
  malos <- setdiff(x$origen, ORIGENES)
  if (length(malos)) stop("Origen desconocido en el catálogo: ", paste(malos, collapse = ", "))
  if (anyDuplicated(x$sigla)) stop("Siglas repetidas en el catálogo")
  x
}

#' Las empresas cuyo cierre anunció el Gobierno el 2 de diciembre de 2026.
leer_cierres <- function(ruta = "datos/curado/cierres_2026-12-02.csv") {
  utils::read.csv(ruta, colClasses = "character", encoding = "UTF-8")
}

#' Orden de los rubros en el gráfico: los de `ORDEN_RUBROS` en su orden y después los demás, de más a menos empresas.
ordenar_rubros <- function(sectores) {
  n <- table(sectores)
  presentes <- names(n)
  conocidos <- intersect(ORDEN_RUBROS, presentes)
  resto <- setdiff(presentes, conocidos)
  c(conocidos, resto[order(-n[resto], resto)])
}
