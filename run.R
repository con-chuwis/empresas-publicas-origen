#!/usr/bin/env Rscript
# Punto de entrada: baja las fuentes, verifica los archivos originales, calcula, escribe las tablas y las figuras,
# compara las cifras con las del artículo y renderiza el informe de metodología (informe/metodologia.html).
#
#   Rscript run.R                 # con red: baja de nuevo el reporte de la OFEP y el IPC del INE, y todo lo demás
#   Rscript run.R --sin-red       # solo con los archivos de datos/crudo/
#   Rscript run.R --sin-informe   # sin renderizar informe/metodologia.qmd

args <- commandArgs(trailingOnly = TRUE)
raiz <- local({
  f <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  if (length(f)) dirname(normalizePath(f)) else getwd()
})
setwd(raiz)
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f, encoding = "UTF-8")

crudo <- "datos/crudo"
if (!"--sin-red" %in% args) bajar_todo(crudo)

message("Verificando el sha256 de los archivos originales…")
v <- verificar_manifiesto(crudo)
if (!all(v$ok)) {
  print(v[!v$ok, c("archivo", "sha256", "sha256_actual")])
  stop("Hay archivos que no cuadran con su sha256 en datos/crudo/fuentes.csv")
}
message("  ", nrow(v), " archivos, todos con su sha256.")

message("Calculando…")
res <- calcular("datos")
message(sprintf("  %d empresas en la OFEP, %d con balance de 2024 o 2025; serie %d-%d",
                length(unique(res$balances$sigla)), nrow(res$evaluacion), min(SERIE_ANIOS), max(SERIE_ANIOS)))

dir.create("salida", showWarnings = FALSE)
escribir <- function(x, nombre) utils::write.csv(x, file.path("salida", nombre), row.names = FALSE, na = "",
                                                 fileEncoding = "UTF-8")
escribir(res$evaluacion, "empresas.csv")
serie <- res$serie
serie$resultado_operativo_real <- round(serie$resultado_operativo_real, 1)
escribir(serie, "origenes.csv")
ia <- res$ipc_anual[res$ipc_anual$anio %in% SERIE_ANIOS, ]
ia$factor_a_bs_2025 <- round(factor_real(ia$anio, res$ipc_anual), 6)
ia$ipc_promedio <- round(ia$ipc_promedio, 6)
escribir(ia, "ipc_anual.csv")
escribir(tabla_creditos(res$creditos, res$empresas), "creditos_bcb_finpro.csv")
cifras <- cifras_articulo(res)
escribir(cifras, "cifras.csv")
message("  salida/empresas.csv, origenes.csv, ipc_anual.csv, creditos_bcb_finpro.csv, cifras.csv")

message("Figuras…")
rutas <- guardar_figuras(res, "salida/figuras")
message("  ", paste(rutas, collapse = ", "))

message("Concordancia con el artículo…")
cr <- crudos_como_referencia(crudo)
cc <- concordancia(cifras)
escribir(cc, "concordancia.csv")
if (!cr$iguales) {
  message("  Aviso: los archivos originales ya no son los del artículo (", paste(cr$distintos, collapse = ", "),
          "). Las diferencias pueden venir de los datos nuevos.")
}
message("  ", sum(cc$coincide), " de ", nrow(cc), " cifras coinciden.")
if (!all(cc$coincide)) print(cc[!cc$coincide, c("clave", "publicado", "valor_referencia", "valor_r")], row.names = FALSE)
if (cr$iguales && !all(cc$coincide)) stop("Las cifras no concuerdan con las del artículo con los mismos archivos.")

if (!"--sin-informe" %in% args) {
  message("Renderizando informe/metodologia.qmd…")
  st <- system2("quarto", c("render", "informe/metodologia.qmd", "--quiet"))
  if (st != 0) stop("quarto render falló")
  message("  informe/metodologia.html")
}
message("Listo.")
