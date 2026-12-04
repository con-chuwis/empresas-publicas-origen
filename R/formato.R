# Formato de números en español: punto para los miles, coma para los decimales y el signo menos tipográfico.

#' Número con separador de miles "." y decimal ",".
num <- function(x, d = 0) {
  s <- formatC(abs(x), format = "f", digits = d, big.mark = ".", decimal.mark = ",")
  ifelse(x < 0 & round(abs(x), d) > 0, paste0("−", s), s)
}

#' Número con su signo siempre visible ("+1.960", "−2.121").
con_signo <- function(x, d = 0) ifelse(x > 0, paste0("+", num(x, d)), num(x, d))

#' Porcentaje en español ("2,9 %").
pct <- function(x, d = 1) paste0(num(x, d), " %")
