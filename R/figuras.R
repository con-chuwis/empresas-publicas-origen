# Las cuatro figuras del artículo, en versión estática (ggplot2).
#
#   rubros-empresas      las 67 empresas por rubro; en oscuro, las cuatro corporaciones
#   origen-empresas      un círculo por empresa en la fila de su origen: posición = resultado operativo del último
#                        balance, área = ventas; sin las cuatro matrices
#   origen-anios         resultado operativo de cada origen, 2015-2025, en bolivianos de 2025
#   perdidas-y-cierres   las que más pierden frente a la lista de cierres del 2 de diciembre de 2026
#
# Las dos primeras se componen en puntos tipográficos (1/72 de pulgada), con el título y la nota dentro del lienzo, para
# que las etiquetas y los círculos tengan su tamaño real en el PNG.

# Colores de la pieza
COLOR_ORIGEN <- c(
  "Históricas (antes de 2006)" = "#b9b5b0", "Nacionalizadas (2006-2014)" = "#3b3350",
  "Filiales nuevas de las corporaciones" = "#e3b23c", "Reemplazaron a un privado" = "#6b4c8c",
  "Creadas desde cero (2006-2025)" = "#8c1d2f"
)
COLOR_SIGNO <- c(gana = "#3b3350", pierde = "#c0392b", nada = "#b9b5b0")
COLOR_CIERRE <- c(cierra = "#8c1d2f", sigue = "#b9b5b0")
PAPEL <- "#fbf8f2"
TINTA <- "#171717"
SUAVE <- "#555555"
GUIA <- "#d8d2c8"
FAMILIA <- "sans"
FUENTE_OFEP <- "balances de las empresas en el Reporte centralizador de la OFEP (corte a sep-2026)"

# Orígenes que el artículo muestra en sus gráficos de origen (las históricas y las filiales nuevas, solo a pedido)
ORIGENES_GRAFICO <- ORIGENES[c("nacionalizadas", "reemplazo", "creadas")]

# --- Texto ------------------------------------------------------------------------------------------------------------

#' Ancho de un texto en puntos (con la fuente del sistema; si no se puede medir, una estimación).
ancho_texto <- function(s, size, bold = FALSE) {
  w <- tryCatch(systemfonts::string_width(s, family = FAMILIA, weight = if (bold) "bold" else "normal", size = size, res = 72),
                error = function(e) NULL)
  if (is.null(w) || anyNA(w)) nchar(s) * size * 0.55 else w
}

#' Parte un texto en líneas que no pasen de `ancho` puntos.
envolver <- function(texto, ancho, size, bold = FALSE) {
  lineas <- character()
  actual <- ""
  for (p in strsplit(texto, " ", fixed = TRUE)[[1]]) {
    prueba <- if (nzchar(actual)) paste(actual, p) else p
    if (nzchar(actual) && ancho_texto(prueba, size, bold) > ancho) {
      lineas <- c(lineas, actual)
      actual <- p
    } else {
      actual <- prueba
    }
  }
  c(lineas, actual)
}

# Acumula textos para un lienzo en puntos: cada fila es una línea con su posición, tamaño, peso y color.
texto <- function(x, y, label, size = 10, bold = FALSE, col = TINTA, hjust = 0, vjust = 1) {
  data.frame(x = x, y = y, label = label, size = size, ff = ifelse(bold, "bold", "plain"), col = col,
             hjust = hjust, vjust = vjust)
}

# Un párrafo envuelto a partir de `y` (borde superior). Devuelve las líneas y la `y` donde termina.
parrafo <- function(s, y, ancho, size, bold = FALSE, col = TINTA, interlinea = 1.3, x = 0) {
  l <- envolver(s, ancho, size, bold)
  ys <- y - (seq_along(l) - 1) * size * interlinea
  list(t = texto(x, ys, l, size, bold, col), y = y - length(l) * size * interlinea)
}

# Capas de texto de un lienzo (tamaño en puntos, sin escalas)
capa_textos <- function(t) {
  ggplot2::geom_text(data = t, ggplot2::aes(x = x, y = y, label = label, size = I(size / ggplot2::.pt),
                                            fontface = ff, colour = I(col), hjust = hjust, vjust = vjust),
                     family = FAMILIA, lineheight = 1, inherit.aes = FALSE)
}

# Lienzo vacío de `ancho` × `alto` puntos (y hacia abajo en negativo), sin márgenes, para guardar a tamaño exacto
lienzo <- function(ancho, alto, margen = 18) {
  p <- ggplot2::ggplot() +
    ggplot2::coord_fixed(xlim = c(-margen, ancho + margen), ylim = c(-alto - margen, margen), expand = FALSE,
                         clip = "off") +
    ggplot2::theme_void() +
    ggplot2::theme(plot.background = ggplot2::element_rect(fill = PAPEL, colour = NA),
                   plot.margin = ggplot2::margin(0, 0, 0, 0))
  p
}

# Pega al gráfico su tamaño en pulgadas (el del lienzo, para que un punto del lienzo sea un punto del PNG)
con_tamano <- function(p, ancho, alto, margen = 18) {
  attr(p, "pulgadas") <- c((ancho + 2 * margen) / 72, (alto + 2 * margen) / 72)
  p
}

# Título, bajada y, al final, la nota y la fuente (comunes a los lienzos)
encabezado <- function(titulo, bajada, ancho) {
  a <- parrafo(titulo, 0, ancho, 17, bold = TRUE, interlinea = 1.2)
  b <- parrafo(bajada, a$y - 6, ancho, 10.5, col = SUAVE)
  list(t = rbind(a$t, b$t), y = b$y - 14)
}
pie <- function(nota, fuente, y, ancho) {
  a <- parrafo(nota, y, ancho, 8.5, col = SUAVE)
  b <- parrafo(fuente, a$y - 3, ancho, 8.5, col = SUAVE)
  list(t = rbind(a$t, b$t), y = b$y)
}

sin_tildes <- function(x) tolower(chartr("áéíóúüñÁÉÍÓÚÜÑ", "aeiouunAEIOUUN", x))

# --- 1. Rubros ----------------------------------------------------------------------------------------------------------

#' Las empresas públicas por rubro: una etiqueta por empresa; en oscuro, las cuatro corporaciones.
#' @param empresas Catálogo de las empresas de la OFEP (las 67).
fig_rubros <- function(empresas, ancho = 680) {
  e <- empresas
  enc <- encabezado("Las empresas públicas, por rubro",
                    paste0("Las ", nrow(e), " empresas públicas del nivel central, agrupadas por lo que hacen. ",
                           "Primero van los rubros tradicionales del Estado; después, los que se fueron sumando."),
                    ancho)
  t <- enc$t
  y <- enc$y
  cajas <- list()
  ALTO <- 19; GAP <- 5; PAD <- 7; SIZE <- 9.5
  for (s in ordenar_rubros(e$sector)) {
    l <- e[e$sector == s, ]
    l <- l[order(l$nivel != "matriz", sin_tildes(l$nombre)), ]
    rub <- if (is.na(RUBROS[s])) s else unname(RUBROS[s])
    t <- rbind(t, texto(0, y, rub, 12, bold = TRUE),
               texto(ancho_texto(rub, 12, TRUE) + 8, y - 1.5, if (nrow(l) == 1) "1 empresa" else paste(nrow(l), "empresas"),
                     10, col = SUAVE))
    y <- y - 12 - 8
    x <- 0
    for (i in seq_len(nrow(l))) {
      nombre <- sub(" S\\.A\\.$", "", l$nombre[i])
      w <- ancho_texto(nombre, SIZE, l$nivel[i] == "matriz") + 2 * PAD
      if (x > 0 && x + w > ancho) {
        x <- 0
        y <- y - ALTO - GAP
      }
      matriz <- l$nivel[i] == "matriz"
      cajas[[length(cajas) + 1]] <- data.frame(xmin = x, xmax = x + w, ymin = y - ALTO, ymax = y,
                                               fill = if (matriz) COLOR_SIGNO[["gana"]] else "white",
                                               borde = if (matriz) COLOR_SIGNO[["gana"]] else "#b9b5b0")
      t <- rbind(t, texto(x + w / 2, y - ALTO / 2, nombre, SIZE, bold = matriz, col = if (matriz) "white" else TINTA,
                          hjust = 0.5, vjust = 0.5))
      x <- x + w + GAP
    }
    y <- y - ALTO - 18
  }
  p <- pie(paste("En oscuro, las cuatro corporaciones (YPFB, ENDE, COMIBOL y Entel); sus filiales están en el mismo",
                 "rubro. El rubro es el sector que la OFEP le asigna a cada empresa."),
           paste0("Fuente: empresas y rubros, Reporte centralizador de la OFEP (corte a sep-2026); origen y qué hace ",
                  "cada empresa, catálogo de Con Chuwis con la norma de creación."), y + 4, ancho)
  t <- rbind(t, p$t)
  cajas <- do.call(rbind, cajas)
  g <- lienzo(ancho, -p$y) +
    ggplot2::geom_rect(data = cajas, ggplot2::aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax,
                                                  fill = I(fill), colour = I(borde)), linewidth = 0.35) +
    capa_textos(t)
  con_tamano(g, ancho, -p$y)
}

# --- 2. Origen: un círculo por empresa ----------------------------------------------------------------------------------

#' Enjambre: cada círculo, en su orden, se aleja del eje (arriba y abajo, alternando) hasta no pisar a los ya puestos.
#' @param cx Posición horizontal de cada círculo; `r`, su radio (mismas unidades).
#' @return El desplazamiento vertical de cada círculo.
enjambre <- function(cx, r, paso = 3, separacion = 1) {
  dy <- numeric(length(cx))
  for (i in seq_along(cx)[-1]) {
    j <- seq_len(i - 1)
    d <- 0
    k <- 1
    while (any(sqrt((cx[j] - cx[i])^2 + (dy[j] - d)^2) < r[j] + r[i] + separacion)) {
      d <- (if (k %% 2) 1 else -1) * ceiling(k / 2) * paso
      k <- k + 1
    }
    dy[i] <- d
  }
  dy
}

# Polígonos de círculos (para dibujarlos en unidades del lienzo)
poligonos <- function(cx, cy, r, n = 60) {
  a <- seq(0, 2 * pi, length.out = n + 1)[-1]
  do.call(rbind, lapply(seq_along(cx), function(i) {
    data.frame(id = i, x = cx[i] + r[i] * cos(a), y = cy[i] + r[i] * sin(a))
  }))
}

#' Cada empresa según de dónde viene: posición = resultado operativo del último balance, área = ventas.
#' @param ev `evaluacion` de `calcular()`.
#' @param origenes Filas que se dibujan (por omisión, las tres que muestra el artículo).
fig_origen_empresas <- function(ev, origenes = ORIGENES_GRAFICO, ancho = 680) {
  f <- ev[ev$nivel != "matriz", ]
  f$signo <- ifelse(f$nunca_vendio | f$ingresos < 0.1, "nada", ifelse(f$resultado_operativo > 0, "gana", "pierde"))
  max_v <- max(f$ingresos)
  R_MAX <- 24
  radio <- function(v) 2.5 + (R_MAX - 2.5) * sqrt(pmax(v, 0) / max_v)
  lo <- -1200; hi <- 700
  x <- function(v) (pmin(pmax(v, lo), hi) - lo) / (hi - lo) * ancho

  enc <- encabezado("Las nacionalizadas ganan; las creadas desde cero, en su mayoría, pierden",
                    paste("Cada círculo es una empresa pública, en la fila de su origen. Su posición es lo que ganó o",
                          "perdió con su negocio en su último balance; su tamaño, cuánto vendió."), ancho)
  t <- enc$t
  y <- enc$y
  # Leyenda de colores
  ley <- data.frame(et = c("Ganó", "Perdió", "Nunca vendió"), s = c("gana", "pierde", "nada"))
  lx <- 0
  circ <- list()
  for (i in seq_len(nrow(ley))) {
    circ[[length(circ) + 1]] <- data.frame(cx = lx + 6, cy = y - 6, r = 5.5, s = ley$s[i])
    t <- rbind(t, texto(lx + 16, y - 6, ley$et[i], 9.5, col = SUAVE, vjust = 0.5))
    lx <- lx + 16 + ancho_texto(ley$et[i], 9.5) + 18
  }
  y <- y - 26
  inicio <- y
  # Empresas que nombra el texto, con dónde va su rótulo respecto del círculo
  NOTABLES <- c("EMAPA" = "arriba", "ENDE TRANSMISIÓN S.A." = "arriba", "BoA" = "arriba", "GESTORA" = "arriba",
                "YPFB CHACO S.A." = "arriba", "MI TELEFÉRICO" = "arriba", "YLB" = "izquierda", "EPCORO" = "abajo")
  rotulos <- list()
  for (o in origenes) {
    l <- f[f$origen == o, ]
    l <- l[order(-l$ingresos), ]
    r <- radio(l$ingresos)
    cx <- x(l$resultado_operativo)
    dy <- enjambre(cx, r)
    arriba <- max(r + dy); abajo <- max(r - dy)
    resumen <- paste0(nrow(l), " empresas · ", con_signo(sum(l$resultado_operativo)), " M")
    t <- rbind(t, texto(0, y, o, 12, bold = TRUE), texto(ancho, y, resumen, 10, col = SUAVE, hjust = 1))
    cy0 <- y - 22 - arriba
    circ[[length(circ) + 1]] <- data.frame(cx = cx, cy = cy0 + dy, r = r, s = l$signo)
    for (i in which(l$sigla %in% names(NOTABLES))) {
      donde <- NOTABLES[[l$sigla[i]]]
      cy <- cy0 + dy[i]
      rotulos[[length(rotulos) + 1]] <- switch(donde,
        arriba = texto(cx[i], cy + r[i] + 3, l$nombre[i], 9, bold = TRUE, hjust = 0.5, vjust = 0),
        abajo = texto(cx[i], cy - r[i] - 3, l$nombre[i], 9, bold = TRUE, hjust = 0.5, vjust = 1),
        izquierda = texto(cx[i] - r[i] - 4, cy, l$nombre[i], 9, bold = TRUE, hjust = 1, vjust = 0.5))
    }
    y <- cy0 - abajo - 22
  }
  fin <- y + 6
  # Ejes: guías en −1.000, −500, 0 y 500
  guias <- data.frame(v = c(-1000, -500, 0, 500))
  guias$x <- x(guias$v)
  t <- rbind(t, texto(guias$x, fin - 6, ifelse(guias$v == 0, "0", paste(num(guias$v), "M")), 9.5, col = SUAVE,
                      hjust = 0.5),
             texto(x(0) - 6, fin - 22, "← Perdió", 10, bold = TRUE, col = COLOR_SIGNO[["pierde"]], hjust = 1),
             texto(x(0) + 6, fin - 22, "Ganó →", 10, bold = TRUE, col = COLOR_SIGNO[["gana"]]))
  p <- pie(paste("Resultado operativo: lo que la empresa gana o pierde con su negocio, antes de intereses, impuestos y",
                 "transferencias, con la depreciación de plantas y equipos incluida (en Mi Teleférico es casi toda su pérdida).",
                 "Último balance de cada una (2025; B-Agro, 2024), en millones de bolivianos. Sin las",
                 "cuatro matrices (YPFB, ENDE, COMIBOL y Entel), que consolidan parte de sus filiales. Las históricas",
                 "y las filiales nuevas no se muestran. Los círculos blancos no vendieron nada."),
           paste("Fuente:", FUENTE_OFEP, "; origen de cada empresa, catálogo de Con Chuwis con la norma de",
                 "creación. Cálculos de Con Chuwis.") |> sub(pattern = " ;", replacement = ";"), fin - 44, ancho)
  t <- rbind(t, p$t)
  circ <- do.call(rbind, circ)
  pol <- poligonos(circ$cx, circ$cy, circ$r)
  pol$relleno <- ifelse(circ$s[pol$id] == "nada", "white", COLOR_SIGNO[circ$s[pol$id]])
  pol$borde <- ifelse(circ$s[pol$id] == "nada", "#8a847c", "white")
  pol$alfa <- ifelse(circ$s[pol$id] == "nada", 1, 0.85)
  g <- lienzo(ancho, -p$y) +
    ggplot2::geom_segment(data = guias, ggplot2::aes(x = x, xend = x, y = inicio + 4, yend = fin),
                          colour = ifelse(guias$v == 0, TINTA, GUIA), linewidth = ifelse(guias$v == 0, 0.45, 0.35),
                          linetype = ifelse(guias$v == 0, "solid", "dashed")) +
    ggplot2::geom_polygon(data = pol, ggplot2::aes(x = x, y = y, group = id, fill = I(relleno), colour = I(borde),
                                                   alpha = I(alfa)), linewidth = 0.3) +
    capa_textos(rbind(t, do.call(rbind, rotulos)))
  con_tamano(g, ancho, -p$y)
}

# --- 3. Origen, año por año --------------------------------------------------------------------------------------------

tema_chuwis <- function() {
  ggplot2::theme_minimal(base_size = 11, base_family = FAMILIA) + ggplot2::theme(
    text = ggplot2::element_text(colour = TINTA),
    plot.title = ggplot2::element_text(face = "bold", size = 16, margin = ggplot2::margin(b = 4)),
    plot.subtitle = ggplot2::element_text(colour = SUAVE, size = 10.5, margin = ggplot2::margin(b = 10)),
    plot.caption = ggplot2::element_text(size = 8.5, colour = SUAVE, hjust = 0, margin = ggplot2::margin(t = 12)),
    plot.title.position = "plot", plot.caption.position = "plot", plot.margin = ggplot2::margin(16, 18, 12, 16),
    axis.text = ggplot2::element_text(colour = SUAVE), axis.title = ggplot2::element_blank(),
    panel.grid.minor = ggplot2::element_blank(), panel.grid.major.x = ggplot2::element_blank(),
    panel.grid.major.y = ggplot2::element_line(colour = "#e4ded4", linewidth = 0.35),
    plot.background = ggplot2::element_rect(fill = PAPEL, colour = NA),
    legend.position = "top", legend.justification = "left", legend.title = ggplot2::element_blank())
}

# Envuelve texto para títulos y notas de ggplot (en caracteres)
partir <- function(s, n) paste(strwrap(s, n), collapse = "\n")

#' Resultado operativo de cada origen por año, en millones de bolivianos de 2025.
#' @param serie `serie` de `calcular()`.
fig_origen_anios <- function(serie, origenes = ORIGENES_GRAFICO) {
  d <- serie[serie$origen %in% origenes, ]
  d$origen <- factor(d$origen, levels = origenes)
  fuerte <- c(ORIGENES[["nacionalizadas"]], ORIGENES[["creadas"]])
  d$grosor <- ifelse(d$origen %in% fuerte, 1.3, 0.75)
  ult <- d[d$anio == max(d$anio), ]
  corto <- c("Nacionalizadas (2006-2014)" = "Nacionalizadas", "Reemplazaron a un privado" = "Reemplazaron a\nun privado",
             "Creadas desde cero (2006-2025)" = "Creadas desde\ncero", "Históricas (antes de 2006)" = "Históricas",
             "Filiales nuevas de las corporaciones" = "Filiales nuevas")
  ult$et <- paste0(corto[as.character(ult$origen)], "\n", con_signo(ult$resultado_operativo_real), " M")
  # La etiqueta de la línea de en medio sube un poco, para no cruzar el cero
  ult$y_et <- ult$resultado_operativo_real + ifelse(as.character(ult$origen) == ORIGENES[["reemplazo"]], 350, 0)
  lim <- range(d$resultado_operativo_real)
  lo <- floor(lim[1] / 1000) * 1000; hi <- ceiling(lim[2] / 1000) * 1000
  desde <- min(d$anio); hasta <- max(d$anio)
  ggplot2::ggplot(d, ggplot2::aes(anio, resultado_operativo_real, colour = origen)) +
    ggplot2::geom_hline(yintercept = 0, colour = TINTA, linewidth = 0.45) +
    ggplot2::geom_line(ggplot2::aes(linewidth = I(grosor))) +
    ggplot2::geom_point(size = 1.6) +
    ggplot2::geom_text(data = ult, ggplot2::aes(y = y_et, label = et), hjust = 0, nudge_x = 0.25, size = 9 / ggplot2::.pt,
                       lineheight = 0.95, family = FAMILIA, fontface = "bold", show.legend = FALSE) +
    ggplot2::scale_colour_manual(values = COLOR_ORIGEN, guide = "none") +
    ggplot2::scale_x_continuous(breaks = desde:hasta, expand = ggplot2::expansion(add = c(0.3, 2.6))) +
    ggplot2::scale_y_continuous(breaks = seq(lo, hi, 1000), limits = c(lo, hi), labels = function(v) num(v)) +
    ggplot2::labs(
      title = "Las nacionalizadas no bajan de cero; las creadas desde cero no suben",
      subtitle = partir(paste0("Resultado operativo de cada grupo de empresas públicas, la suma de lo que ganan o ",
                               "pierden con su negocio, de ", desde, " a ", hasta, ", en millones de bolivianos de 2025."),
                        110),
      caption = partir(paste0("Incluye la depreciación de plantas y equipos. Sin las cuatro matrices (YPFB, ENDE, ",
                              "COMIBOL y Entel). Cada año suma a las empresas ",
                              "que existían: las creadas desde cero eran menos en 2015. Ajustado por inflación con el ",
                              "IPC promedio de cada año (INE). Las históricas y las filiales nuevas no se muestran. ",
                              "Fuente: ", FUENTE_OFEP, "; IPC del INE; origen de cada empresa, catálogo de Con Chuwis. ",
                              "Cálculos de Con Chuwis."), 150)) +
    tema_chuwis()
}

# --- 4. Pérdidas y cierres ---------------------------------------------------------------------------------------------

#' Las que más pierden frente a la lista de cierres del 2 de diciembre de 2026.
#'
#' Barras con la pérdida operativa del último balance de cada empresa que perdió al menos Bs 1 millón; en rojo, las
#' que el Gobierno anunció cerrar. La barra más larga va cortada para que se vean las demás. Abajo, las que se cierran
#' sin haber vendido nada.
fig_perdidas_cierres <- function(ev) {
  pierden <- ev[ev$resultado_operativo < 0, ]
  f <- pierden[pierden$resultado_operativo <= -1, ]
  f$perdida <- -f$resultado_operativo
  f <- f[order(-f$perdida), ]
  nunca <- ev[ev$cierre_anunciado & ev$nunca_vendio & ev$resultado_operativo > -1, ]
  nunca <- nunca[order(sin_tildes(nunca$nombre)), ]
  resto <- sum(pierden$resultado_operativo > -1 & !pierden$sigla %in% nunca$sigla)
  corte <- f$perdida[2] * 1.25
  f$largo <- pmin(f$perdida, corte)
  f$y <- -seq_len(nrow(f))
  f$cat <- ifelse(f$cierre_anunciado, "Se cierra", "Sigue")
  f$nombre_et <- ifelse(f$anio_dato < 2025, paste0(f$nombre, " (", f$anio_dato, ")"), f$nombre)
  y_sub <- min(f$y) - 1.1
  nunca$y <- y_sub - seq_len(nrow(nunca)) * 0.75
  cortada <- f[f$perdida > corte, ]
  marcas <- if (nrow(cortada)) data.frame(x = -cortada$largo + corte * 0.06 + c(0, corte * 0.02), y = cortada$y) else NULL
  ggplot2::ggplot() +
    ggplot2::geom_rect(data = f, ggplot2::aes(xmin = -largo, xmax = 0, ymin = y - 0.34, ymax = y + 0.34, fill = cat)) +
    { if (!is.null(marcas)) ggplot2::geom_segment(data = marcas, ggplot2::aes(x = x - corte * 0.008, xend = x + corte * 0.008,
                                                                             y = y - 0.5, yend = y + 0.5),
                                                  colour = PAPEL, linewidth = 1.6) } +
    ggplot2::geom_text(data = f, ggplot2::aes(x = -largo - corte * 0.012, y = y, label = paste("−", num(perdida), " M", sep = "")),
                       hjust = 1, size = 9 / ggplot2::.pt, fontface = "bold", family = FAMILIA, colour = TINTA) +
    ggplot2::geom_vline(xintercept = 0, colour = TINTA, linewidth = 0.45) +
    ggplot2::geom_hline(yintercept = y_sub + 0.45, colour = GUIA, linetype = "dashed", linewidth = 0.35) +
    ggplot2::annotate("text", x = -corte * 0.012, y = y_sub, hjust = 1, size = 10 / ggplot2::.pt, fontface = "bold",
                      family = FAMILIA, colour = TINTA,
                      label = paste0("Las otras ", nrow(nunca), " que se cierran nunca vendieron nada")) +
    ggplot2::geom_point(data = nunca, ggplot2::aes(x = 0, y = y), colour = COLOR_CIERRE[["cierra"]], size = 2.6) +
    ggplot2::scale_fill_manual(values = c("Se cierra" = COLOR_CIERRE[["cierra"]], "Sigue" = COLOR_CIERRE[["sigue"]])) +
    ggplot2::scale_y_continuous(breaks = c(f$y, nunca$y), labels = c(f$nombre_et, nunca$nombre), position = "right",
                                expand = ggplot2::expansion(add = 0.6)) +
    ggplot2::scale_x_continuous(limits = c(-corte * 1.2, 0), expand = ggplot2::expansion(mult = c(0, 0.01)),
                                breaks = NULL) +
    ggplot2::labs(
      title = "Las que más pierden no están en la lista de cierres",
      subtitle = partir(paste("Pérdida operativa de 2025, lo que la empresa pierde con lo que hace antes de intereses",
                              "e impuestos, con la depreciación de plantas y equipos incluida, en millones de",
                              "bolivianos. En rojo, las seis que el Gobierno anunció",
                              "cerrar el 2 de diciembre de 2026."), 115),
      caption = partir(paste0(resto, " empresas más perdieron menos de Bs 1 millón. B-Agro solo tiene balance hasta ",
                              "2024. En Mi Teleférico, casi toda la pérdida es depreciación: lo que cobra cubre su operación. ",
                              if (nrow(cortada)) paste0("La barra de ", cortada$nombre[1], " está cortada (//) ",
                              "para que se vean las demás: a escala sería ", num(f$perdida[1] / f$perdida[2], 1),
                              " veces la de ", f$nombre[2], ". "),
                              "Una pérdida operativa no incluye los intereses de la deuda ni las transferencias del ",
                              "Tesoro. Fuente: ", FUENTE_OFEP, "; anuncio del Gobierno del 2-dic-2026 (ABI). ",
                              "Cálculos de Con Chuwis."), 140)) +
    tema_chuwis() +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(), axis.text.y = ggplot2::element_text(colour = TINTA, size = 10))
}

# --- Guardar -------------------------------------------------------------------------------------------------------------

#' Escribe las cuatro figuras en `dir` como PNG.
#' @return Las rutas de los PNG.
guardar_figuras <- function(res, dir = "salida/figuras", dpi = 200) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  emp <- res$empresas[res$empresas$sigla %in% res$balances$sigla, ]
  figs <- list(
    "rubros-empresas" = fig_rubros(emp),
    "origen-empresas" = fig_origen_empresas(res$evaluacion),
    "origen-anios" = fig_origen_anios(res$serie),
    "perdidas-y-cierres" = fig_perdidas_cierres(res$evaluacion)
  )
  tam <- list("origen-anios" = c(9, 5.6), "perdidas-y-cierres" = c(9, 9.4))
  rutas <- character()
  for (n in names(figs)) {
    wh <- if (!is.null(attr(figs[[n]], "pulgadas"))) attr(figs[[n]], "pulgadas") else tam[[n]]
    ruta <- file.path(dir, paste0(n, ".png"))
    ggplot2::ggsave(ruta, figs[[n]], width = wh[1], height = wh[2], dpi = dpi, device = ragg::agg_png, bg = PAPEL)
    rutas <- c(rutas, ruta)
  }
  rutas
}
