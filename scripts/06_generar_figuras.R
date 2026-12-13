# Las funciones también se usan en el póster.
tinta <- "#17303D"
suave <- "#4B6570"
verde <- "#006E67"
ocre <- "#A65021"
fondo <- "#F3F5EF"
recuadro <- "#FFFFFF"
pal_reg <- setNames(c("#00786F", "#315C9A", "#B55625", "#806499", "#52783B"),
                    sort(unique(p$region)))
col_origen <- ifelse(p$origen_lista == "declarada", ocre, verde)
marco <- function(x, y, titulo = "") {
  plot.new()
  text(.5, .5, titulo, col = suave, cex = 1)
}
graf_edad <- function() {
  ok <- complete.cases(p$edad, p$antiguedad_media)
  if (!any(ok)) return(marco(0, 0, "Sin fechas de lanzamiento utilizables"))
  plot(p$edad, p$antiguedad_media, pch = 19, col = col_origen, xlab = "Edad de la persona (años)",
       ylab = "Antigüedad media (años)", cex = 1.18)
  if (sum(ok) > 3 && sd(p$edad[ok]) > 0) lines(lowess(p$edad[ok], p$antiguedad_media[ok]), lwd = 2, col = suave)
}
graf_region <- function() {
  gg <- c("vallenato", "salsa")
  regiones <- sort(unique(p$region), decreasing = TRUE)
  v <- lapply(gg, function(g) {
    z <- region_genero[region_genero$genero == g, ]
    z[match(regiones, z$region), ]
  })
  total <- rbind(v[[1]]$con_dato, v[[2]]$con_dato)
  presentes <- rbind(v[[1]]$presente, v[[2]]$presente)
  if (!any(total > 0)) return(marco(0, 0, "Sin etiquetas regionales utilizables"))
  prop <- ifelse(total > 0, 100 * presentes / total, NA_real_)
  par(mar = c(4, 8, .9, 2))
  centros <- barplot(replace(prop, is.na(prop), 0), horiz = TRUE, beside = TRUE,
           las = 1, border = NA, col = c("#6285A9", "#139080"), names.arg = regiones,
           xlim = c(0, 118), xlab = "% de personas con al menos una pista etiquetada")
  text(ifelse(is.na(prop), 1, prop + 1), centros,
       ifelse(total > 0, paste0(presentes, "/", total), "sin datos"), pos = 4, cex = .74, col = tinta)
  legend("topright", c("Vallenato", "Salsa"), fill = c("#6285A9", "#139080"),
         border = NA, bty = "n", cex = .76, text.col = tinta)
}
graf_estrato <- function() {
  ok <- !is.na(p$popularidad_media)
  if (!any(ok)) return(marco(0, 0, "Sin rank de Deezer utilizable"))
  b <- factor(p$estrato[ok])
  y <- p$popularidad_media[ok] / 1000
  boxplot(y ~ b, col = "#DAECE6", border = tinta, outline = FALSE, xlab = "Estrato de la vivienda",
          ylab = "Rank medio de Deezer (miles)")
  points(jitter(as.integer(b), amount = .13), y, pch = 19, cex = .88, col = col_origen[ok])
}
graf_municipio <- function() {
  b <- p$tamano_origen
  boxplot(p$artistas_raref30 ~ b, col = "#DAECE6", border = tinta, outline = FALSE,
          xlab = "Población total del municipio de origen, DANE 2026",
          ylab = "Artistas esperados en 30 canciones")
  points(jitter(as.integer(b), amount = .13), p$artistas_raref30, pch = 19, cex = .88, col = col_origen)
}
graf_pca <- function() {
  if (is.null(pca)) return(marco(0, 0, "Sin casos completos para PCA"))
  pct <- 100 * pca$sdev^2 / sum(pca$sdev^2)
  plot(pca_pts$PC1, pca_pts$PC2, pch = ifelse(pca_pts$origen_lista == "spotify", 19, 17),
       col = pal_reg[pca_pts$region], cex = 1.25,
       xlab = sprintf("CP1 (%.1f%%)", pct[1]), ylab = sprintf("CP2 (%.1f%%)", pct[2]))
  abline(h = 0, v = 0, lty = 3, col = "#9DB1B0")
  legend("topright", legend = names(pal_reg), col = pal_reg, pch = 19, ncol = 2, cex = .75, bty = "n", text.col = tinta)
}
nombres_audio <- c(acousticness = "Acústica", danceability = "Bailabilidad", energy = "Energía",
                   instrumentalness = "Instrumentalidad", liveness = "En vivo", loudness = "Sonoridad",
                   speechiness = "Habla", tempo = "Tempo", valence = "Valencia")
graf_icc <- function() {
  filas <- icc[is.finite(icc$icc_sin_truncar), ]
  if (!nrow(filas)) return(marco(0, 0, "Datos insuficientes para estimar el ICC"))
  filas <- filas[order(filas$icc_sin_truncar), ]
  x <- filas$icc_sin_truncar
  y <- seq_along(x)
  limites <- range(c(x, 0))
  margen <- max(diff(limites) * .1, .001)
  marcas <- pretty(limites, n = 4)
  par(mar = c(4.4, 8, .9, 1), xaxs = "i")
  plot(x, y, type = "n", xlim = range(marcas) + c(-margen, margen), ylim = c(.5, length(y) + .5),
       xlab = "Correlación intraclase (ICC) antes de limitarla a cero", ylab = "", yaxt = "n", xaxt = "n")
  axis(1, at = marcas, labels = formatC(marcas, digits = 3, format = "f", decimal.mark = ","))
  axis(2, at = y, labels = nombres_audio[filas$rasgo], las = 1, cex.axis = .94)
  abline(v = 0, lty = 2, lwd = 1.5, col = suave)
  segments(0, y, x, y, col = "#B2C5BD", lwd = 3)
  points(x, y, col = verde, pch = 19, cex = 1.15)
}
par_estilo <- function() {
  par(col.axis = suave, col.lab = tinta, fg = "#A6B7B6", cex.axis = .9, cex.lab = .94,
      bty = "l", las = 1, xaxs = "r", yaxs = "r", mgp = c(2.85, .72, 0), tcl = -.22,
      mar = c(4.75, 5.15, .95, 1.05))
}
figuras <- list(graf_edad, graf_region, graf_estrato, graf_municipio, graf_pca, graf_icc)
dir.create("figuras", recursive = TRUE, showWarnings = FALSE)
for (i in seq_along(figuras)) {
  cairo_pdf(sprintf("figuras/figura_%02d.pdf", i), width = 10, height = 5.3, pointsize = 15)
  par_estilo()
  set.seed(61006)
  figuras[[i]]()
  dev.off()
}
cairo_pdf("figuras/audio_univariado.pdf", width = 11, height = 8.5, pointsize = 12)
par(mfrow = c(3, 2), mar = c(3.5, 4, 2.6, 1))
for (m in rasgos) {
  d <- canciones[[m]]
  d <- d[is.finite(d)]
  if (length(d)) {
    hist(d, breaks = "Sturges", col = "#D8EAE2", border = "white", main = nombres_audio[m],
         xlab = m, ylab = "Apariciones")
    boxplot(d, horizontal = TRUE, col = "#D8EAE2", main = nombres_audio[m], xlab = m)
  } else {
    marco(0, 0, paste(m, "sin datos"))
    marco(0, 0, paste(m, "sin datos"))
  }
}
dev.off()
cairo_pdf("figuras/socioeconomico.pdf", width = 10, height = 7.5, pointsize = 12)
for (v in orden) {
  if (v == "edad") {
    par(mar = c(4, 4, 4, 2))
    hist(p$edad, col = "#D8EAE2", border = "white", main = "Edad", xlab = "Años")
  } else {
    f <- frecuencias[frecuencias$variable == v, ]
    par(mar = c(4, max(8, min(24, max(nchar(f$nivel)) * .46)), 4, 2))
    barplot(rev(f$n), names.arg = rev(f$nivel), horiz = TRUE, las = 1, col = verde, border = NA,
            xlab = "Personas", main = gsub("_", " ", v), cex.names = .85)
  }
}
dev.off()
cairo_pdf("figuras/variabilidad_y_origen.pdf", width = 11, height = 8.5, pointsize = 11)
par(mfrow = c(3, 3), mar = c(3, 4, 2.6, 1))
for (v in rasgos) {
  x <- p[[paste0(v, "_de")]]
  if (any(is.finite(x))) boxplot(x, horizontal = TRUE, col = "#D8EAE2", main = nombres_audio[v],
                               xlab = "DE dentro de cada lista") else marco(0, 0, v)
}
for (v in rasgos) {
  z <- comparacion30_50[comparacion30_50$rasgo == v, ]
  if (any(complete.cases(z$media_30, z$media_50))) {
    plot(z$media_30, z$media_50, main = nombres_audio[v], xlab = "Media de 30 posiciones del CSV",
         ylab = "Media 50 canciones", pch = 19, col = verde)
    abline(0, 1, lty = 2)
  } else marco(0, 0, v)
}
for (v in rasgos) {
  y <- p[[paste0(v, "_media")]]
  if (any(is.finite(y))) {
    stripchart(y ~ p$origen_lista, main = nombres_audio[v], xlab = "Media de la lista",
               method = "jitter", pch = 19, col = c(ocre, verde))
  } else marco(0, 0, v)
}
dev.off()
cairo_pdf("figuras/bivariado_adicional.pdf", width = 10, height = 6.5, pointsize = 13)
par(mfrow = c(1, 2), mar = c(4, 4, 3, 1))
if (any(is.finite(p$antiguedad_media))) {
  boxplot(p$antiguedad_media ~ p$grupo_edad, col = "#D8EAE2", xlab = "Grupo de edad",
          ylab = "Antigüedad media (años)")
  plot(p$edad, p$prop_recientes, pch = 19, col = col_origen, xlab = "Edad",
       ylab = "Proporción lanzada hace 0–5 años")
}
par(mfrow = c(1, 1), mar = c(5, 5, 2, 1))
if (any(is.finite(p$shannon_raref30))) {
  boxplot(p$shannon_raref30 ~ p$region, col = "#D8EAE2", xlab = "Región donde creció",
          ylab = "Shannon rarefactado a 30 canciones")
}
dev.off()



