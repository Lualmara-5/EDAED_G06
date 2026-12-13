library(grid)
archivo_contexto <- "bitacora/contexto.csv"
contexto <- if (file.exists(archivo_contexto)) leer(archivo_contexto) else
  data.frame(campo = character(), valor = character())
campo <- function(k, defecto) {
  v <- contexto$valor[match(k, contexto$campo)]
  if (length(v) && !is.na(v) && nzchar(v)) v else defecto
}
pct <- function(x) ifelse(is.finite(x), paste0(formatC(x, digits = 1, format = "f", decimal.mark = ","), "%"), "s/d")
num <- function(x, n = 2) ifelse(is.finite(x), formatC(x, digits = n, format = "f", decimal.mark = ","), "s/d")
res_rho <- function(z) paste0("ρ = ", num(z$rho), ", n = ", z$n)
cob <- leer("resultados/calidad/completitud.csv")
cob <- cob[cob$unidad == "apariciones", ]
cob_f <- function(f) pct(cob$porcentaje[match(f, cob$fuente)])
repes <- leer("resultados/calidad/repeticiones.csv")
sol <- leer("resultados/calidad/solapamiento.csv")
cv <- region_genero[region_genero$genero == "vallenato", ]
car <- cv[cv$region == "Caribe", ]
if (nrow(car)) {
  nota_reg <- sprintf("En el Caribe, %d de %d listas con datos tienen vallenato. Las etiquetas describen al artista principal.",
                      car$presente, car$con_dato)
} else nota_reg <- "La muestra carece de listas de la región Caribe."
cargas <- function(i) {
  x <- pca$rotation[, i]
  orden <- head(order(abs(x), decreasing = TRUE), 3)
  paste(sprintf("%s %s", tolower(unname(nombres_audio[rasgos[orden]])), num(x[orden])), collapse = ", ")
}
pct_pca <- if (is.null(pca)) NA_real_ else 100 * sum(pca$sdev[1:2]^2) / sum(pca$sdev^2)
de_dentro <- sum(icc$de_intra > icc$de_inter, na.rm = TRUE)
n_cero <- sum(icc$icc == 0, na.rm = TRUE)
nota_icc <- if (n_cero == length(rasgos)) {
  "Los nueve ICC dieron valores negativos cercanos a cero. Al usar cero como límite inferior, la fiabilidad estimada fue 0 con 30 y con 50 canciones."
} else {
  paste0("La dispersión dentro de las listas predominó en ", de_dentro, " de ", length(rasgos),
         " rasgos. La tabla de variabilidad presenta la fiabilidad estimada con 30 y 50 canciones.")
}
titulo <- if (all(is.finite(c(q1$rho, q3$rho))) && max(abs(c(q1$rho, q3$rho))) < .2) {
  "Edad y estrato muestran asociaciones débiles"
} else "¿Qué diferencias encontramos entre nuestras listas?"
notas <- c(
  paste0(res_rho(q1), ". La asociación en la muestra es débil. Cada punto resume una lista."),
  nota_reg,
  paste0(res_rho(q3), ". El orden de las medianas cambia entre estratos. Cada punto resume una lista."),
  paste0(res_rho(q4), " con población continua. Con las primeras 30 posiciones del CSV obtuvimos ρ = ",
         num(correlaciones$rho[correlaciones$pregunta == "Población y artistas en primeras 30"][1]), "."),
  if (is.null(pca)) "Casos completos insuficientes para interpretar los componentes." else
    paste0("CP1 y CP2 reúnen ", pct(pct_pca), " de la variación. Colores por región. El triángulo representa la lista declarada."),
  nota_icc
)
encabezados <- c("Edad y antigüedad de las canciones", "Vallenato y salsa por región",
                 "Rank medio de Deezer según estrato", "Diversidad de artistas y tamaño municipal",
                 "Las listas en dos componentes de audio", "Los rasgos de audio distinguen poco las listas")
W <- 120 / 2.54
H <- 90 / 2.54
output <- "informe/EDAED_G06_poster.pdf"
dir.create(dirname(output), showWarnings = FALSE, recursive = TRUE)
cairo_pdf(output, width = W, height = H, pointsize = 22, family = "sans", bg = fondo)
par(mar = rep(0, 4), yaxs = "i", xaxs = "i")
plot.new()
caja <- function(x, y, w, h, fill) {
  grid.rect(unit(x, "inches"), unit(H - y, "inches"), unit(w, "inches"), unit(h, "inches"),
            just = c("left", "top"), gp = gpar(fill = fill, col = NA))
}
parrafo <- function(txt, x, y, w, tam, color = tinta, fuerte = FALSE, inter = 1.25) {
  gp <- gpar(fontsize = tam, col = color, fontface = if (fuerte) "bold" else "plain", fontfamily = "sans")
  lineas <- character()
  for (bloque in strsplit(txt, "\n", fixed = TRUE)[[1]]) {
    linea <- ""
    for (pal in strsplit(bloque, " ", fixed = TRUE)[[1]]) {
      candidata <- trimws(paste(linea, pal))
      ancho <- convertWidth(grobWidth(textGrob(candidata, gp = gp)), "inches", valueOnly = TRUE)
      if (ancho > w && nzchar(linea)) {
        lineas <- c(lineas, linea)
        linea <- pal
      } else linea <- candidata
    }
    lineas <- c(lineas, linea)
  }
  for (i in seq_along(lineas)) {
    grid.text(lineas[i], unit(x, "inches"), unit(H - y - (i - 1) * tam * inter / 72, "inches"),
              just = c("left", "top"), gp = gp)
  }
}
m <- .88
ancho <- W - 2 * m
sep <- .42
col <- (ancho - 2 * sep) / 3
xs <- m + (0:2) * (col + sep)
caja(0, 0, W, 5.7, "#13313A")
caja(m, .63, 1.34, .09, "#6DDBB0")
parrafo("G06  /  ANÁLISIS EXPLORATORIO DE DATOS", m, .91, ancho, 23, "#9BE5C9", TRUE)
parrafo(titulo, m, 1.49, ancho, 77, "#FFFFFF", TRUE)
parrafo("Antigüedad, géneros, popularidad y diversidad en 30 preferencias musicales", m, 3.11,
        ancho, 35, "#D5E7E5")
parrafo("Ángel Efraín Pimienta Durán · Harrison Andrés Fernández Bolaño · Luis Alejandro Martínez Ramírez",
        m, 4.15, 32, 24, "#FFFFFF")
semestre <- campo("semestre", "")
pie_curso <- c("Universidad Nacional de Colombia", "EDAED", if (nzchar(semestre)) semestre)
parrafo(paste(pie_curso, collapse = " · "), m, 4.75, 32, 21, "#D5E7E5")
repo <- campo("repositorio", "")
if (nzchar(repo)) parrafo(paste("Repositorio", repo), W - 12.8, 4.58, 11.9, 21, "#D5E7E5")
caja(m, 6.08, ancho, 4.2, "#E0ECE5")
metodos <- c(
  paste0("¿Cómo se relacionan las preferencias musicales con el contexto de las personas? ",
         "Edad y antigüedad · región y géneros · estrato y rank · población municipal y artistas."),
  paste0("Cuestionario + ", nrow(p), " listas → ", nrow(canciones), " apariciones / ", nrow(repes),
         " IDs → ReccoBeats (audio), Deezer (rank, fecha y explícitas), MusicBrainz (géneros de artista), ",
         "idioma codificado y población DANE 2026 → una fila por persona."),
  paste0(campo("reclutamiento", "Trabajamos con una muestra por conveniencia."),
         " Reunimos ", sum(p$origen_lista == "spotify"), " listas de «Canciones que te gustan» y ",
         sum(p$origen_lista == "declarada"), " declarada. Estandarizamos la diversidad a 30 canciones."))
rotulos <- c("Preguntas", "Datos y flujo de trabajo", "Muestra y unidad de análisis")
for (j in 1:3) {
  parrafo(rotulos[j], xs[j] + .34, 6.43, col - .68, 31, verde, TRUE)
  parrafo(metodos[j], xs[j] + .34, 7.26, col - .68, 24)
}
for (i in seq_along(figuras)) {
  x <- xs[(i - 1) %% 3 + 1]
  y <- c(10.72, 19.24)[(i - 1) %/% 3 + 1]
  caja(x, y, col, 8.09, recuadro)
  parrafo(encabezados[i], x + .32, y + .23, col - .64, 29, tinta, TRUE)
  parrafo(notas[i], x + .32, y + 6.76, col - .64, 22, suave)
}
declarada <- p[p$origen_lista == "declarada", ]
or_sp <- p[p$origen_lista == "spotify", ]
caso_default <- if (nrow(declarada) == 1) {
  antecedente <- if (isTRUE(norma(declarada$cuenta_spotify) == "no uso"))
    " reportó que no usa Spotify y aportó la única lista declarada." else
    " aportó la única lista declarada."
  paste0(declarada$codigo_persona, antecedente, " Su lista tiene ",
         num(declarada$artistas_raref30, 0), " artistas en 30 canciones. La mediana en Spotify es ",
         num(median(or_sp$artistas_raref30), 1), ".")
} else "El contraste por origen se describe sin inferencia."
ctx <- campo("caso", caso_default)
pct_lab <- paste0("ReccoBeats ", cob_f("ReccoBeats"), " · Deezer ",
                  cob_f("Deezer_analisis"), " (rank, fecha y explícitas) · géneros ",
                  cob_f("MusicBrainz_genero"), " · idioma ", cob_f("Idioma"), ".")
den <- median(sol$jaccard)
filas_footer <- c(
  paste0(pct_lab, " “", repes$titulo[1], "” aparece en ", repes$personas[1],
         " listas. El solapamiento mediano de Jaccard fue ", pct(100 * den), "."),
  paste0(if (!is.null(pca)) paste0("CP1: ", cargas(1), ". CP2: ", cargas(2), ". ") else "",
         if (!is.null(pca)) paste0("Asociación CP2–edad: ρ = ",
           num(cor(pca_pts$edad, pca_pts$PC2, method = "spearman")), ". ") else "",
         ctx),
  paste0("Nuestra muestra es pequeña y está concentrada en redes cercanas. El orden de las pistas de Spotify en el CSV es aleatorio. ",
         "La edad y la ocupación pueden estar relacionadas. Las etiquetas tienen cobertura desigual y el rank depende del catálogo. ",
         "¿Aparecen los mismos patrones al reclutar más listas declaradas y equilibrar edades y regiones?")
)
rotulos_footer <- c("Cobertura y repetición", "Perfiles y comparación por origen", "Alcance y pregunta abierta")
caja(m, 27.77, ancho, 6.06, "#E0ECE5")
for (j in 1:3) {
  parrafo(rotulos_footer[j], xs[j] + .34, 28.09, col - .68, 27, verde, TRUE)
  parrafo(filas_footer[j], xs[j] + .34, 28.81, col - .68, 23)
}
parrafo(paste0("FUENTES  ReccoBeats · Deezer · MusicBrainz · DANE, proyección municipal 2026  |  ",
               "Puntos ocres: lista declarada en los gráficos de edad, estrato y diversidad."),
        m + .34, 33.03, ancho - .68, 19, suave)
# Dibujar al final los paneles base evita que su recorte afecte al texto de grid.
for (i in seq_along(figuras)) {
  x <- xs[(i - 1) %% 3 + 1]
  y <- c(10.72, 19.24)[(i - 1) %/% 3 + 1]
  par(fig = c((x + .24) / W, (x + col - .24) / W,
              (H - y - 6.63) / H, (H - y - 1.01) / H),
      new = TRUE, cex = 1.02)
  par_estilo()
  set.seed(61006)
  figuras[[i]]()
}
dev.off()


