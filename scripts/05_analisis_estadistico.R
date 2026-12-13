source("scripts/01_validacion_datos.R", encoding = "UTF-8")
canciones <- leer("data/processed/canciones.csv")
poblacion <- leer("data/referencia/poblacion_dane_2026.csv")
nombres <- c("codigo_persona", "edad", "sexo", "estrato", "educacion", "educacion_padres",
             "ocupacion", "ingreso", "municipio_residencia", "zona", "cuenta_spotify",
             "horas_musica", "municipio_origen", "region", "colegio", "institucion")
stopifnot(ncol(p_input) == length(nombres))
names(p_input) <- nombres
personas <- p_input
personas$poblacion_origen <- poblacion$poblacion[match(norma(personas$municipio_origen),
                                                       norma(poblacion$municipio))]
stopifnot(all(is.finite(personas$poblacion_origen)))
personas$tamano_origen <- cut(personas$poblacion_origen, c(0, 100000, 500000, Inf),
                             right = FALSE, labels = c("<100 mil", "100–499 mil", "≥500 mil"),
                             ordered_result = TRUE)
personas$grupo_edad <- cut(personas$edad, c(0, 25, 40, Inf), right = FALSE,
                           labels = c("18–24", "25–39", "40 o más"), ordered_result = TRUE)
personas$ingreso[grepl("prefiere|responde|no informa", personas$ingreso, ignore.case = TRUE)] <- NA
for (variable in c("educacion", "educacion_padres", "ingreso", "horas_musica", "estrato")) {
  orden <- switch(variable,
    educacion = , educacion_padres = c("Ninguno", "Primaria", "Bachillerato", "Técnico", "Tecnológico", "Universitario", "Posgrado"),
    ingreso = c("Menos de 1 SMMLV", "1–2 SMMLV", "2–4 SMMLV", "4–6 SMMLV", "Más de 6 SMMLV"),
    horas_musica = c("Menos de 1", "1–3", "Más de 3"), estrato = as.character(1:6))
  niveles <- unique(c(orden[orden %in% personas[[variable]]], na.omit(personas[[variable]])))
  personas[[variable]] <- factor(personas[[variable]], levels = niveles, ordered = TRUE)
}
prom <- function(x) if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
resumen <- function(x) {
  x <- x[is.finite(x)]
  if (!length(x)) return(c(n = 0, media = NA, mediana = NA, de = NA, iqr = NA))
  c(n = length(x), media = mean(x), mediana = median(x), de = sd(x), iqr = IQR(x))
}
asimetria <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) < 3 || sd(x) == 0) return(NA_real_)
  m <- x - mean(x)
  mean(m^3) / mean(m^2)^1.5
}
shannon <- function(g) {
  if (sum(!is.na(g)) < 2) return(NA_real_)
  f <- prop.table(table(g))
  -sum(f * log(f))
}
artistas_lista <- function(x) strsplit(x, ";", fixed = TRUE)
artistas_norm <- function(x) lapply(artistas_lista(x), function(a) unique(norma(a)[nzchar(norma(a))]))
por_persona <- split(canciones, canciones$codigo_persona)
set.seed(61006)
idiomas <- sort(unique(na.omit(leer("data/referencia/idiomas.csv")$idioma)))
regionales <- c("vallenato", "cumbia", "salsa", "porro", "champeta", "joropo",
                "bambuco", "carranga", "currulao", "chirimía", "mapalé", "bullerengue")
indicadores <- function(d) {
  d <- d[order(d$posicion), ]
  n <- nrow(d)
  id <- d$codigo_persona[1]
  arts <- artistas_norm(d$artista)
  apariciones <- table(unlist(arts))
  # E[N] = suma de probabilidades de inclusión de cada crédito en una extracción de 30.
  esperados <- sum(1 - exp(lchoose(n - as.numeric(apariciones), 30) - lchoose(n, 30)))
  i30 <- seq_len(30)
  muestras <- if (n == 30) list(i30) else replicate(1500, sample.int(n, 30), simplify = FALSE)
  h <- vapply(muestras, function(i) shannon(d$genero[i]), 0)
  etiquetas <- strsplit(d$etiquetas, ";", fixed = TRUE)
  gr <- vapply(regionales, function(g) prom(vapply(etiquetas, function(ts) {
    if (all(is.na(ts))) NA else g %in% ts
  }, FALSE)), 0)
  prop_idiomas <- vapply(idiomas, function(i) prom(d$idioma == i), 0)
  estad <- unlist(lapply(c(rasgos, "popularidad", "antiguedad"), function(m) {
    s <- resumen(d[[m]])
    setNames(s, paste(m, names(s), sep = "_"))
  }))
  dato <- c(list(codigo_persona = id, origen_lista = d$origen_lista[1],
                 fecha_extraccion = d$fecha_extraccion[1], n_canciones = n,
                 artistas_distintos_lista = length(apariciones),
                 artistas_primeras30 = length(unique(unlist(arts[i30]))), artistas_raref30 = esperados,
                 shannon_raref30 = prom(h), generos_n = sum(!is.na(d$genero)),
                 generos_esperados30 = 30 * mean(!is.na(d$genero)),
                 idioma_n = sum(!is.na(d$idioma)), prop_explicitas = prom(d$explicit),
                 explicitas_n = sum(!is.na(d$explicit)), prop_recientes = prom(d$antiguedad <= 5),
                 prop_antiguas = prom(d$antiguedad >= 20)),
            as.list(estad), as.list(setNames(prop_idiomas, paste0("prop_idioma_", norma(idiomas)))),
            as.list(setNames(gr, paste0("prop_genero_", norma(regionales)))))
  as.data.frame(dato)
}
res <- do.call(rbind, lapply(por_persona, indicadores))
personas <- cbind(personas, res[match(personas$codigo_persona, res$codigo_persona), -1])
stopifnot(nrow(personas) == 30)
guardar(personas, "data/processed/personas.csv")
orden <- c("edad", "estrato", "sexo", "educacion", "educacion_padres", "ocupacion", "ingreso",
           "municipio_residencia", "zona", "cuenta_spotify", "horas_musica", "municipio_origen",
           "region", "colegio", "institucion", "origen_lista", "tamano_origen")
frecuencias <- do.call(rbind, lapply(orden, function(v) {
  x <- table(personas[[v]], useNA = "ifany")
  niveles <- names(x)
  niveles[is.na(niveles)] <- "Sin dato"
  data.frame(variable = v, nivel = niveles, n = as.integer(x), porcentaje = 100 * as.integer(x) / nrow(personas))
}))
guardar(frecuencias, "resultados/univariado/frecuencias.csv")
variables <- c(rasgos, "popularidad", "antiguedad")
describir <- function(x, v) {
  ok <- x[is.finite(x)]
  data.frame(variable = v, as.list(resumen(x)),
             minimo = if (length(ok)) min(ok) else NA,
             maximo = if (length(ok)) max(ok) else NA, asimetria = asimetria(x))
}
guardar(do.call(rbind, lapply(variables, function(v) describir(canciones[[v]], v))),
        "resultados/univariado/canciones.csv")
guardar(do.call(rbind, lapply(c("edad", "artistas_raref30", "shannon_raref30", paste0(variables, "_media")),
                            function(v) describir(personas[[v]], v))),
        "resultados/univariado/personas.csv")
atipicos <- do.call(rbind, lapply(variables, function(v) {
  x <- canciones[[v]]
  limites <- quantile(x, c(.25, .75), na.rm = TRUE) + c(-1.5, 1.5) * IQR(x, na.rm = TRUE)
  o <- which(x < limites[1] | x > limites[2])
  data.frame(canciones[o, c("codigo_persona", "spotify_id", "posicion")], variable = rep(v, length(o)), valor = x[o])
}))
guardar(atipicos, "resultados/calidad/atipicos_conservados.csv")
icc_rasgo <- function(v) {
  grupos <- lapply(por_persona, function(d) na.omit(d[[v]]))
  grupos <- grupos[lengths(grupos) > 0]
  ni <- lengths(grupos)
  k <- length(ni)
  N <- sum(ni)
  medias <- vapply(grupos, mean, 0)
  dentro <- entre <- icc_libre <- icc <- NA_real_
  if (k > 1 && N > k) {
    msd <- sum(vapply(grupos, function(x) sum((x - mean(x))^2), 0)) / (N - k)
    mse <- sum(ni * (medias - weighted.mean(medias, ni))^2) / (k - 1)
    n_eff <- (N - sum(ni^2) / N) / (k - 1)
    var_entre <- (mse - msd) / n_eff
    dentro <- sqrt(msd)
    entre <- sqrt(max(0, var_entre))
    if (msd + max(0, var_entre) > 0) {
      icc_libre <- var_entre / (var_entre + msd)
      icc <- max(0, icc_libre)
    }
  }
  sb <- function(n) n * icc / (1 + (n - 1) * icc)
  data.frame(rasgo = v, personas = k, canciones_validas = N, de_intra = dentro, de_inter = entre,
             icc_sin_truncar = icc_libre, icc = icc, fiabilidad30 = sb(30), fiabilidad50 = sb(50))
}
icc <- do.call(rbind, lapply(rasgos, icc_rasgo))
guardar(icc, "resultados/variabilidad/icc.csv")
completas50 <- por_persona[vapply(por_persona, function(d) {
  nrow(d) == 50 && identical(d$origen_lista[1], "spotify")
}, FALSE)]
comparacion30_50 <- do.call(rbind, lapply(completas50, function(d) {
  d <- d[order(d$posicion), ]
  m30 <- vapply(d[1:30, rasgos], prom, 0)
  m50 <- vapply(d[1:50, rasgos], prom, 0)
  data.frame(codigo_persona = d$codigo_persona[1], rasgo = rasgos, media_30 = m30,
             media_50 = m50, diferencia_50_menos_30 = m50 - m30,
             n_validas_30 = colSums(!is.na(d[1:30, rasgos])), n_validas_50 = colSums(!is.na(d[1:50, rasgos])))
}))
guardar(comparacion30_50, "resultados/variabilidad/primeras30_vs_50.csv")
spearman <- function(x, y, pregunta, subconjunto = "todos") {
  ok <- complete.cases(x, y)
  r <- if (sum(ok) >= 3 && length(unique(x[ok])) > 1 && length(unique(y[ok])) > 1)
    cor(x[ok], y[ok], method = "spearman") else NA_real_
  data.frame(pregunta, subconjunto, n = sum(ok), rho = r)
}
p <- personas
q1 <- spearman(p$edad, p$antiguedad_media, "Edad y antigüedad media")
q3 <- spearman(as.integer(p$estrato), p$popularidad_media, "Estrato y rank medio")
q4 <- spearman(log10(p$poblacion_origen), p$artistas_raref30, "Población y artistas rarefactados")
correlaciones <- rbind(q1, spearman(p$edad, p$prop_recientes, "Edad y proporción reciente"), q3, q4,
    spearman(as.integer(p$tamano_origen), p$artistas_raref30, "Categoría municipal y artistas"),
    spearman(log10(p$poblacion_origen), p$artistas_primeras30, "Población y artistas en primeras 30"))
for (origen in unique(p$origen_lista)) {
  i <- p$origen_lista == origen
  correlaciones <- rbind(correlaciones, spearman(p$edad[i], p$antiguedad_media[i], q1$pregunta, origen),
    spearman(as.integer(p$estrato[i]), p$popularidad_media[i], q3$pregunta, origen),
    spearman(log10(p$poblacion_origen[i]), p$artistas_raref30[i], q4$pregunta, origen))
}
guardar(correlaciones, "resultados/bivariado/spearman.csv")
grupos_summary <- function(grupo, medida, v) {
  z <- split(medida, grupo)
  do.call(rbind, lapply(names(z), function(g) data.frame(variable = v, grupo = g, as.list(resumen(z[[g]])))))
}
guardar(rbind(grupos_summary(p$grupo_edad, p$antiguedad_media, "antiguedad_media"),
              grupos_summary(p$estrato, p$popularidad_media, "popularidad_media"),
              grupos_summary(p$tamano_origen, p$artistas_raref30, "artistas_raref30"),
              grupos_summary(p$region, p$shannon_raref30, "shannon_raref30")),
        "resultados/bivariado/resumen_grupos.csv")
region_genero <- do.call(rbind, lapply(regionales, function(g) {
  v <- p[[paste0("prop_genero_", norma(g))]]
  grupos <- split(v, p$region)
  do.call(rbind, lapply(names(grupos), function(r) {
    z <- grupos[[r]]
    data.frame(region = r, genero = g, personas = length(z), con_dato = sum(!is.na(z)),
               presente = sum(z > 0, na.rm = TRUE), ausente = sum(z == 0, na.rm = TRUE),
               sin_dato = sum(is.na(z)), proporcion_media = prom(z))
  }))
}))
guardar(region_genero, "resultados/bivariado/contingencia_region_genero.csv")
origen <- do.call(rbind, lapply(c("edad", "n_canciones", "artistas_raref30", "shannon_raref30",
  "antiguedad_media", "popularidad_media", "prop_explicitas", paste0(rasgos, "_media")),
  function(v) grupos_summary(p$origen_lista, p[[v]], v)))
guardar(origen, "resultados/bivariado/origen_lista.csv")
cols <- paste0(rasgos, "_media")
m <- p[, cols]
pca_filas <- complete.cases(m)
pca <- NULL
pca_pts <- data.frame()
if (sum(pca_filas) >= 3 && all(vapply(m[pca_filas, ], sd, 0) > 0)) {
  pca <- prcomp(m[pca_filas, ], center = TRUE, scale. = TRUE)
  pca_pts <- cbind(p[pca_filas, c("codigo_persona", "edad", "estrato", "region", "origen_lista")], pca$x)
  guardar(pca_pts, "resultados/pca/puntuaciones.csv")
  guardar(data.frame(rasgo = rasgos, pca$rotation), "resultados/pca/cargas.csv")
  guardar(data.frame(componente = names(pca$sdev) %o% paste0("PC", seq_along(pca$sdev)),
                     porcentaje = 100 * pca$sdev^2 / sum(pca$sdev^2)), "resultados/pca/varianza.csv")
  guardar(do.call(rbind, lapply(c("PC1", "PC2"), function(pc) rbind(
    spearman(pca_pts$edad, pca_pts[[pc]], paste(pc, "y edad")),
    spearman(as.integer(pca_pts$estrato), pca_pts[[pc]], paste(pc, "y estrato"))))),
    "resultados/pca/contexto_social.csv")
}
