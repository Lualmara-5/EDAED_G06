source("scripts/01_validacion_datos.R", encoding = "UTF-8")
stopifnot(requireNamespace("jsonlite", quietly = TRUE))
audio <- obtener_audio()
metadatos <- setNames(vector("list", nrow(catalogo)), catalogo$spotify_id)
for (i in seq_len(nrow(catalogo))) {
  id <- catalogo$spotify_id[i]
  isrc <- audio[[id]]$isrc %o% ""
  pista <- if (nzchar(isrc)) json(ruta_json("deezer_isrc", isrc)) else NULL
  via <- "ISRC"
  if (is.null(pista$id) || !identical(pista$isrc, isrc)) {
    respuesta <- json(ruta_json("deezer_busqueda", id))
    pista_id <- seleccionar_deezer(respuesta, catalogo$titulo[i], catalogo$artista_principal[i])
    pista <- if (is.na(pista_id)) NULL else json(ruta_json("deezer_track", pista_id))
    via <- "título y artista"
  }
  metadatos[[id]] <- list(pista = pista, via = if (!is.null(pista$id)) via else NA_character_)
}
artistas <- unique(catalogo$artista_principal)
mb <- setNames(lapply(artistas, function(a) {
  clave <- clave_artista(a)
  elegido <- seleccionar_mb(json(ruta_json("musicbrainz", clave)), a)
  if (is.null(elegido)) return(NULL)
  detalle <- json(ruta_json("musicbrainz_detalle", elegido$id))
  detalle %o% elegido
}), artistas)
generos_regionales <- c("vallenato", "cumbia", "salsa", "porro", "champeta", "joropo",
                        "bambuco", "carranga", "currulao", "chirimía", "mapalé", "bullerengue")
etiquetas_mb <- function(a) {
  detalle <- mb[[a]]
  etiquetas <- detalle$genres %o% detalle$tags %o% list()
  if (!length(etiquetas)) return(character())
  nombre <- vapply(etiquetas, function(x) tolower(x$name %o% ""), "")
  votos <- vapply(etiquetas, function(x) as.numeric(x$count %o% 0), 0)
  unique(nombre[order(-votos, nombre, method = "radix")][sort(votos, decreasing = TRUE) > 0])
}
extraer <- function(id, a) {
  af <- audio[[id]]
  item <- metadatos[[id]]
  dz <- item$pista
  primera_fecha <- dz$release_date %o% dz$album$release_date %o% ""
  anio <- if (grepl("^[0-9]{4}", primera_fecha)) as.integer(substr(primera_fecha, 1, 4)) else NA_integer_
  etiquetas <- etiquetas_mb(a)
  # Género con más votos. Las afiliaciones regionales consideran todas las etiquetas.
  data.frame(spotify_id = id, as.list(setNames(vapply(rasgos, function(m) {
    as.numeric(af[[m]] %o% NA)
  }, 0), rasgos)), isrc_recco = af$isrc %o% NA_character_,
    deezer_id = as.character(dz$id %o% NA), isrc_deezer = dz$isrc %o% NA_character_,
    titulo_deezer = dz$title %o% NA_character_, artista_deezer = dz$artist$name %o% NA_character_,
    via_deezer = item$via, anio_lanzamiento = anio, fecha_lanzamiento = primera_fecha,
    popularidad = as.numeric(dz$rank %o% NA), bpm_deezer = as.numeric(dz$bpm %o% NA),
    duracion_seg = as.numeric(dz$duration %o% NA), explicit = as.logical(dz$explicit_lyrics %o% NA),
    genero = etiquetas[1], etiquetas = if (length(etiquetas)) paste(etiquetas, collapse = ";") else NA_character_,
    pais_artista = mb[[a]]$country %o% NA_character_, stringsAsFactors = FALSE)
}
enriquecidas <- do.call(rbind, Map(extraer, catalogo$spotify_id, catalogo$artista_principal))
idiomas <- leer("data/referencia/idiomas.csv")
stopifnot(!anyDuplicated(idiomas$spotify_id), setequal(idiomas$spotify_id, catalogo$spotify_id))
enriquecidas$idioma <- idiomas$idioma[match(enriquecidas$spotify_id, idiomas$spotify_id)]
# Conservamos los ID originales y registramos las discrepancias de título.
titulo_base <- function(titulo) norma(sub(" [(].*$| - .*$| [[][^]]*[]].*$", "", titulo))
nombres_base <- titulo_base(catalogo$titulo)
enriquecidas$etiqueta_discrepante <- !is.na(enriquecidas$titulo_deezer) &
  !mapply(function(a, b) startsWith(a, b) || startsWith(b, a),
          nombres_base, titulo_base(enriquecidas$titulo_deezer), USE.NAMES = FALSE)
invalidos <- list()
for (rasgo in rasgos) {
  x <- enriquecidas[[rasgo]]
  fuera <- which(!is.na(x) & (!is.finite(x) | if (rasgo == "tempo") x <= 0 else
                   if (rasgo == "loudness") FALSE else x < 0 | x > 1))
  if (length(fuera)) invalidos[[rasgo]] <- data.frame(spotify_id = enriquecidas$spotify_id[fuera],
                                                     variable = rasgo, valor = x[fuera])
  enriquecidas[[rasgo]][fuera] <- NA_real_
}
if (!length(invalidos)) invalidos[[1]] <- data.frame(spotify_id = character(), variable = character(), valor = numeric())
guardar(do.call(rbind, invalidos), "resultados/calidad/fuera_de_rango.csv")
enriquecidas$bpm_deezer[which(enriquecidas$bpm_deezer <= 0)] <- NA_real_
enriquecidas$popularidad[which(enriquecidas$popularidad <= 0)] <- NA_real_
# Excluimos del resumen las métricas asociadas a títulos incompatibles.
dudosas <- which(enriquecidas$etiqueta_discrepante)
guardar(cbind(catalogo, enriquecidas[, c("isrc_recco", "titulo_deezer", "artista_deezer", "via_deezer")])[dudosas, ],
        "resultados/calidad/titulos_en_conflicto.csv")
bloqueadas <- c(rasgos, "anio_lanzamiento", "fecha_lanzamiento", "popularidad", "bpm_deezer",
                "duracion_seg", "explicit", "genero", "etiquetas", "pais_artista", "idioma")
enriquecidas[dudosas, bloqueadas] <- NA
guardar(cbind(catalogo, enriquecidas[setdiff(names(enriquecidas), "spotify_id")]), "data/processed/canciones_unicas.csv")
canciones <- cbind(c_input, enriquecidas[match(c_input$spotify_id, enriquecidas$spotify_id),
                                        setdiff(names(enriquecidas), "spotify_id")])
canciones$antiguedad <- as.integer(substr(canciones$fecha_extraccion, 1, 4)) - canciones$anio_lanzamiento
canciones$antiguedad[which(canciones$antiguedad < 0)] <- NA_integer_
guardar(canciones, "data/processed/canciones.csv")
estado_fuente <- function(d) cbind(
  ReccoBeats = complete.cases(d[, rasgos]),
  Deezer = complete.cases(d[, c("anio_lanzamiento", "popularidad", "explicit", "duracion_seg", "bpm_deezer", "isrc_deezer")]),
  Deezer_analisis = complete.cases(d[, c("anio_lanzamiento", "popularidad", "explicit")]),
  MusicBrainz = complete.cases(d[, c("genero", "pais_artista")]),
  MusicBrainz_genero = !is.na(d$genero),
  Idioma = !is.na(d$idioma))
cobertura <- function(d, unidad) {
  e <- estado_fuente(d)
  data.frame(unidad = unidad, fuente = colnames(e), completos = colSums(e),
             total = nrow(d), porcentaje = 100 * colMeans(e), row.names = NULL)
}
guardar(rbind(cobertura(canciones, "apariciones"), cobertura(enriquecidas, "ID único")),
        "resultados/calidad/completitud.csv")
t <- sort(table(canciones$spotify_id), decreasing = TRUE)
guardar(data.frame(spotify_id = names(t), personas = as.integer(t),
                   titulo = catalogo$titulo[match(names(t), catalogo$spotify_id)]),
        "resultados/calidad/repeticiones.csv")
parejas <- combn(names(listas), 2)
solapamiento <- apply(parejas, 2, function(z) {
  a <- listas[[z[1]]]$spotify_id
  b <- listas[[z[2]]]$spotify_id
  length(intersect(a, b)) / length(union(a, b))
})
guardar(data.frame(persona_a = parejas[1, ], persona_b = parejas[2, ], jaccard = solapamiento),
        "resultados/calidad/solapamiento.csv")
primera <- c_input[!duplicated(c_input$codigo_persona), c("codigo_persona", "fecha_extraccion", "origen_lista")]
if (!file.exists("bitacora/recoleccion.csv")) {
  primera$fecha_encuesta <- NA_character_
  primera$encuestador <- NA_character_
  guardar(primera, "bitacora/recoleccion.csv")
}

