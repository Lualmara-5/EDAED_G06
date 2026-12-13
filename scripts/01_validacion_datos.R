if (dir.exists("../.r-library")) .libPaths(c(normalizePath("../.r-library"), .libPaths()))
leer <- function(ruta) read.csv(ruta, fileEncoding = "UTF-8-BOM", check.names = FALSE,
                                na.strings = c("", "NA"), stringsAsFactors = FALSE)
guardar <- function(x, ruta) {
  dir.create(dirname(ruta), recursive = TRUE, showWarnings = FALSE)
  write.csv(x, ruta, row.names = FALSE, na = "", fileEncoding = "UTF-8")
}
`%o%` <- function(x, y) if (is.null(x) || !length(x)) y else x
norma <- function(x) {
  x <- chartr("áéíóúüñàèìòùâêîôûç", "aeiouunaeiouaeiouc", tolower(enc2utf8(x)))
  trimws(gsub("[^[:alnum:]]+", " ", x))
}
primero <- function(x) trimws(sub(";.*$", "", x))
rasgos <- c("acousticness", "danceability", "energy", "instrumentalness",
            "liveness", "loudness", "speechiness", "tempo", "valence")
c_input <- leer("data/input/canciones.csv")
p_input <- leer("data/input/personas.csv")
stopifnot(nrow(p_input) == 30L, !anyDuplicated(p_input$codigo_persona),
          setequal(c_input$codigo_persona, p_input$codigo_persona),
          nrow(c_input) >= 900L, nrow(c_input) <= 1500L,
          all(grepl("^[A-Za-z0-9]{22}$", c_input$spotify_id)),
          all(!is.na(as.Date(c_input$fecha_extraccion))))
listas <- split(c_input, c_input$codigo_persona)
for (lista in listas) {
  stopifnot(length(unique(lista$origen_lista)) == 1L,
            length(unique(lista$fecha_extraccion)) == 1L,
            identical(sort(lista$posicion), seq_len(nrow(lista))),
            !anyDuplicated(lista$spotify_id),
            if (lista$origen_lista[1] == "declarada") nrow(lista) == 30L else
              lista$origen_lista[1] == "spotify" && nrow(lista) %in% 30:50)
}
catalogo <- c_input[!duplicated(c_input$spotify_id), c("spotify_id", "titulo", "artista")]
catalogo <- catalogo[order(catalogo$spotify_id, method = "radix"), ]
catalogo$artista_principal <- primero(catalogo$artista)
json <- function(ruta) {
  if (!file.exists(ruta)) return(NULL)
  jsonlite::fromJSON(ruta, simplifyVector = FALSE)
}
ruta_json <- function(fuente, clave) file.path("data/raw", fuente, paste0(clave, ".json"))
clave_artista <- function(x) {
  vapply(enc2utf8(x), function(s) paste(format(charToRaw(s)), collapse = ""), "")
}
obtener_audio <- function() {
  archivos <- list.files("data/raw/reccobeats", "^lote_[A-Za-z0-9]+_[A-Za-z0-9]+[.]json$",
                         full.names = TRUE)
  filas <- unlist(lapply(archivos, function(ruta) json(ruta)$content), recursive = FALSE)
  ids <- vapply(filas, function(x) sub(".*/", "", x$href %o% ""), "")
  filas <- filas[nzchar(ids) & !duplicated(ids)]
  names(filas) <- unique(ids[nzchar(ids)])
  filas
}
seleccionar_deezer <- function(respuesta, t, a) {
  candidatos <- respuesta$data %o% list()
  coincide <- vapply(candidatos, function(x) {
    identical(norma(x$title %o% ""), norma(t)) &&
      identical(norma(x$artist$name %o% ""), norma(a))
  }, FALSE)
  candidatos <- candidatos[coincide]
  if (!length(candidatos)) return(NA_real_)
  rangos <- vapply(candidatos, function(x) as.numeric(x$rank %o% 0), 0)
  candidatos[[which.max(rangos)]]$id
}
seleccionar_mb <- function(respuesta, artista) {
  opciones <- respuesta$artists %o% list()
  exactos <- vapply(opciones, function(x) {
    identical(norma(x$name %o% ""), norma(artista)) && as.numeric(x$score %o% 0) >= 95
  }, FALSE)
  opciones <- opciones[exactos]
  if (length(opciones) != 1L) return(NULL)
  opciones[[1]]
}
