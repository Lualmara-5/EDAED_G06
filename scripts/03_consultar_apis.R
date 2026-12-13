source("scripts/01_validacion_datos.R", encoding = "UTF-8")
for (pkg in c("httr2", "jsonlite")) stopifnot(requireNamespace(pkg, quietly = TRUE))
library(httr2)
sitios <- c(reccobeats = "https://api.reccobeats.com/v1",
            deezer_isrc = "https://api.deezer.com",
            deezer_busqueda = "https://api.deezer.com",
            deezer_track = "https://api.deezer.com",
            musicbrainz = "https://musicbrainz.org/ws/2", musicbrainz_detalle = "https://musicbrainz.org/ws/2")
registro <- "data/consultas.csv"
if (!file.exists(registro)) guardar(data.frame(fecha_utc = character(), fuente = character(),
                                               clave = character(), http = integer(),
                                               estado = character(), archivo = character()), registro)
consultar <- function(fuente, clave, ruta, consulta = list(), pausa = 0.45) {
  archivo <- ruta_json(fuente, clave)
  if (file.exists(archivo)) return(json(archivo))
  if (startsWith(fuente, "musicbrainz")) pausa <- 1.24
  Sys.sleep(pausa)
  req <- request(paste0(sitios[[fuente]], ruta)) |>
    req_user_agent("EDAED-G06/1.0 (academic exploratory project; Universidad Nacional de Colombia)") |>
    req_headers(Accept = "application/json") |>
    req_timeout(18) |>
    req_error(is_error = function(resp) FALSE)
  req <- do.call(req_url_query, c(list(req), consulta))
  respuesta <- tryCatch(req_perform(req), error = identity)
  fecha <- format(Sys.time(), "%Y%m%dT%H%M%OS3", tz = "UTC")
  http <- NA_integer_
  estado <- "error_transporte"
  guardado <- NA_character_
  objeto <- NULL
  if (!inherits(respuesta, "error")) {
    http <- resp_status(respuesta)
    cuerpo <- resp_body_raw(respuesta)
    valido <- length(cuerpo) > 0L && jsonlite::validate(rawToChar(cuerpo))
    if (valido) objeto <- jsonlite::fromJSON(rawToChar(cuerpo), simplifyVector = FALSE)
    api_error <- if (is.list(objeto$error)) objeto$error$code %o% NA_integer_ else NA_integer_
    tipico <- !is.na(api_error) && api_error %in% c(800L, 300L)
    exito <- (http == 200L && (is.na(api_error) || tipico)) || http == 404L
    estado <- if (exito && valido) "guardado" else paste0("error_", http, "_", api_error)
    if (valido) {
      guardado <- if (exito) archivo else sub("[.]json$", paste0("__", fecha, ".json"), archivo)
      dir.create(dirname(guardado), recursive = TRUE, showWarnings = FALSE)
      tmp <- tempfile(tmpdir = dirname(guardado))
      writeBin(cuerpo, tmp)
      stopifnot(file.rename(tmp, guardado))
    }
    if (!exito) objeto <- NULL
  }
  write.table(data.frame(fecha, fuente, clave, http, estado, guardado), registro,
              append = TRUE, sep = ",", row.names = FALSE, col.names = FALSE, na = "",
              fileEncoding = "UTF-8")
  if (estado != "guardado") message(fuente, " ", clave, " ", estado)
  if (!is.na(http) && http == 429L) {
    espera <- suppressWarnings(as.numeric(resp_header(respuesta, "Retry-After") %o% NA))
    Sys.sleep(if (is.finite(espera)) max(2, min(60, espera)) else 5)
  }
  objeto
}
args <- commandArgs(TRUE)
modo <- if (length(args)) args[1] else "todo"
stopifnot(modo %in% c("todo", "audio", "deezer", "musicbrainz"))
if (modo %in% c("todo", "audio")) {
  ids <- catalogo$spotify_id
  for (lote in split(ids, ceiling(seq_along(ids) / 25))) {
    clave <- paste("lote", lote[1], tail(lote, 1), sep = "_")
    invisible(consultar("reccobeats", clave, "/audio-features", list(ids = paste(lote, collapse = ","))))
  }
}
if (modo %in% c("todo", "deezer")) {
  audio <- obtener_audio()
  for (i in seq_len(nrow(catalogo))) {
    cancion <- catalogo[i, ]
    id <- cancion$spotify_id
    isrc <- audio[[id]]$isrc %o% ""
    pista <- NULL
    if (nzchar(isrc)) pista <- consultar("deezer_isrc", isrc, paste0("/track/isrc:", isrc))
    if (!is.null(pista$id)) next
    consulta <- paste("artist:", gsub('"', "", cancion$artista_principal, fixed = TRUE),
                      ' track:"', gsub('"', "", cancion$titulo, fixed = TRUE), '"', sep = "")
    busqueda <- consultar("deezer_busqueda", id, "/search", list(q = consulta, limit = 20))
    pista_id <- seleccionar_deezer(busqueda, cancion$titulo, cancion$artista_principal)
    if (!is.na(pista_id)) invisible(consultar("deezer_track", as.character(pista_id), paste0("/track/", pista_id)))
  }
}
if (modo %in% c("todo", "musicbrainz")) {
  for (artista in sort(unique(catalogo$artista_principal))) {
    clave <- clave_artista(artista)
    consulta <- paste0("artist:", artista)
    r <- consultar("musicbrainz", clave, "/artist", list(query = consulta, fmt = "json"))
    elegido <- seleccionar_mb(r, artista)
    if (!is.null(elegido)) {
      invisible(consultar("musicbrainz_detalle", elegido$id, paste0("/artist/", elegido$id),
                         list(inc = "genres", fmt = "json")))
    }
  }
}
