# Preparación de insumos de referencia. No se ejecuta al regenerar el análisis.
source("scripts/01_validacion_datos.R", encoding = "UTF-8")
args <- commandArgs(TRUE)
if (length(args)) {
  stopifnot(requireNamespace("readxl", quietly = TRUE))
  d <- as.data.frame(readxl::read_excel(args[1], sheet = 3, skip = 9,
                                       col_types = c(rep("text", 4), "numeric", "text", "numeric")))
  names(d) <- c("dp", "departamento", "divipola", "municipio", "anio", "area", "poblacion")
  codigos <- c(11001, 68001, 76001, 54001, 18001, 41298, 73001, 52356, 17001, 5001,
               86001, 23001, 41001, 52001, 66001, 41551, 19001, 27001, 44001, 70001,
               41807, 15001, 20001, 50001, 85001)
  d <- d[which(d$anio == 2026 & d$area == "Total" & as.integer(d$divipola) %in% codigos), ]
  d <- d[, c("divipola", "municipio", "departamento", "anio", "poblacion")]
  d$municipio[which(d$divipola == "11001")] <- "Bogotá D. C."
  d$municipio[which(d$divipola == "54001")] <- "Cúcuta"
  stopifnot(nrow(d) == length(codigos), !anyDuplicated(d$divipola),
            setequal(norma(d$municipio), norma(p_input[["Municipio donde creció"]])))
  guardar(d[order(d$divipola), ], "data/referencia/poblacion_dane_2026.csv")
}
# Codificación manual de las grabaciones identificadas por el título y sus créditos.
# Prefijos de ID inequívocos en nuestro catálogo.
en <- scan(text = "082to 09CtP 0ct6r 0gplL 0nrRP 0ofHA 0r7CV 0rch4 0tgVp 0VjIj
1cKHd 1D4PL 1HNkq 1Lim1 1qDrW 1R0a2 1u8c2 1WCEA 1z1Hg 1zi7x
2374M 27rdG 27ZZd 2Cd9i 2dpaY 2ekn2 2Foc5 2jvHb 2lnzG 2QjOH 2WfaO 2xLMi
39LLx 3B54s 3bNv3 3F5Cg 3hUxz 3nqQX 3PfIr 3RiPr 3yfqS 3ZFTk 3ZxYr
4CeeE 4cktb 4h9wh 4LIqp 4LRPi 4OSBT 4RvWP 4uUG5 4xkOa 4ZtFa
50kpG 5BKKy 5DMir 5HCyW 5IUtv 5lfWr 5QO79 5qqab 5uBYh 5wANP 5XeFe 5xTta 60wwx
6DCZc 6I3mq 6Mcd2 6RUKP 6UelL 70LcF 75FEa 7BKLC 7CsVU 7DbdU
7KXjT 7lQ8M 7MXVk 7oOOI 7qiZf 7uQvS", what = "", quiet = TRUE)
especial <- c("2xw9P" = "Mixto", "7vKfy" = "Instrumental", "3dskm" = "Español")
prefijos <- substr(catalogo$spotify_id, 1, 5)
stopifnot(!anyDuplicated(prefijos), all(c(en, names(especial)) %in% prefijos))
idioma <- ifelse(prefijos %in% en, "Inglés", "Español")
i <- match(names(especial), prefijos)
idioma[i] <- especial
nota <- rep("Clasificación por grabación y créditos.", length(prefijos))
nota[i] <- c("Versión bilingüe de Robin Schulz y Piso 21.",
             "Pista electrónica sin letra cantada sostenida.",
             "Canción coral con predominio de segmentos en español.")
nota[prefijos == "2JPLb"] <- "Predomina el español, con una sección final en japonés."
nota[prefijos == "7k4t7"] <- "Predomina el español, con rap en inglés."
nota[prefijos == "2Cd9i"] <- "Versión titulada en inglés, con estribillo multilingüe."
id <- data.frame(catalogo[, c("spotify_id", "titulo", "artista")], idioma,
                 estado = "preliminar", nota)
if (!file.exists("data/referencia/idiomas.csv")) guardar(id, "data/referencia/idiomas.csv")



