# Ejecución desde la carpeta que contiene este archivo.
if (.Platform$OS.type == "windows" && !grepl("utf-?8", Sys.getlocale("LC_CTYPE"), ignore.case = TRUE)) {
  invisible(Sys.setlocale("LC_CTYPE", "English_United States.utf8"))
}
etapas <- c("scripts/04_integrar_canciones.R", "scripts/05_analisis_estadistico.R",
           "scripts/06_generar_figuras.R", "informe/Poster_G06.R")
for (etapa in etapas) {
  message("Ejecutando ", etapa)
  source(etapa, encoding = "UTF-8")
}
message("Bases limpias en data/processed/, tablas en resultados/, figuras en figuras/ y póster en informe/.")
