# EDAED · Grupo G06

Exploramos la relación entre las preferencias musicales y las características socioeconómicas en una muestra por conveniencia de 30 personas. Cada participante aportó una lista y respondió un cuestionario. Nuestras preguntas se refieren a antigüedad musical, géneros por región, popularidad por estrato y diversidad de artistas según tamaño del municipio de crianza.

## Código y reproducción

Compartimos nuestros guiones R de validación, consultas, integración, análisis y visualización. La entrega de la asignatura incluye los insumos necesarios para correr el análisis completo, incluida la copia de los JSON de las API y el póster en PDF. Los datos de encuesta y el consentimiento se conservan en el paquete de entrega de la asignatura.

En la copia completa del proyecto usamos R con Cairo y el paquete `jsonlite` para reproducir los resultados sin conexión.

```sh
Rscript reproducir.R
```

Consultamos rasgos de audio en ReccoBeats, popularidad y fechas en Deezer, géneros en MusicBrainz y población municipal en el DANE. Usamos Codex como apoyo para escribir y depurar código, documentar la codificación de idiomas y maquetar el póster.
