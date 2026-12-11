# 01_datos.R -- Descarga de datos (correr desde la raíz del proyecto: Rscript R/01_datos.R)
# Fuente: API de Series de Tiempo de Argentina (datos.gob.ar), https://apis.datos.gob.ar/series/api/
#   - Índice de términos del intercambio, trimestral, base 2004 (INDEC): 82.2_ITI_2004_T_27
#   - Índice de Tipo de Cambio Real Multilateral, diario, base 17-12-2015 (BCRA): 116.4_TCRZE_2015_D_36_4
#     (la API lo promedia por trimestre con collapse=quarter&collapse_aggregation=avg)
# La API rechaza pedidos sin User-Agent (403), por eso se envía uno genérico.

dir.create("data", showWarnings = FALSE)
base <- "https://apis.datos.gob.ar/series/api/series/?format=csv&limit=1000"
ua <- c("User-Agent" = "Mozilla/5.0 (research-client)")

bajar <- function(query, archivo) {
  destino <- file.path("data", archivo)
  download.file(paste0(base, query), destino, headers = ua, quiet = TRUE, mode = "wb")
  x <- read.csv(destino)
  message(sprintf("%-12s %s a %s (%d obs.)", archivo, x[1, 1], x[nrow(x), 1], nrow(x)))
  invisible(x)
}

bajar("&ids=82.2_ITI_2004_T_27", "tot.csv")
bajar("&ids=116.4_TCRZE_2015_D_36_4&collapse=quarter&collapse_aggregation=avg", "itcrm.csv")
writeLines(format(Sys.time(), "%Y-%m-%d %H:%M %Z"), file.path("data", "fecha_descarga.txt"))
