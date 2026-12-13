# 01_presencias.R
# Entrega 1 — limpieza de registros de presencia de Callistochlora chloris.
# Entrada:  datos/presencias/presencias_crudas.csv
# Salida:   datos/presencias/presencias_limpias.csv
#           resultados/figuras/mapa_presencias.png

source("scripts/00_paquetes.R")

dir.create("datos/presencias", recursive = TRUE, showWarnings = FALSE)
dir.create("resultados/figuras", recursive = TRUE, showWarnings = FALSE)

archivo_crudo <- "datos/presencias/presencias_crudas.csv"
if (!file.exists(archivo_crudo)) {
  stop(
    "Falta ", archivo_crudo, ".\n",
    "Columnas esperadas: species, longitude, latitude (y opcionales: source, date)."
  )
}

pres <- readr::read_csv(archivo_crudo, show_col_types = FALSE)
message("Registros crudos: ", nrow(pres))

# --- Ajusta estos filtros a lo que hiciste en la Entrega 1 ---
# 1) Quitar NA en coordenadas
# 2) Filtrar al área de estudio
# 3) Remover duplicados espaciales (p. ej. 1 km)
# 4) Documentar n antes/después de cada filtro

pres_limpia <- pres |>
  dplyr::filter(!is.na(longitude), !is.na(latitude)) |>
  dplyr::distinct(longitude, latitude, .keep_all = TRUE)

message("Registros limpios: ", nrow(pres_limpia))

readr::write_csv(pres_limpia, "datos/presencias/presencias_limpias.csv")

# Mapa rápido de puntos
png("resultados/figuras/mapa_presencias.png", width = 1200, height = 900, res = 150)
plot(
  pres_limpia$longitude, pres_limpia$latitude,
  pch = 16, cex = 0.6, col = "#1b5e20",
  xlab = "Longitud", ylab = "Latitud",
  main = "Presencias — Callistochlora chloris"
)
dev.off()

message("Listo: presencias limpias y mapa guardados.")
