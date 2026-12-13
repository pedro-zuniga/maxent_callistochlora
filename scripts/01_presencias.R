# 01_presencias.R
# Entrega 1 — descarga GBIF y limpieza de presencias de Callistochlora chloris
# (consulta GBIF: Corynura chloris).
# Entrada:  datos/presencias/presencias_crudas.csv (snapshot; se genera si falta)
# Salida:   datos/presencias/presencias_limpias.csv
#           datos/presencias/background.csv (preliminar, polígono de distribución)
#           resultados/tablas/auditoria_presencias.csv
#           resultados/tablas/resumen_entrega1_presencias.csv
#           resultados/figuras/mapa_presencias*.png

source("scripts/00_paquetes.R")
source("scripts/config_marco.R")
region_dist <- region_marco

dir.create("datos/presencias", recursive = TRUE, showWarnings = FALSE)
dir.create("datos/_wc", recursive = TRUE, showWarnings = FALSE)
dir.create("datos/_elev", recursive = TRUE, showWarnings = FALSE)
dir.create("datos/_wrld", recursive = TRUE, showWarnings = FALSE)
dir.create("resultados/figuras", recursive = TRUE, showWarnings = FALSE)
dir.create("resultados/tablas", recursive = TRUE, showWarnings = FALSE)

auditoria <- data.frame(
  paso = integer(),
  n_restantes = integer(),
  n_removidos = integer(),
  descripcion = character(),
  stringsAsFactors = FALSE
)

registrar <- function(paso, n_antes, n_despues, descripcion) {
  auditoria <<- rbind(
    auditoria,
    data.frame(
      paso = paso,
      n_restantes = n_despues,
      n_removidos = n_antes - n_despues,
      descripcion = descripcion,
      stringsAsFactors = FALSE
    )
  )
  message(
    "[Paso ", paso, "] ", descripcion, ": ",
    n_despues, " restantes (", n_antes - n_despues, " removidos)"
  )
}

# --- 1. GBIF (snapshot reproducible) ---
archivo_crudo <- "datos/presencias/presencias_crudas.csv"
genero_gbif <- "Corynura"
especie_gbif <- "chloris"
nombre_informe <- "Callistochlora chloris"

message("Consulta GBIF (sin descargar): ", genero_gbif, " ", especie_gbif)
geodata::sp_occurrence(genero_gbif, especie_gbif, download = FALSE)

if (file.exists(archivo_crudo)) {
  occ_crudo <- readr::read_csv(archivo_crudo, show_col_types = FALSE)
  message("Snapshot encontrado: ", archivo_crudo)
} else {
  occ_raw <- geodata::sp_occurrence(
    genero_gbif, especie_gbif,
    geo = TRUE, removeZeros = FALSE
  )
  occ_crudo <- as.data.frame(occ_raw)
  if ("lon" %in% names(occ_crudo)) occ_crudo$longitude <- occ_crudo$lon
  if ("lat" %in% names(occ_crudo)) occ_crudo$latitude <- occ_crudo$lat
  if (!"species" %in% names(occ_crudo) && "scientificName" %in% names(occ_crudo)) {
    occ_crudo$species <- occ_crudo$scientificName
  }
  if (!"species" %in% names(occ_crudo)) {
    occ_crudo$species <- paste(genero_gbif, especie_gbif)
  }
  keep <- intersect(
    c("species", "longitude", "latitude", "year", "basisOfRecord", "country", "ISO2"),
    names(occ_crudo)
  )
  occ_crudo <- occ_crudo[, keep, drop = FALSE]
  readr::write_csv(occ_crudo, archivo_crudo)
  message("Descargado de GBIF y guardado en ", archivo_crudo)
}

n_crudo <- nrow(occ_crudo)
registrar(0L, n_crudo, n_crudo, "Registros crudos (snapshot GBIF)")

# --- 2. Limpieza por atributos ---
n0 <- nrow(occ_crudo)
occ <- occ_crudo |>
  dplyr::filter(!is.na(longitude), !is.na(latitude))
registrar(1L, n0, nrow(occ), "Sin NA en longitude/latitude")

n_ceros <- sum(occ$longitude == 0 | occ$latitude == 0, na.rm = TRUE)
existen_ceros <- if (n_ceros > 0) "sí" else "no"
n_antes <- nrow(occ)
occ <- occ |>
  dplyr::filter(longitude != 0 | latitude != 0)
registrar(2L, n_antes, nrow(occ), "Sin coordenadas (0, 0)")

n_antes <- nrow(occ)
occ <- occ |>
  dplyr::filter(
    longitude >= lon_min, longitude <= lon_max,
    latitude >= lat_min, latitude <= lat_max
  )
n_fuera_rango <- n_antes - nrow(occ)
registrar(
  3L, n_antes, nrow(occ),
  "Dentro del polígono de distribución (sur Atacama – norte Los Lagos)"
)

n_dup_filas <- nrow(occ) - nrow(unique(occ[, c("longitude", "latitude")]))
existen_dup <- if (n_dup_filas > 0) "sí" else "no"
n_antes <- nrow(occ)
occ <- occ[!duplicated(occ[, c("longitude", "latitude")]), , drop = FALSE]
registrar(4L, n_antes, nrow(occ), "Sin duplicados exactos de coordenadas")

# --- 3. Ambiente preliminar (grilla ~2.5 km, recortada al polígono) ---
bio <- geodata::worldclim_global(var = "bio", res = 2.5, path = "datos/_wc")
elev <- geodata::elevation_global(res = 2.5, path = "datos/_elev")
bio <- terra::crop(bio, region_dist)
elev <- terra::crop(elev, region_dist)
elev <- terra::resample(elev, bio)
env <- c(bio[[1]], bio[[12]], elev)
names(env) <- c("temp", "precip", "elev")

# --- 4. Un registro por píxel ---
celda <- terra::cellFromXY(env, as.matrix(occ[, c("longitude", "latitude")]))
n_antes <- nrow(occ)
occ_pixel <- occ[!duplicated(celda), , drop = FALSE]
celda <- celda[!duplicated(celda)]
n_1_por_pixel <- nrow(occ_pixel)
registrar(5L, n_antes, n_1_por_pixel, "Una presencia por píxel (ambiente preliminar 2.5 km)")

# --- 5. Dentro de celdas válidas del marco (misma máscara que background) ---
mascara <- terra::ifel(terra::noNA(env), 1, NA)
celda_pres <- terra::cellFromXY(env, as.matrix(occ_pixel[, c("longitude", "latitude")]))
fuera_marco <- is.na(celda_pres)
n_antes <- nrow(occ_pixel)
occ_final <- occ_pixel[!fuera_marco, , drop = FALSE]
registrar(
  6L, n_antes, nrow(occ_final),
  "Dentro de celdas válidas del polígono (marco background)"
)

pres_limpia <- occ_final

readr::write_csv(pres_limpia, "datos/presencias/presencias_limpias.csv")

# --- 6. Background preliminar en el polígono ---
set.seed(2025)
n_background <- 5000L
bg_pts <- terra::spatSample(
  env[[1]], size = n_background, method = "random",
  na.rm = TRUE, as.points = TRUE
)
bg <- as.data.frame(terra::geom(bg_pts))[, c("x", "y")]
names(bg) <- c("longitude", "latitude")
celda_pres_f <- terra::cellFromXY(
  env, as.matrix(pres_limpia[, c("longitude", "latitude")]
)
celda_bg <- terra::cellFromXY(env, as.matrix(bg[, c("longitude", "latitude")]))
bg <- bg[!(celda_bg %in% celda_pres_f), , drop = FALSE]
readr::write_csv(bg, "datos/presencias/background.csv")
message("Background preliminar: ", nrow(bg), " puntos")

# --- 7. Tablas de auditoría y resumen Entrega 1 ---
readr::write_csv(auditoria, "resultados/tablas/auditoria_presencias.csv")

resumen <- data.frame(
  indicador = c(
    "registros_crudos_totales",
    "registros_fuera_rango_distribucion",
    "registros_coordenadas_0_0",
    "registros_duplicados_coordenadas",
    "registros_1_por_pixel",
    "registros_finales_marco_background"
  ),
  n = c(
    n_crudo,
    n_fuera_rango,
    n_ceros,
    n_dup_filas,
    n_1_por_pixel,
    nrow(pres_limpia)
  ),
  existen = c(
    NA_character_,
    if (n_fuera_rango > 0) "sí" else "no",
    existen_ceros,
    existen_dup,
    NA_character_,
    NA_character_
  ),
  stringsAsFactors = FALSE
)
readr::write_csv(resumen, "resultados/tablas/resumen_entrega1_presencias.csv")

# --- 8. Mapas ---
wrld <- geodata::world(resolution = 5, path = "datos/_wrld")
png("resultados/figuras/mapa_presencias_crudo_mundo.png", width = 1400, height = 900, res = 150)
plot(wrld, col = "grey90", border = "grey70",
     main = paste0(nombre_informe, " — GBIF crudo (n = ", n_crudo, ")"))
points(occ_crudo$longitude, occ_crudo$latitude, pch = 19, cex = 0.45, col = "#c62828")
dev.off()

vista <- terra::ext(lon_min - 2, lon_max + 2, lat_min - 1, lat_max + 1)
wrld_zoom <- terra::crop(wrld, vista)
png("resultados/figuras/mapa_presencias_rango.png", width = 1400, height = 900, res = 150)
plot(wrld_zoom, col = "grey90", border = "grey70",
     main = "Recorte por polígono de distribución")
terra::rect(region_dist, border = "#1565c0", lwd = 2)
occ_prev <- occ_crudo |>
  dplyr::filter(!is.na(longitude), !is.na(latitude))
points(occ_prev$longitude, occ_prev$latitude, pch = 19, cex = 0.5, col = "#ef5350")
points(pres_limpia$longitude, pres_limpia$latitude, pch = 19, cex = 0.55, col = "#1b5e20")
legend(
  "bottomleft",
  legend = c("Antes del recorte", "Tras limpieza en caja", "Caja distribución"),
  col = c("#ef5350", "#1b5e20", "#1565c0"),
  pch = c(19, 19, NA),
  lty = c(NA, NA, 1),
  pt.cex = 1,
  bg = "white"
)
dev.off()

png("resultados/figuras/mapa_presencias.png", width = 1200, height = 900, res = 150)
plot(env[["temp"]], main = paste0(
  nombre_informe, " — presencias finales (n = ", nrow(pres_limpia), ")"
))
points(pres_limpia$longitude, pres_limpia$latitude, pch = 16, cex = 0.55, col = "#1b5e20")
points(bg$longitude, bg$latitude, pch = ".", col = "#757575")
dev.off()

# --- 9. Resumen en consola ---
message("=====================================================")
message(" Entrega 1 — ", nombre_informe, " (GBIF: ", genero_gbif, " ", especie_gbif, ")")
message(" Registros crudos totales:              ", n_crudo)
message(" Fuera del rango de distribución:       ", n_fuera_rango,
        " (existen: ", if (n_fuera_rango > 0) "sí" else "no", ")")
message(" Coordenadas (0, 0):                    ", n_ceros,
        " (existen: ", existen_ceros, ")")
message(" Duplicados de coordenadas (filas):    ", n_dup_filas,
        " (existen: ", existen_dup, ")")
message(" Tras 1 registro por píxel:             ", n_1_por_pixel)
message(" Finales (marco background/polígono):   ", nrow(pres_limpia))
message(" Background preliminar:                 ", nrow(bg))
message(" Archivos en datos/presencias/ y resultados/")
message("=====================================================")