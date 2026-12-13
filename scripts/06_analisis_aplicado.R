# 06_analisis_aplicado.R
# Paso extra del trabajo final — cruzar el mapa apto con otra capa y responder
# la pregunta aplicada con cifras (superficies, %, sitios).
#
# Entrada:  resultados/mapas/mapa_apto.tif
#           datos/aplicado/<tu_capa>.tif  o  .gpkg / .shp
# Salida:   resultados/tablas/analisis_aplicado.csv
#           resultados/mapas/cruzamiento.tif
#           resultados/figuras/analisis_aplicado.png
#
# IMPORTANTE: define tu pregunta y valida con el equipo docente.
# Ejemplos (elige UNO y adapta el código):
#   - % de hábitat apto dentro de áreas protegidas
#   - superficie apta por comuna
#   - hábitat apto quemado en incendios recientes
#   - sitios aptos sin registros (muestreo)

source("scripts/00_paquetes.R")

dir.create("datos/aplicado", recursive = TRUE, showWarnings = FALSE)
dir.create("resultados/tablas", recursive = TRUE, showWarnings = FALSE)
dir.create("resultados/mapas", recursive = TRUE, showWarnings = FALSE)
dir.create("resultados/figuras", recursive = TRUE, showWarnings = FALSE)

apto_path <- "resultados/mapas/mapa_apto.tif"
if (!file.exists(apto_path)) {
  stop("Falta ", apto_path, ". Corre antes scripts/05_validacion_ensamble.R")
}
apto <- terra::rast(apto_path)

# --- Plantilla A: cruzar con un raster (p. ej. áreas protegidas rasterizadas) ---
capa_raster <- list.files("datos/aplicado", pattern = "\\.tif$", full.names = TRUE)

# --- Plantilla B: cruzar con un vector (áreas protegidas, comunas, cicatrices) ---
capa_vector <- list.files(
  "datos/aplicado",
  pattern = "\\.(gpkg|shp)$",
  full.names = TRUE
)

if (length(capa_raster) == 0 && length(capa_vector) == 0) {
  stop(
    "Coloca en datos/aplicado/ la capa del análisis aplicado (.tif, .gpkg o .shp)\n",
    "y cita la fuente (IDE Chile, CONAF, MMA, etc.) en el informe."
  )
}

# Resolución y área de píxel (m^2) — asume CRS proyectado en metros
# Si trabajas en geográficas, reproyecta antes de calcular superficies.
res_m <- terra::res(apto)
area_pix_m2 <- abs(res_m[1] * res_m[2])
area_pix_ha <- area_pix_m2 / 10000

apto_vals <- terra::values(apto)
n_apto <- sum(apto_vals == 1, na.rm = TRUE)
ha_apto <- n_apto * area_pix_ha

if (length(capa_raster) > 0) {
  otra <- terra::rast(capa_raster[1])
  otra <- terra::resample(otra, apto, method = "near")
  # Intersección: apto == 1 y capa auxiliar == 1 (ajusta la codificación)
  cruz <- (apto == 1) & (otra == 1)
  terra::writeRaster(cruz, "resultados/mapas/cruzamiento.tif", overwrite = TRUE)
  n_cruz <- sum(terra::values(cruz) == 1, na.rm = TRUE)
  ha_cruz <- n_cruz * area_pix_ha
  pct <- if (ha_apto > 0) 100 * ha_cruz / ha_apto else NA_real_

  tabla <- data.frame(
    pregunta = "PENDIENTE: escribe aquí tu pregunta aplicada",
    capa_usada = basename(capa_raster[1]),
    ha_habitat_apto = ha_apto,
    ha_cruzadas = ha_cruz,
    porcentaje = pct
  )
} else {
  vec <- terra::vect(capa_vector[1])
  if (terra::crs(vec) != terra::crs(apto)) {
    vec <- terra::project(vec, terra::crs(apto))
  }
  # Ejemplo: % de hábitat apto dentro de polígonos (AP, comunas, etc.)
  # Ajusta el campo de agrupación si resume por comuna/unidad
  apto_poly <- terra::as.polygons(apto == 1, dissolve = TRUE)
  inter <- terra::intersect(apto_poly, vec)
  ha_cruz <- if (nrow(inter) > 0) {
    sum(terra::expanse(inter, unit = "ha"), na.rm = TRUE)
  } else {
    0
  }
  pct <- if (ha_apto > 0) 100 * ha_cruz / ha_apto else NA_real_

  # Raster de cruzamiento (apto dentro de la capa vectorial)
  mask_r <- terra::rasterize(vec, apto, field = 1, background = 0)
  cruz <- (apto == 1) & (mask_r == 1)
  terra::writeRaster(cruz, "resultados/mapas/cruzamiento.tif", overwrite = TRUE)

  tabla <- data.frame(
    pregunta = "PENDIENTE: escribe aquí tu pregunta aplicada",
    capa_usada = basename(capa_vector[1]),
    ha_habitat_apto = ha_apto,
    ha_cruzadas = ha_cruz,
    porcentaje = pct
  )
}

readr::write_csv(tabla, "resultados/tablas/analisis_aplicado.csv")
print(tabla)

png("resultados/figuras/analisis_aplicado.png", width = 1200, height = 900, res = 150)
terra::plot(terra::rast("resultados/mapas/cruzamiento.tif"),
            main = "Cruzamiento: hábitat apto ∩ capa aplicada")
dev.off()

message("Listo: cifras del análisis aplicado en resultados/tablas/analisis_aplicado.csv")
message("Cita la fuente de la capa auxiliar en el informe.")
