# Set FINAL provisorio (ecologia + colinealidad). Ajusta la lista si hace falta.
source("scripts/00_paquetes.R")

cand <- terra::rast("datos/variables/stack_candidatas.tif")
if (terra::nlyr(cand) == 0) stop("Falta stack_candidatas.tif; corre 02_variables.R")

# Hipotesis Callistochlora chloris (abeja de suelo, Chile mediterraneo):
# frio invernal, sequia estival, humedad de paisaje, vegetacion (SAVI no NDVI),
# textura de nido (arcilla, no arena+clase juntas).
elegidas <- c(
  "bio6",
  "bio17",
  "dist_quebrada",
  "savi",
  "clay_0-5cm",
  "sur",
  "pendiente"
)
elegidas <- intersect(elegidas, names(cand))
if (length(elegidas) < 4) {
  stop("Faltan capas elegidas en el stack: ", paste(setdiff(
    c("bio6", "bio17", "dist_quebrada", "savi", "clay_0-5cm", "sur", "pendiente"),
    names(cand)
  ), collapse = ", "))
}

sel <- cand[[elegidas]]
terra::writeRaster(sel, "datos/variables/stack_analisis.tif", overwrite = TRUE)
message("stack_analisis.tif: ", paste(names(sel), collapse = ", "))
