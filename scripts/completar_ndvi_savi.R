# Completa NDVI/SAVI en env_candidatas.tif (Python EE, sin Drive).
source("scripts/00_paquetes.R")
source("scripts/config_marco.R")
source("scripts/lib/progreso.R")

py <- "C:/Users/pedro/AppData/Local/Programs/Python/Python312/python.exe"
if (!file.exists(py)) stop("No esta el Python 3.12 de GEE: ", py)

dir.create("datos/_gee", recursive = TRUE, showWarnings = FALSE)
n_tiles <- length(list.files("datos/_gee", pattern = "^(ndvi|savi)_tile.*\\.tif$"))
if (n_tiles < 24) {
  avance("Python Earth Engine: NDVI + SAVI...")
  st <- system2(
    py,
    c("scripts/lib/descargar_ndvi_savi_gee.py", "datos/_gee"),
    stdout = "",
    stderr = ""
  )
  if (!identical(st, 0L)) stop("Fallo la descarga GEE de NDVI/SAVI.")
} else {
  avance("Reutilizando baldosas GEE ya descargadas.")
}

mosaicar_baldosas <- function(patron, nombre) {
  fs <- list.files("datos/_gee", pattern = patron, full.names = TRUE)
  if (length(fs) == 0) stop("No hay baldosas: ", patron)
  r <- terra::merge(terra::sprc(lapply(fs, terra::rast)))
  r <- terra::ifel(r == -9999, NA, r)
  names(r) <- nombre
  r
}

stack_path <- "datos/variables/env_candidatas.tif"
if (!file.exists(stack_path)) stop("Falta ", stack_path)

plantilla <- terra::rast(stack_path)
ndvi <- mosaicar_baldosas("^ndvi_tile.*\\.tif$", "ndvi")
savi <- mosaicar_baldosas("^savi_tile.*\\.tif$", "savi")
terra::writeRaster(ndvi, "datos/_gee/ndvi_s2.tif", overwrite = TRUE)
terra::writeRaster(savi, "datos/_gee/savi_s2.tif", overwrite = TRUE)
ndvi <- terra::rast("datos/_gee/ndvi_s2.tif")
savi <- terra::rast("datos/_gee/savi_s2.tif")
ndvi <- terra::project(ndvi, plantilla, method = "bilinear")
savi <- terra::project(savi, plantilla, method = "bilinear")
names(ndvi) <- "ndvi"
names(savi) <- "savi"

ya <- names(plantilla)
if (any(c("ndvi", "savi") %in% ya)) {
  plantilla <- plantilla[[setdiff(ya, c("ndvi", "savi"))]]
}
env <- c(plantilla, ndvi, savi)
tmp <- "datos/variables/env_candidatas_tmp.tif"
terra::writeRaster(env, tmp, overwrite = TRUE)
unlink(stack_path)
file.rename(tmp, stack_path)
avance(paste("Stack actualizado:", paste(names(env), collapse = ", ")))
