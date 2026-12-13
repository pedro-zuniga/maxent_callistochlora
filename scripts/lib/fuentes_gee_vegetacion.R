# Funciones GEE: NDVI y SAVI (median Sentinel-2 SR) para descargar_ambiente.R

if (!exists("avance", mode = "function")) {
  source("scripts/lib/progreso.R")
}

inicializar_gee <- function() {
  cfg <- "scripts/config_gee.R"
  if (file.exists(cfg)) source(cfg, local = FALSE)

  if (!requireNamespace("rgee", quietly = TRUE)) {
    message("Instalando rgee...")
    install.packages("rgee", dependencies = TRUE, repos = "https://cloud.r-project.org")
  }
  py <- Sys.getenv("RETICULATE_PYTHON", unset = "")
  if (nzchar(py) && file.exists(py)) {
    avance(paste("Python GEE:", py))
    reticulate::use_python(py, required = TRUE)
  }
  suppressPackageStartupMessages(library(rgee))

  project <- Sys.getenv("EARTHENGINE_PROJECT", unset = NA_character_)
  cred <- Sys.getenv("EARTHENGINE_CREDENTIALS", unset = NA_character_)
  if (!nzchar(cred)) {
    cred <- "datos/ee-oauth.json"
  }

  ok <- tryCatch({
    if (file.exists(cred) && nzchar(project)) {
      rgee::ee_Initialize(
        ee_credentials = cred,
        project = project,
        drive = FALSE,
        gcs = FALSE
      )
    } else if (file.exists(cred)) {
      rgee::ee_Initialize(ee_credentials = cred, drive = FALSE, gcs = FALSE)
    } else if (nzchar(project)) {
      rgee::ee_Initialize(project = project)
    } else {
      rgee::ee_Initialize()
    }
    TRUE
  }, error = function(e) {
    message("GEE no inicializado: ", conditionMessage(e))
    FALSE
  })

  if (!ok) {
    stop(
      "No se pudo autenticar en Google Earth Engine.\n",
      "1) Define EARTHENGINE_PROJECT (proyecto GCP con Earth Engine habilitado).\n",
      "2) Corre rgee::ee_Initialize() una vez en R o copia credenciales a datos/ee-oauth.json.\n",
      "   Ver datos/CREDENCIALES_GEE.txt"
    )
  }
  invisible(TRUE)
}

scale_metros_desde_plantilla <- function(plantilla, epsg_utm = "EPSG:32719") {
  p_utm <- terra::project(plantilla, epsg_utm)
  mean(terra::res(p_utm))
}

descargar_ndvi_savi_gee <- function(region,
                                    plantilla,
                                    fecha_ini = "2019-01-01",
                                    fecha_fin = "2020-12-31",
                                    epsg_utm = "EPSG:32719",
                                    dir_salida = "datos/_gee",
                                    savi_L = 0.5) {
  dir.create(dir_salida, recursive = TRUE, showWarnings = FALSE)
  inicializar_gee()

  rect <- c(
    terra::xmin(region), terra::ymin(region),
    terra::xmax(region), terra::ymax(region)
  )
  region_ee <- ee$Geometry$Rectangle(rect, proj = NULL, geodetic = TRUE)

  s2 <- ee$ImageCollection("COPERNICUS/S2_SR_HARMONIZED")$
    filterBounds(region_ee)$
    filterDate(fecha_ini, fecha_fin)$
    filter(ee$Filter$lt("CLOUDY_PIXEL_PERCENTAGE", 25))$
    median()

  scale_factor <- ee$Image$constant(0.0001)
  nir <- s2$select("B8")$multiply(scale_factor)
  red <- s2$select("B4")$multiply(scale_factor)

  ndvi <- s2$normalizedDifference(c("B8", "B4"))$rename("ndvi")
  savi <- nir$subtract(red)$
    multiply(1 + savi_L)$
    divide(nir$add(red)$add(savi_L))$
    rename("savi")

  img <- ndvi$addBands(savi)
  scale_m <- scale_metros_desde_plantilla(plantilla, epsg_utm)

  avance(paste("GEE: exportando NDVI + SAVI (scale ~", round(scale_m), "m)..."))
  r_gee <- rgee::ee_as_rast(
    image = img,
    region = region_ee,
    scale = scale_m,
    via = "getInfo"
  )

  r_gee <- terra::rast(r_gee)
  names(r_gee) <- c("ndvi", "savi")
  r_alineado <- terra::project(r_gee, plantilla, method = "bilinear")

  path_ndvi <- file.path(dir_salida, "ndvi_s2.tif")
  path_savi <- file.path(dir_salida, "savi_s2.tif")
  terra::writeRaster(r_alineado[["ndvi"]], path_ndvi, overwrite = TRUE)
  terra::writeRaster(r_alineado[["savi"]], path_savi, overwrite = TRUE)

  list(
    ndvi = r_alineado[["ndvi"]],
    savi = r_alineado[["savi"]],
    paths = c(ndvi = path_ndvi, savi = path_savi)
  )
}