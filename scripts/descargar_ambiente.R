# descargar_ambiente.R
# FUERA DEL PIPELINE 01–02: corre manualmente despues de 01_presencias.R
# y antes de 02_variables.R.
#
# Descarga clima/topografía/cobertura (geodata), opcionalmente:
#   - NDVI + SAVI vía Google Earth Engine (credenciales en datos/CREDENCIALES_GEE.txt)
#   - Suelo CLSoilMaps (Zenodo 7464210) recortado al polígono de estudio
#
# Todo se guarda bajo datos/ (carpeta de datos del proyecto).
#
# Salida: datos/variables/env_candidatas.tif  (TODAS las capas; filtrar después)
# No produce stack_analisis.tif.

source("scripts/00_paquetes.R")
source("scripts/config_marco.R")
source("scripts/lib/progreso.R")
source("scripts/lib/fuentes_gee_vegetacion.R")
source("scripts/lib/fuentes_zenodo_clsoil.R")

if (!requireNamespace("geodata", quietly = TRUE)) {
  message("Instalando paquete geodata...")
  install.packages("geodata", dependencies = TRUE)
}
library(geodata)

# =====================================================================
# Parametros  <<< AJUSTA AQUÍ >>>
# =====================================================================
res_seg <- 30
umbral <- 0.7
area_cauce_km2 <- 5
quebradas_como <- "distancia"
epsg_utm <- "EPSG:32719"

# Google Earth Engine — NDVI + SAVI (Sentinel-2 mediana)
usar_gee_vegetacion <- TRUE
gee_fecha_ini <- "2019-01-01"
gee_fecha_fin <- "2020-12-31"

# Zenodo CLSoilMaps (https://zenodo.org/records/7464210)
usar_zenodo_suelo <- TRUE
suelo_profundidad <- "0-5cm"
suelo_fisico <- c("Clay", "Sand", "Bulkd")
suelo_textura_usda <- TRUE        # Textural_Classes.zip (~185 MB)

fact_topo <- if (res_seg >= 15) 3 else 1
metodo_30s <- if (res_seg >= 30) "average" else "bilinear"

dir.create("datos/variables", recursive = TRUE, showWarnings = FALSE)
dir.create("datos/suelo", recursive = TRUE, showWarnings = FALSE)
dir.create("datos/_gee", recursive = TRUE, showWarnings = FALSE)

region <- region_marco

pres_path <- "datos/presencias/presencias_limpias.csv"
n_pres <- NA_integer_
if (file.exists(pres_path)) {
  occ <- readr::read_csv(pres_path, show_col_types = FALSE)
  if (all(c("longitude", "latitude") %in% names(occ))) {
    n_fuera <- sum(
      is.na(occ$longitude) | is.na(occ$latitude) |
        occ$longitude < lon_min | occ$longitude > lon_max |
        occ$latitude < lat_min | occ$latitude > lat_max,
      na.rm = TRUE
    )
    if (n_fuera > 0) {
      warning(n_fuera, " presencia(s) fuera del poligono; revisa 01_presencias.R.")
    }
    n_pres <- sum(!is.na(occ$longitude) & !is.na(occ$latitude))
  }
} else {
  message("Aviso: sin ", pres_path, "; marco = poligono de distribución (01).")
}

plantilla <- terra::rast(
  region,
  resolution = res_seg / 3600,
  crs = "EPSG:4326"
)
n_celdas <- terra::ncell(plantilla)

linea_gee <- if (usar_gee_vegetacion) {
  paste(
    "- GEE (Sentinel-2): NDVI + SAVI -> datos/_gee/",
    "  Requiere EARTHENGINE_PROJECT y autenticacion (datos/CREDENCIALES_GEE.txt)",
    sep = "\n"
  )
} else {
  "- GEE: desactivado (usar_gee_vegetacion = FALSE)"
}

linea_zenodo <- if (usar_zenodo_suelo) {
  paste(
    "- CLSoilMaps (Zenodo 7464210), recorte al poligono -> datos/suelo/",
    paste0("  Fisico: ", paste(suelo_fisico, collapse = ", "),
           " (", suelo_profundidad, ") -> SoilMaps_MEAN.zip (~6.5 GB)"),
    if (suelo_textura_usda) {
      "  Textura USDA -> Textural_Classes.zip (~185 MB)"
    } else {
      NULL
    },
    sep = "\n"
  )
} else {
  "- Zenodo suelo: desactivado"
}

texto_aviso <- paste(
  "DESCARGA DE VARIABLES AMBIENTALES",
  "Callistochlora chloris — datos/ (carpeta de datos del proyecto)",
  "",
  paste0(
    "Marco: ", marco_descripcion,
    if (!is.na(n_pres)) paste0("\nPresencias limpias: ", n_pres) else ""
  ),
  paste0("Resolucion modelacion: ", res_seg, "'' | celdas ~", format(n_celdas, big.mark = ".")),
  "",
  "Geodata (Internet):",
  "- WorldClim bioclim CHL -> datos/_wc",
  "- SRTM 90 m + topo -> datos/_srtm, datos/topo.tif",
  "- WorldCover arboles/matorral -> datos/_lc",
  "",
  linea_gee,
  "",
  linea_zenodo,
  "",
  "Salida combinada: datos/variables/env_candidatas.tif",
  "",
  "La primera vez puede tardar mucho (GB en disco + GEE).",
  sep = "\n"
)

# winDialog en Windows falla o no se ve si el texto es largo: el detalle va a consola.
texto_cuadro <- paste(
  "Se descargaran variables ambientales a datos/.",
  "Clima, topografia, cobertura, y opcionalmente GEE (NDVI/SAVI) y suelo Zenodo.",
  "Puede tardar y ocupar varios GB. Detalle en la consola de R.",
  "OK = continuar. Cancelar = abortar.",
  sep = "\n"
)

confirmar_descarga <- function(texto_largo, texto_corto) {
  message("\n========== QUE SE VA A DESCARGAR ==========\n")
  message(texto_largo)
  message("===========================================\n")

  # Confirmacion desde Cursor / terminal: DESCARGAR_AMBIENTE_OK=1
  env_ok <- Sys.getenv("DESCARGAR_AMBIENTE_OK", unset = "")
  if (identical(tolower(env_ok), "1") || identical(tolower(env_ok), "true") ||
      identical(tolower(env_ok), "si") || identical(tolower(env_ok), "ok")) {
    message("Confirmacion por entorno DESCARGAR_AMBIENTE_OK (Cursor / CI).")
    return(invisible(TRUE))
  }

  if (!interactive()) {
    stop(
      "No hay cuadro de Windows en Cursor ni en una terminal no interactiva.\n",
      "Opciones:\n",
      "  1) Confirma en el chat de Cursor (el asistente lanza la descarga), o\n",
      "  2) En PowerShell:  $env:DESCARGAR_AMBIENTE_OK='1';  luego Rscript\n",
      "  3) En la CONSOLA de RStudio:  source(\"scripts/descargar_ambiente.R\")",
      call. = FALSE
    )
  }

  resp <- NULL
  if (.Platform$OS.type == "windows") {
    resp <- tryCatch(utils::winDialog("okcancel", texto_corto), error = function(e) NULL)
  }
  if (is.null(resp) && requireNamespace("tcltk", quietly = TRUE)) {
    resp <- tryCatch(
      {
        ans <- tcltk::tk_messageBox(
          type = "okcancel",
          message = texto_corto,
          caption = "Descarga de variables",
          default = "ok"
        )
        if (identical(as.character(ans), "ok")) "OK" else "CANCEL"
      },
      error = function(e) NULL
    )
  }
  if (is.null(resp)) {
    cat(texto_corto, "\n\nEscribe s y Enter para continuar, o n para abortar: ")
    ans <- tolower(trimws(readline()))
    resp <- if (ans %in% c("s", "si", "y", "yes", "ok")) "OK" else "CANCEL"
  }

  ok <- toupper(as.character(resp)) %in% c("OK", "YES")
  if (!ok) stop("Descarga cancelada.", call. = FALSE)
  invisible(TRUE)
}

confirmar_descarga(texto_aviso, texto_cuadro)

set.seed(2025)
avance("Inicio. Los mensajes [HH:MM:SS] salen en esta terminal.")

# ----- Clima -----
avance("[1/5] WorldClim bioclim (Chile)...")
bio <- worldclim_country("CHL", var = "bio", path = "datos/_wc")
avance("  Recortando y alineando clima...")
bio <- terra::crop(bio, region)
names(bio) <- paste0("bio", 1:19)
bio <- terra::resample(bio, plantilla, method = metodo_30s)
avance("  Clima listo.")

# ----- Topografia -----
archivo_topo <- "datos/topo.tif"
if (!file.exists(archivo_topo)) {
  archivo_dem <- "datos/dem_fino.tif"
  if (!file.exists(archivo_dem)) {
    avance("[2/5][topo 1/6] Baldosas SRTM 90 m...")
    lons <- unique(c(seq(terra::xmin(region), terra::xmax(region), by = 5),
                     terra::xmax(region)))
    lats <- unique(c(seq(terra::ymin(region), terra::ymax(region), by = 5),
                     terra::ymax(region)))
    baldosas <- list()
    n_tiles <- length(lons) * length(lats)
    i_tile <- 0L
    for (lo in lons) {
      for (la in lats) {
        i_tile <- i_tile + 1L
        avance(paste0("  Baldosa SRTM ", i_tile, "/", n_tiles, " lon=", round(lo, 2), " lat=", round(la, 2)))
        b <- try(
          elevation_3s(lon = lo, lat = la, path = "datos/_srtm"),
          silent = TRUE
        )
        if (!inherits(b, "try-error") && !is.null(b)) {
          baldosas[[length(baldosas) + 1]] <- b
          avance("    ok")
        } else {
          avance("    sin baldosa (mar o error; se omite)")
        }
      }
    }
    if (length(baldosas) == 0) {
      stop("No se pudo descargar elevacion SRTM para este marco.")
    }
    dem <- terra::merge(terra::sprc(baldosas))
    dem <- terra::crop(dem, region)
    if (fact_topo > 1) {
      dem <- terra::aggregate(dem, fact = fact_topo, fun = "mean")
    }
    names(dem) <- "elev"
    terra::writeRaster(dem, archivo_dem, overwrite = TRUE)
  }
  dem <- terra::rast(archivo_dem)

  avance("[topo 2/6] Pendiente, rugosidad, orientacion...")
  pend <- terra::terrain(dem, v = "slope", unit = "degrees")
  rug <- terra::terrain(dem, v = "TRI")
  asp <- terra::terrain(dem, v = "aspect", unit = "radians")
  sur <- -cos(asp)
  sur <- terra::ifel(pend < 2, 0, sur)

  avance("[topo 3/6] Flujo y cauces...")
  fdir <- terra::terrain(dem, v = "flowdir")
  facc <- terra::flowAccumulation(fdir)
  cel_km2 <- terra::global(terra::cellSize(dem, unit = "km"), "mean", na.rm = TRUE)[1, 1]
  cauces <- terra::ifel(facc * cel_km2 >= area_cauce_km2, 1, NA)

  if (quebradas_como == "distancia") {
    avance("[topo 4/6] Distancia a quebradas...")
    res_m <- 90 * fact_topo
    cauces_utm <- terra::project(cauces, epsg_utm, res = res_m, method = "near")
    dist_utm <- terra::distance(cauces_utm)
    q <- terra::project(dist_utm, dem, method = "bilinear")
    q <- terra::mask(q, dem)
    nombre_q <- "dist_quebrada"
  } else {
    avance("[topo 4/6] Densidad de quebradas...")
    q <- terra::mask(terra::ifel(is.na(cauces), 0, 1), dem)
    nombre_q <- "dens_quebrada"
  }

  avance("[topo 5/6] Resumen al pixel del modelo...")
  topo_fina <- c(dem, pend, sur, rug, q)
  names(topo_fina) <- c("elev", "pendiente", "sur", "rugosidad", nombre_q)
  topo <- terra::resample(topo_fina, plantilla, method = "average")
  avance("[topo 6/6] Guardando topo...")
  terra::writeRaster(topo, archivo_topo, overwrite = TRUE)
} else {
  avance(paste("Reutilizando", archivo_topo))
}

topo <- terra::rast(archivo_topo)

# ----- Cobertura -----
avance("[3/5] Cobertura vegetal (WorldCover)...")
arb <- landcover(var = "trees", path = "datos/_lc")
mat <- landcover(var = "shrubs", path = "datos/_lc")
cob <- c(terra::crop(arb, region), terra::crop(mat, region))
cob <- terra::resample(cob, plantilla, method = metodo_30s)
names(cob) <- c("arboles", "matorral")

env_cand <- c(bio, topo, cob)

# ----- GEE: NDVI + SAVI -----
if (isTRUE(usar_gee_vegetacion)) {
  avance("[4/5] GEE: NDVI y SAVI...")
  veg <- tryCatch(
    descargar_ndvi_savi_gee(
      region = region,
      plantilla = plantilla,
      fecha_ini = gee_fecha_ini,
      fecha_fin = gee_fecha_fin,
      epsg_utm = epsg_utm,
      dir_salida = "datos/_gee"
    ),
    error = function(e) {
      avance(paste("GEE omitido:", conditionMessage(e)))
      NULL
    }
  )
  if (!is.null(veg)) {
    env_cand <- c(env_cand, veg$ndvi, veg$savi)
  }
}

# ----- Zenodo: CLSoilMaps (AOI) -----
if (isTRUE(usar_zenodo_suelo)) {
  avance("[5/5] Zenodo CLSoilMaps (recorte AOI)...")
  suelo <- procesar_clsoilmaps_aoi(
    region = region,
    plantilla = plantilla,
    profundidad = suelo_profundidad,
    atributos_fisicos = suelo_fisico,
    incluir_textura = suelo_textura_usda,
    dir_zenodo = "datos/_zenodo/CLSoilMaps",
    dir_suelo_out = "datos/suelo"
  )
  env_cand <- c(env_cand, suelo)
}

avance("Escribiendo stack de candidatas...")

salida <- "datos/variables/env_candidatas.tif"
terra::writeRaster(env_cand, salida, overwrite = TRUE)

avance("=====================================================")
avance("Descarga lista. Archivos en datos/")
avance(paste("Capas (", terra::nlyr(env_cand), "): ", paste(names(env_cand), collapse = ", ")))
avance(paste("Stack:", salida))
avance("Siguiente: scripts/02_variables.R")
avance("=====================================================")