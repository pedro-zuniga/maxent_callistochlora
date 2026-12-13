# CLSoilMaps (Zenodo 7464210) — descarga selectiva y recorte al AOI

if (!exists("avance", mode = "function")) {
  source("scripts/lib/progreso.R")
}

ZENODO_CLSOIL_ID <- "7464210"

zenodo_url_descarga <- function(record_id, filename) {
  paste0(
    "https://zenodo.org/records/", record_id,
    "/files/", utils::URLencode(filename, reserved = TRUE),
    "?download=1"
  )
}

zip_es_valido <- function(path) {
  if (!file.exists(path) || is.na(file.info(path)$size) || file.info(path)$size < 1000) {
    return(FALSE)
  }
  if (!requireNamespace("zip", quietly = TRUE)) {
    install.packages("zip", dependencies = TRUE, repos = "https://cloud.r-project.org")
  }
  ok <- tryCatch({
    zip::zip_list(path)
    TRUE
  }, error = function(e) FALSE)
  ok
}

descargar_zenodo_si_falta <- function(filename, dir_dest) {
  dir.create(dir_dest, recursive = TRUE, showWarnings = FALSE)
  dest <- file.path(dir_dest, filename)
  if (file.exists(dest)) {
    if (zip_es_valido(dest)) {
      avance(paste("Zenodo: ya existe, se reutiliza", dest))
      return(dest)
    }
    avance(paste("Zenodo: ZIP incompleto o corrupto; se vuelve a bajar —", dest))
    unlink(dest)
  }
  url <- zenodo_url_descarga(ZENODO_CLSOIL_ID, filename)
  descargar_con_progreso(url, dest)
}

listar_tifs_en_zip <- function(zip_path) {
  if (!requireNamespace("zip", quietly = TRUE)) {
    install.packages("zip", dependencies = TRUE)
  }
  entries <- zip::zip_list(zip_path)
  entries$filename[grepl("\\.tif$", entries$filename, ignore.case = TRUE)]
}

extraer_capas_zip <- function(zip_path, patrones, dir_extract) {
  if (!requireNamespace("zip", quietly = TRUE)) {
    install.packages("zip", dependencies = TRUE)
  }
  todos <- listar_tifs_en_zip(zip_path)
  elegidos <- unique(unlist(lapply(patrones, function(p) {
    grep(p, todos, value = TRUE, ignore.case = TRUE)
  })))
  if (length(elegidos) == 0) {
    stop(
      "En ", basename(zip_path), " no hay capas que coincidan con: ",
      paste(patrones, collapse = ", ")
    )
  }
  dir.create(dir_extract, recursive = TRUE, showWarnings = FALSE)
  avance(paste("Zenodo: extrayendo", length(elegidos), "GeoTIFF de", basename(zip_path)))
  zip::unzip(zip_path, files = elegidos, exdir = dir_extract)
  file.path(dir_extract, elegidos)
}

alinear_suelo_plantilla <- function(r, plantilla, nombre) {
  r <- terra::crop(r, terra::ext(plantilla))
  if (!terra::same.crs(r, plantilla)) {
    r <- terra::project(r, plantilla, method = "bilinear")
  } else {
    r <- terra::resample(r, plantilla, method = "bilinear")
  }
  names(r) <- nombre
  r
}

procesar_clsoilmaps_aoi <- function(region,
                                    plantilla,
                                    profundidad = "0-5cm",
                                    atributos_fisicos = c("Clay", "Sand", "Bulkd"),
                                    incluir_textura = TRUE,
                                    dir_zenodo = "datos/_zenodo/CLSoilMaps",
                                    dir_suelo_out = "datos/suelo") {
  dir.create(dir_suelo_out, recursive = TRUE, showWarnings = FALSE)
  capas <- list()

  if (length(atributos_fisicos) > 0) {
    zip_fis <- descargar_zenodo_si_falta("SoilMaps_MEAN.zip", dir_zenodo)
    patrones_fis <- paste0("\\.", profundidad, "\\.tif$")
    patrones_fis <- c(
      paste0("(", paste(atributos_fisicos, collapse = "|"), ")", patrones_fis)
    )
    paths <- extraer_capas_zip(
      zip_fis,
      patrones_fis,
      file.path(dir_zenodo, "extract_SoilMaps_MEAN")
    )
    for (p in paths) {
      base <- basename(p)
      attr <- sub(paste0("\\.", profundidad, "\\.tif$"), "", base, ignore.case = TRUE)
      nom <- paste0(tolower(attr), "_", profundidad)
      r <- terra::rast(p)
      r <- terra::crop(r, region)
      r <- alinear_suelo_plantilla(r, plantilla, nom)
      out_path <- file.path(dir_suelo_out, paste0(nom, ".tif"))
      terra::writeRaster(r, out_path, overwrite = TRUE)
      capas[[nom]] <- r
    }
  }

  if (isTRUE(incluir_textura)) {
    zip_tex <- descargar_zenodo_si_falta("Textural_Classes.zip", dir_zenodo)
    paths <- extraer_capas_zip(
      zip_tex,
      paste0("Tex_Class\\.", profundidad, "\\.tif$"),
      file.path(dir_zenodo, "extract_Textural")
    )
    r <- terra::rast(paths[1])
    r <- terra::crop(r, region)
    nom <- paste0("tex_class_", profundidad)
    r <- terra::crop(r, terra::ext(plantilla))
    if (!terra::same.crs(r, plantilla)) {
      r <- terra::project(r, plantilla, method = "near")
    } else {
      r <- terra::resample(r, plantilla, method = "near")
    }
    names(r) <- nom
    out_path <- file.path(dir_suelo_out, paste0(nom, ".tif"))
    terra::writeRaster(r, out_path, overwrite = TRUE)
    capas[[nom]] <- r
  }

  if (length(capas) == 0) {
    stop("No se generaron capas de suelo.")
  }
  terra::rast(capas)
}