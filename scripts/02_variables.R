# 02_variables.R
# Entrega 2 — colinealidad sobre TODAS las candidatas (aún sin filtrar).
# Entrada:  datos/variables/env_candidatas.tif (salida de descargar_ambiente.R)
# Salida:   datos/variables/stack_candidatas.tif
#           resultados/tablas/colinealidad.csv
#           resultados/tablas/marco_estudio.csv
#           resultados/figuras/mapas_variables.png
#
# No escribe stack_analisis.tif: ese archivo es el SET FINAL, después
# de elegir capas (ecologia + |r|). Mientras tanto no corras 03–06.

source("scripts/00_paquetes.R")
source("scripts/config_marco.R")

region_estudio <- region_marco
umbral_colin <- 0.7

dir.create("datos/variables", recursive = TRUE, showWarnings = FALSE)
dir.create("resultados/tablas", recursive = TRUE, showWarnings = FALSE)
dir.create("resultados/figuras", recursive = TRUE, showWarnings = FALSE)

archivo_candidatas <- "datos/variables/env_candidatas.tif"
if (file.exists(archivo_candidatas)) {
  vars <- terra::rast(archivo_candidatas)
  message("Variables leidas: ", archivo_candidatas)
} else {
  tifs <- list.files("datos/variables", pattern = "\\.tif$", full.names = TRUE)
  tifs <- tifs[basename(tifs) != "stack_analisis.tif"]
  if (length(tifs) == 0) {
    stop(
      "No hay rasters en datos/variables/.\n",
      "Corre scripts/descargar_ambiente.R o coloca capas .tif alineadas.\n",
      "Marco esperado: sur Atacama – norte Los Lagos (ver 01_presencias.R)."
    )
  }
  vars <- terra::rast(tifs)
}

message(
  "Recorte al polígono de estudio: lon [", lon_min, ", ", lon_max,
  "], lat [", lat_min, ", ", lat_max, "]"
)
vars <- terra::crop(vars, region_estudio)
na_en_alguna <- terra::app(vars, fun = function(x) as.numeric(any(is.na(x))))
vars <- terra::mask(vars, na_en_alguna, maskvalues = 1)

if (terra::ncell(vars) == 0 || all(is.na(terra::values(vars[[1]])))) {
  stop(
    "Tras recortar al polígono no quedan celdas validas.\n",
    "Revisa que descargar_ambiente.R use el mismo marco o vuelve a descargar."
  )
}

readr::write_csv(
  data.frame(
    lon_min = lon_min,
    lon_max = lon_max,
    lat_min = lat_min,
    lat_max = lat_max,
    descripcion = marco_descripcion
  ),
  "resultados/tablas/marco_estudio.csv"
)

pres_path <- "datos/presencias/presencias_limpias.csv"
if (file.exists(pres_path)) {
  pres <- readr::read_csv(pres_path, show_col_types = FALSE)
  fuera <- pres |>
    dplyr::filter(
      is.na(longitude) | is.na(latitude) |
        longitude < lon_min | longitude > lon_max |
        latitude < lat_min | latitude > lat_max
    )
  if (nrow(fuera) > 0) {
    warning(
      nrow(fuera), " presencia(s) fuera del polígono en presencias_limpias.csv; ",
      "revisa 01_presencias.R."
    )
  } else {
    message("Presencias limpias: todas dentro del polígono de estudio.")
  }
}

message("Capas: ", terra::nlyr(vars), " — ", paste(names(vars), collapse = ", "))
message("Celdas en marco: ", format(terra::ncell(vars), big.mark = "."))

# Muestreo dentro del marco (ambiente disponible del polígono)
set.seed(123)
n_muestra <- min(5000L, terra::ncell(vars))
muestra <- terra::spatSample(
  vars, size = n_muestra,
  method = "random", na.rm = TRUE, as.df = TRUE
)
cor_mat <- stats::cor(muestra, use = "pairwise.complete.obs")
cor_df <- as.data.frame(as.table(cor_mat))
names(cor_df) <- c("var1", "var2", "correlacion")
readr::write_csv(cor_df, "resultados/tablas/colinealidad.csv")

pares_altos <- cor_df |>
  dplyr::filter(var1 != var2, abs(correlacion) > umbral_colin) |>
  dplyr::arrange(dplyr::desc(abs(correlacion)))
if (nrow(pares_altos) > 0) {
  message("Pares con |r| > ", umbral_colin, ": ", nrow(pares_altos),
          " (ver colinealidad.csv)")
} else {
  message("Ningun par supera |r| > ", umbral_colin, " en la muestra.")
}

terra::writeRaster(
  vars,
  "datos/variables/stack_candidatas.tif",
  overwrite = TRUE
)

# Mapa rapido: hasta tres capas + borde del polígono
capas_mapa <- intersect(c("bio1", "bio12", "elev"), names(vars))
if (length(capas_mapa) == 0) {
  capas_mapa <- names(vars)[seq_len(min(3L, terra::nlyr(vars)))]
} else {
  capas_mapa <- capas_mapa[seq_len(min(3L, length(capas_mapa)))]
}
png("resultados/figuras/mapas_variables.png", width = 1400, height = 500, res = 120)
terra::plot(vars[[capas_mapa]], nc = length(capas_mapa))
dev.off()

message("Listo: candidatas alineadas + colinealidad (todavía SIN filtrar).")
message("Archivo: datos/variables/stack_candidatas.tif")
message("Revisa pares |r| > ", umbral_colin, " y elige el set final.")
message("Cuando filtres, guarda ese subset como datos/variables/stack_analisis.tif")
message("y recién ahí corre scripts/03_set_analisis.R.")