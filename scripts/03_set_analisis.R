# 03_set_analisis.R
# Evaluación 1 — área de estudio, background y partición train/test.
# Entrada:  datos/presencias/presencias_limpias.csv
#           datos/variables/stack_analisis.tif (o rasters en datos/variables/)
# Salida:   datos/presencias/train.csv
#           datos/presencias/test.csv
#           datos/presencias/background.csv

source("scripts/00_paquetes.R")

pres_path <- "datos/presencias/presencias_limpias.csv"
if (!file.exists(pres_path)) {
  stop("Corre primero scripts/01_presencias.R. Falta: ", pres_path)
}

pres <- readr::read_csv(pres_path, show_col_types = FALSE)

stack_path <- "datos/variables/stack_analisis.tif"
if (file.exists(stack_path)) {
  vars <- terra::rast(stack_path)
} else {
  tifs <- list.files("datos/variables", pattern = "\\.tif$", full.names = TRUE)
  if (length(tifs) == 0) stop("Faltan variables en datos/variables/.")
  vars <- terra::rast(tifs)
}

# Partición 70/30 (ajusta a tu Entrega)
set.seed(123)
n <- nrow(pres)
idx_train <- sample.int(n, size = floor(0.7 * n))
train <- pres[idx_train, ]
test  <- pres[-idx_train, ]

# Background / pseudo-ausencias (ajusta n y método al de tu entrega)
n_bg <- max(1000, 10 * nrow(train))
bg_xy <- terra::spatSample(vars[[1]], size = n_bg, method = "random",
                           na.rm = TRUE, xy = TRUE, values = FALSE)
background <- data.frame(
  longitude = bg_xy[, 1],
  latitude  = bg_xy[, 2]
)

readr::write_csv(train, "datos/presencias/train.csv")
readr::write_csv(test, "datos/presencias/test.csv")
readr::write_csv(background, "datos/presencias/background.csv")

message("Train: ", nrow(train), " | Test: ", nrow(test), " | Background: ", nrow(background))
message("Justifica en el informe el área de estudio y el diseño de background.")
