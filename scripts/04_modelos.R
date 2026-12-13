# 04_modelos.R
# Entregas 3 y 4 — al menos 3 modelos de familias distintas.
# Entrada:  train / background + variables
# Salida:   resultados/tablas/metricas_modelos.csv (parcial; validación formal en 05)
#           resultados/mapas/pred_*.tif
#           resultados/figuras/curvas_respuesta.png

source("scripts/00_paquetes.R")

dir.create("resultados/mapas", recursive = TRUE, showWarnings = FALSE)
dir.create("resultados/tablas", recursive = TRUE, showWarnings = FALSE)
dir.create("resultados/figuras", recursive = TRUE, showWarnings = FALSE)

train <- readr::read_csv("datos/presencias/train.csv", show_col_types = FALSE)
bg    <- readr::read_csv("datos/presencias/background.csv", show_col_types = FALSE)

stack_path <- "datos/variables/stack_analisis.tif"
if (!file.exists(stack_path)) stop("Falta ", stack_path, ". Corre scripts/02_variables.R")
vars <- terra::rast(stack_path)
names(vars) <- make.names(names(vars), unique = TRUE)

# Extraer valores ambientales
coords_p <- as.matrix(train[, c("longitude", "latitude")])
coords_a <- as.matrix(bg[, c("longitude", "latitude")])
env_p <- terra::extract(vars, coords_p)
env_a <- terra::extract(vars, coords_a)
if ("ID" %in% names(env_p)) env_p$ID <- NULL
if ("ID" %in% names(env_a)) env_a$ID <- NULL

dat <- rbind(
  data.frame(pa = 1, env_p),
  data.frame(pa = 0, env_a)
)
dat <- dat[stats::complete.cases(dat), ]
predictors <- setdiff(names(dat), "pa")

message("Filas para modelar: ", nrow(dat), " | Predictores: ", paste(predictors, collapse = ", "))

# --- Modelo 1: MaxEnt / maxnet (familia de máxima entropía) ---
# Ajusta features/regularización a tu Entrega 3–4
x_max <- as.matrix(dat[, predictors])
mod_maxnet <- maxnet::maxnet(
  p = dat$pa,
  data = data.frame(x_max),
  f = maxnet::maxnet.formula(dat$pa, data.frame(x_max), classes = "lq")
)

# --- Modelo 2: GLM binomial ---
f_glm <- as.formula(paste("pa ~", paste(predictors, collapse = " + ")))
mod_glm <- glm(f_glm, data = dat, family = binomial())

# --- Modelo 3: Random Forest ---
mod_rf <- randomForest::randomForest(
  x = dat[, predictors, drop = FALSE],
  y = factor(dat$pa),
  ntree = 500,
  importance = TRUE
)

# Predicciones espaciales (probabilidad / suitability)
pred_max <- terra::predict(vars, mod_maxnet, type = "cloglog", na.rm = TRUE)
pred_glm <- terra::predict(vars, mod_glm, type = "response", na.rm = TRUE)

# RF: probabilidad de clase "1"
pred_rf <- terra::predict(
  vars, mod_rf,
  type = "prob", index = 2, na.rm = TRUE
)

terra::writeRaster(pred_max, "resultados/mapas/pred_maxent.tif", overwrite = TRUE)
terra::writeRaster(pred_glm, "resultados/mapas/pred_glm.tif", overwrite = TRUE)
terra::writeRaster(pred_rf,  "resultados/mapas/pred_rf.tif",  overwrite = TRUE)

# Guardar objetos de modelo para validación
dir.create("resultados/modelos", recursive = TRUE, showWarnings = FALSE)
saveRDS(list(maxnet = mod_maxnet, glm = mod_glm, rf = mod_rf,
             predictors = predictors),
        "resultados/modelos/modelos.rds")

message("Listo: predicciones y modelos guardados.")
message("Agrega curvas de respuesta y compáralas con tus hipótesis ecológicas.")
