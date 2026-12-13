# 05_validacion_ensamble.R
# Entrega 5 — validación con test, umbral P10, ensamble y desacuerdo.
# Entrada:  test + predicciones + modelos
# Salida:   resultados/tablas/validacion.csv
#           resultados/mapas/mapa_final.tif
#           resultados/mapas/mapa_apto.tif
#           resultados/mapas/desacuerdo.tif

source("scripts/00_paquetes.R")

test <- readr::read_csv("datos/presencias/test.csv", show_col_types = FALSE)
mods <- readRDS("resultados/modelos/modelos.rds")

pred_max <- terra::rast("resultados/mapas/pred_maxent.tif")
pred_glm <- terra::rast("resultados/mapas/pred_glm.tif")
pred_rf  <- terra::rast("resultados/mapas/pred_rf.tif")

coords_test <- as.matrix(test[, c("longitude", "latitude")])

# Umbral P10: percentil 10 de la idoneidad en presencias de TRAIN
train <- readr::read_csv("datos/presencias/train.csv", show_col_types = FALSE)
coords_train <- as.matrix(train[, c("longitude", "latitude")])

extraer_vals <- function(r, xy) {
  v <- terra::extract(r, xy)
  v[[ncol(v)]]
}

p10_de <- function(r, xy) {
  vals <- extraer_vals(r, xy)
  vals <- vals[!is.na(vals)]
  as.numeric(stats::quantile(vals, 0.10, na.rm = TRUE))
}

metricas_una <- function(nombre, r, xy_test, xy_train) {
  thr <- p10_de(r, xy_train)
  suit_test <- extraer_vals(r, xy_test)
  # Sensibilidad en test (presencias)
  sens <- mean(suit_test >= thr, na.rm = TRUE)

  # Pseudo-especificidad: usa background como "ausencias" (limitación a discutir)
  bg <- readr::read_csv("datos/presencias/background.csv", show_col_types = FALSE)
  xy_bg <- as.matrix(bg[, c("longitude", "latitude")])
  suit_bg <- extraer_vals(r, xy_bg)
  esp <- mean(suit_bg < thr, na.rm = TRUE)

  # AUC aproximado con PresenceAbsence (presencias test + muestra de background)
  n_bg <- min(length(suit_bg), 5 * length(suit_test))
  set.seed(123)
  bg_s <- sample(suit_bg[!is.na(suit_bg)], n_bg)
  df_pa <- data.frame(
    ID = seq_len(length(suit_test) + n_bg),
    obs = c(rep(1, length(suit_test)), rep(0, n_bg)),
    pred = c(suit_test, bg_s)
  )
  df_pa <- df_pa[stats::complete.cases(df_pa), ]
  auc <- as.numeric(unlist(PresenceAbsence::auc(df_pa, st.dev = FALSE))[1])
  tss <- sens + esp - 1

  data.frame(
    modelo = nombre,
    umbral_p10 = thr,
    AUC = auc,
    sensibilidad = sens,
    especificidad = esp,
    TSS = tss
  )
}

tabla <- rbind(
  metricas_una("maxent", pred_max, coords_test, coords_train),
  metricas_una("glm",    pred_glm, coords_test, coords_train),
  metricas_una("rf",     pred_rf,  coords_test, coords_train)
)
readr::write_csv(tabla, "resultados/tablas/validacion.csv")
print(tabla)

# Ensamble: media de las tres predicciones (ajusta pesos si tu entrega lo pide)
ensamble <- (pred_max + pred_glm + pred_rf) / 3
names(ensamble) <- "ensamble"
terra::writeRaster(ensamble, "resultados/mapas/mapa_final.tif", overwrite = TRUE)

# Mapa apto con umbral P10 del ensamble
thr_ens <- p10_de(ensamble, coords_train)
apto <- ensamble >= thr_ens
terra::writeRaster(apto, "resultados/mapas/mapa_apto.tif", overwrite = TRUE)

# Desacuerdo: desviación estándar entre modelos
stack_preds <- c(pred_max, pred_glm, pred_rf)
desacuerdo <- terra::app(stack_preds, fun = sd, na.rm = TRUE)
terra::writeRaster(desacuerdo, "resultados/mapas/desacuerdo.tif", overwrite = TRUE)

# Elección del modelo final: documenta en el informe (métricas + ecología)
mejor <- tabla$modelo[which.max(tabla$TSS)]
message("Según TSS, el mejor individual es: ", mejor)
message("Mapa final del entregable = ensamble (cambia aquí si eliges uno solo).")
message("Umbral P10 ensamble: ", thr_ens)
