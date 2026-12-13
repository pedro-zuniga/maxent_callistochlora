# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#  CURSO SDM · SEMANAS 12 A 14 · VALIDACION, ENSAMBLE Y PROYECCION
#  Modelacion de la Distribucion de Especies (Geomatica II)
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#  Especie de la clase: Cryptocarya alba (peumo).
#  Requiere: datos/set_analisis.csv, datos/env_peumo_sel.tif (Sem 7)
#            los 5 mapas .tif y los .rds de resultados/ (Sem 8 a 11)
#            datos/env_peumo_2070.tif (solo Seccion 5; ver abajo)
#  Crea:     resultados/ensamble_peumo.tif, desacuerdo_peumo.tif,
#            apto_peumo.tif y validacion.csv
#
#  COMO USAR ESTE SCRIPT
#   - 5 secciones; un comentario por seccion. La explicacion esta en el PPT.
#   - Plegar todas: Alt+O (Mac: Cmd+Option+O). Abrir: Shift+Alt+O.
#   - Correr la seccion donde esta el cursor: Ctrl+Alt+T (Mac: Cmd+Option+T).
#   - No se reajusta ningun modelo: todo parte de los archivos guardados.
#
#  ANTES DE LA CLASE (una sola vez, solo para la Seccion 5)
#   - Correr SDM_Preparar_Clima_Futuro.R: crea datos/env_peumo_2070.tif.
#     Necesita internet y el paquete geodata; puede tardar varios minutos.
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~


# 1. DATOS Y PUNTAJES ==================================================
# Puntaje de cada modelo en las presencias y el background. En train, RF usa sus votos OOB.
library(terra)
library(randomForest)

tabla <- read.csv("datos/set_analisis.csv")
env   <- rast("datos/env_peumo_sel.tif")
vars  <- names(env)
tabla <- tabla[complete.cases(tabla[, vars]), ]

train   <- tabla[tabla$particion == "train", ]
p_train <- train[train$pb == 1, ]
p_test  <- tabla[tabla$pb == 1 & tabla$particion == "test", ]
bg_test <- tabla[tabla$pb == 0 & tabla$particion == "test", ]

modelos <- c("BIOCLIM", "GLM", "GAM", "MaxEnt", "RF")
mapas <- rast(paste0("resultados/", c("bioclim", "glm", "gam", "maxent", "rf"), "_peumo.tif"))
names(mapas) <- modelos
rf_m <- readRDS("resultados/rf_peumo.rds")

xy   <- function(d) as.matrix(d[, c("lon", "lat")])
p_tr <- extract(mapas, xy(p_train))
p_te <- extract(mapas, xy(p_test))
a_te <- extract(mapas, xy(bg_test))
a_tr <- extract(mapas, xy(train[train$pb == 0, ]))
p_tr$RF <- rf_m$votes[train$pb == 1, "1"]
a_tr$RF <- rf_m$votes[train$pb == 0, "1"]


# 2. VALIDACION: AUC Y TSS =============================================
# AUC: que tan bien ordena los lugares. TSS: aciertos con el umbral P10 de siempre.
auc <- function(p, a) {
  p <- na.omit(p); a <- na.omit(a)
  mean(outer(p, a, ">")) + 0.5 * mean(outer(p, a, "=="))
}
validar <- function(m) {
  u     <- quantile(p_tr[[m]], 0.10, na.rm = TRUE, names = FALSE)
  sens  <- mean(p_te[[m]] >= u, na.rm = TRUE)     # = 1 - omision
  espec <- mean(a_te[[m]] <  u, na.rm = TRUE)     # = 1 - mapa apto
  data.frame(modelo = m, AUC = auc(p_te[[m]], a_te[[m]]), umbral = u,
             sens = sens, espec = espec, TSS = sens + espec - 1)
}

colores <- c("grey55", "steelblue", "purple4", "forestgreen", "darkorange")
us <- seq(0, 1, 0.005)
plot(0:1, 0:1, type = "n", main = "Curvas ROC (datos de test)",
     xlab = "1 - especificidad", ylab = "sensibilidad")
abline(0, 1, lty = 2, col = "grey60")
for (i in seq_along(modelos)) {
  m <- modelos[i]
  lines(sapply(us, function(u) mean(a_te[[m]] >= u, na.rm = TRUE)),
        sapply(us, function(u) mean(p_te[[m]] >= u, na.rm = TRUE)),
        lwd = 3, col = colores[i])
}
legend("bottomright", modelos, col = colores, lwd = 3, bty = "n")

validacion <- do.call(rbind, lapply(modelos, validar))
print(validacion, digits = 3)

u_rf <- validacion$umbral[validacion$modelo == "RF"]    # matriz de aciertos del RF
c(aciertos = sum(p_te$RF >= u_rf, na.rm = TRUE), omitidas = sum(p_te$RF < u_rf, na.rm = TRUE),
  bg_apto = sum(a_te$RF >= u_rf, na.rm = TRUE), bg_no_apto = sum(a_te$RF < u_rf, na.rm = TRUE))


# 3. ENSAMBLE Y DESACUERDO =============================================
# Ensamble = promedio celda a celda de los 4 mejores modelos. Desacuerdo = su desviacion estandar.
entran     <- c("GLM", "GAM", "MaxEnt", "RF")
ens        <- mean(mapas[[entran]])                  # promedio simple
desacuerdo <- app(mapas[[entran]], "sd")

w        <- sapply(entran, function(m) auc(p_tr[[m]], a_tr[[m]]))   # opcion: pesos = AUC de train
ens_pond <- weighted.mean(mapas[[entran]], w)        # promedio ponderado
global(abs(ens - ens_pond), "max", na.rm = TRUE)     # cuanto cambia al ponderar

par(mfrow = c(1, 2))
plot(ens, col = hcl.colors(50, "YlGn", rev = TRUE), range = c(0, 1), main = "Ensamble")
plot(desacuerdo, col = hcl.colors(50, "YlOrRd", rev = TRUE), main = "Desacuerdo (sd)")
par(mfrow = c(1, 1))

p_tr$Ensamble <- rowMeans(p_tr[entran])
p_te$Ensamble <- rowMeans(p_te[entran])
a_te$Ensamble <- rowMeans(a_te[entran])
pond <- function(d) as.vector(as.matrix(d[entran]) %*% w) / sum(w)   # puntaje ponderado
p_tr$Ponderado <- pond(p_tr)
p_te$Ponderado <- pond(p_te)
a_te$Ponderado <- pond(a_te)
validacion <- rbind(validacion, validar("Ensamble"), validar("Ponderado"))
print(validacion, digits = 3)


# 4. MAPA FINAL Y GUARDAR ==============================================
# Habitat apto = ensamble sobre su umbral P10.
u_ens <- validacion$umbral[validacion$modelo == "Ensamble"]
apto  <- ens >= u_ens
plot(apto, col = c("grey90", "forestgreen"), type = "classes",
     levels = c("No apto", "Apto"), main = "Ensamble: habitat apto")
points(p_test$lon, p_test$lat, pch = 16, cex = 0.7, col = "darkorange")
global(apto, "mean", na.rm = TRUE)               # fraccion del marco que queda apta

writeRaster(ens, "resultados/ensamble_peumo.tif", overwrite = TRUE)
writeRaster(desacuerdo, "resultados/desacuerdo_peumo.tif", overwrite = TRUE)
writeRaster(apto, "resultados/apto_peumo.tif", overwrite = TRUE)
write.csv(validacion, "resultados/validacion.csv", row.names = FALSE)


# 5. PROYECCION AL FUTURO (DEMO; NO VA EN LA ENTREGA) ==================
# Los mismos modelos con el clima 2061-2080 (SSP2-4.5). Lo no climatico queda igual.
library(mgcv)
library(maxnet)
env_fut <- rast("datos/env_peumo_2070.tif")[[vars]]

futuro <- c(predict(env_fut, readRDS("resultados/glm_peumo.rds"), type = "response", na.rm = TRUE),
            predict(env_fut, readRDS("resultados/gam_peumo.rds"), type = "response", na.rm = TRUE),
            predict(env_fut, readRDS("resultados/maxent_peumo.rds"), type = "cloglog", na.rm = TRUE),
            predict(env_fut, rf_m, type = "prob", index = 2, na.rm = TRUE))
cambio <- (mean(futuro) >= u_ens) * 2 + apto     # 0 no apto, 1 se pierde, 2 se gana, 3 estable
freq(cambio)

rango <- sapply(train[vars], range)              # lo que el modelo conoce
fuera <- sum(rast(lapply(vars, function(v) env_fut[[v]] < rango[1, v] | env_fut[[v]] > rango[2, v])))

par(mfrow = c(1, 2))
plot(cambio, col = c("grey90", "firebrick", "steelblue", "forestgreen"), type = "classes",
     levels = c("No apto", "Se pierde", "Se gana", "Estable"), main = "Cambio al 2061-2080")
plot(fuera, col = hcl.colors(50, "Reds", rev = TRUE), type = "continuous",
     main = "Variables fuera de rango")
par(mfrow = c(1, 1))


# ENTREGA 5 · VALIDACION Y ENSAMBLE (20 %) =============================
# Quarto (.qmd) renderizado con TU especie, desde tus mapas de la Entrega 4.
# La proyeccion (Seccion 5) NO se pide.
#
# DEBE INCLUIR
#  1. Curvas ROC y tabla validacion con los dos ensambles (Secciones 2 y 3).
#     3-4 frases: que modelo valida mejor? mejora el ensamble? y ponderar?
#  2. Mapas de ensamble y desacuerdo (Seccion 3). Donde no coinciden los
#     modelos y por que crees que pasa?
#  3. Mapa final con tus presencias de test (Seccion 4) y una conclusion:
#     te quedas con el ensamble o con un modelo individual?
#
# RUBRICA (20 pts)
#  ROC y tabla de validacion, bien leidas ............................ 7
#  Ensamble y desacuerdo, interpretados con tu especie ............... 7
#  Mapa final y conclusion justificada ............................... 6
#  Requisito: el .qmd renderiza desde cero (Session > Restart R y Render).


# ADAPTAR EL SCRIPT A TU ESPECIE =======================================
# Solo hay que cambiar estas lineas:
#
#  Linea 29   read.csv("datos/set_analisis.csv")  -> tu tabla de la Evaluacion 1
#  Linea 30   rast("datos/env_peumo_sel.tif")     -> tu raster de variables
#  Linea 40   "_peumo.tif"                        -> el nombre de tus mapas
#  Linea 42   readRDS("resultados/rf_peumo.rds")  -> tu Random Forest
#  Linea 90   entran <- c(...)                    -> los modelos que justifiques
#                                                      incluir (minimo dos)
#  Lineas 123 a 126   "_peumo" al guardar           -> el nombre de tu especie
#
# No cambies el umbral P10 ni los votos OOB: son la misma regla para todos.
