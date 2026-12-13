# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#  CURSO SDM · SEMANAS 10 Y 11 · MAXENT Y RANDOM FOREST
#  Modelacion de la Distribucion de Especies (Geomatica II)
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#  Especie de la clase: Cryptocarya alba (peumo).
#  Requiere: datos/set_analisis.csv, datos/env_peumo_sel.tif (Sem 7)
#            resultados/bioclim_peumo.tif (Sem 8)
#            resultados/glm_peumo.tif, gam_peumo.tif (Sem 9)
#  Crea:     resultados/maxent_peumo.tif, rf_peumo.tif, sus .rds
#            y eval_modelos.csv (ahora con los cinco modelos)
#
#  COMO USAR ESTE SCRIPT
#   - 6 secciones; un comentario por seccion. La explicacion esta en el PPT.
#   - Plegar todas: Alt+O (Mac: Cmd+Option+O). Abrir: Shift+Alt+O.
#   - Correr la seccion donde esta el cursor: Ctrl+Alt+T (Mac: Cmd+Option+T).
#   - Correr todo el script: Ctrl+Alt+R. Las secciones van en orden.
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~


# 1. DATOS Y HERRAMIENTAS ==============================================
# Misma tabla y particion de siempre. idon() da la idoneidad de cualquiera de los dos modelos.
library(terra)
library(maxnet)        # Si falta: install.packages("maxnet")
library(randomForest)  # Si falta: install.packages("randomForest")

tabla <- read.csv("datos/set_analisis.csv")
env   <- rast("datos/env_peumo_sel.tif")
vars  <- names(env)
tabla <- tabla[complete.cases(tabla[, vars]), ]

train   <- tabla[tabla$particion == "train", ]
p_train <- train[train$pb == 1, ]
p_test  <- tabla[tabla$pb == 1 & tabla$particion == "test", ]
bg_test <- tabla[tabla$pb == 0 & tabla$particion == "test", ]
bg      <- tabla[tabla$pb == 0, ]
n_p     <- nrow(p_train)

idon <- function(modelo, nd) {
  if (inherits(modelo, "maxnet")) as.numeric(predict(modelo, nd, type = "cloglog"))
  else predict(modelo, nd, type = "prob")[, "1"]
}
curva <- function(modelo, v, n = 100) {
  nd <- data.frame(t(sapply(p_train[vars], median)))[rep(1, n), ]
  nd[[v]] <- seq(min(bg[[v]]), max(bg[[v]]), length.out = n)
  data.frame(x = nd[[v]], y = idon(modelo, nd))
}


# 2. MAXENT: FEATURES Y REGULARIZACION =================================
# classes = reglas (features) permitidas: l lineal, q cuadratica, h hinge. regmult = margen: mas alto, curvas mas simples.
f_mx <- maxnet.formula(train$pb, train[, vars], classes = "lqh")
mx1  <- maxnet(train$pb, train[, vars], f_mx, regmult = 1)
mx4  <- maxnet(train$pb, train[, vars], f_mx, regmult = 4)
c(regmult_1 = length(mx1$betas), regmult_4 = length(mx4$betas))   # reglas activas (coeficiente distinto de 0)

v1 <- vars[1]
plot(curva(mx1, v1), type = "l", lwd = 3, col = "grey40", ylim = c(0, 1),
     xlab = v1, ylab = "idoneidad (cloglog)", main = paste("MaxEnt con", v1))
lines(curva(mx4, v1), lwd = 3, col = "darkorange")
rug(p_train[[v1]], col = "grey40")
legend("topright", c("regmult = 1", "regmult = 4"), col = c("grey40", "darkorange"),
       lwd = 3, bty = "n")

mx_m <- mx1            # el modelo que sigue en el script


# 3. RANDOM FOREST BALANCEADO ==========================================
# Cada arbol usa tantas presencias como background (sampsize). Clasifica: pb como factor.
set.seed(2026)
rf_m <- randomForest(x = train[, vars], y = factor(train$pb), ntree = 500,
                     sampsize = c(n_p, n_p), replace = TRUE)
rf_m                   # OOB: mira la fila de presencias (1), no el error total


# 4. CURVAS E IMPORTANCIA ==============================================
# Curvas: igual que en la Sem 9. Importancia: 1 - cor(prediccion, prediccion con la variable barajada).
par(mfrow = c(2, ceiling(length(vars) / 2)))
for (v in vars) {
  plot(curva(mx_m, v), type = "l", lwd = 3, col = "forestgreen",
       ylim = c(0, 1), main = v, xlab = "", ylab = "idoneidad")
  lines(curva(rf_m, v), lwd = 3, col = "darkorange")
  rug(p_train[[v]], col = "grey40")
}
legend("topright", c("MaxEnt", "RF"), col = c("forestgreen", "darkorange"),
       lwd = 3, bty = "n")
par(mfrow = c(1, 1))

importancia <- function(modelo) {
  base <- idon(modelo, train[, vars])
  sapply(vars, function(v) {
    d <- train[, vars]
    d[[v]] <- sample(d[[v]])
    1 - cor(base, idon(modelo, d))
  })
}
set.seed(2026)
imp <- rbind(MaxEnt = importancia(mx_m), RF = importancia(rf_m))
round(imp, 2)
barplot(imp, beside = TRUE, las = 2, col = c("forestgreen", "darkorange"),
        ylab = "importancia (1 - cor)", legend.text = TRUE,
        args.legend = list(x = "topright", bty = "n"))


# 5. MAPAS: LOS CINCO MODELOS ==========================================
# El par de siempre: maxnet() y randomForest() ajustan; predict() aplica. RF puede tardar unos minutos.
mapa_mx <- predict(env, mx_m, type = "cloglog", na.rm = TRUE)
mapa_rf <- predict(env, rf_m, type = "prob", index = 2, na.rm = TRUE)

mapas <- c(rast("resultados/bioclim_peumo.tif"), rast("resultados/glm_peumo.tif"),
           rast("resultados/gam_peumo.tif"), mapa_mx, mapa_rf)
names(mapas) <- c("BIOCLIM", "GLM", "GAM", "MaxEnt", "RF")

verdes <- hcl.colors(50, "YlGn", rev = TRUE)
par(mfrow = c(2, 3))
for (i in 1:5) {
  plot(mapas[[i]], col = verdes, range = c(0, 1), legend = (i == 5),
       main = names(mapas)[i])
  points(p_test$lon, p_test$lat, pch = 16, cex = 0.8, col = "darkorange")
}
par(mfrow = c(1, 1))


# 6. EVALUACION Y GUARDAR ==============================================
# Misma regla P10 para los cinco. RF memoriza sus datos de train: ahi usamos sus votos OOB.
xy <- function(d) as.matrix(d[, c("lon", "lat")])
s_train <- extract(mapas, xy(p_train))
s_test  <- extract(mapas, xy(p_test))
s_bg    <- extract(mapas, xy(bg_test))
s_train$RF <- rf_m$votes[train$pb == 1, "1"]

evaluacion <- data.frame(modelo = names(mapas), umbral = NA,
                         omision_test = NA, mapa_apto = NA)
for (i in seq_along(names(mapas))) {
  u <- quantile(s_train[[i]], 0.10, na.rm = TRUE)
  evaluacion$umbral[i]       <- round(u, 3)
  evaluacion$omision_test[i] <- round(100 * mean(s_test[[i]] < u, na.rm = TRUE), 1)
  evaluacion$mapa_apto[i]    <- round(100 * mean(s_bg[[i]] >= u, na.rm = TRUE), 1)
}
evaluacion             # omision y mapa apto en %

writeRaster(mapa_mx, "resultados/maxent_peumo.tif", overwrite = TRUE)
writeRaster(mapa_rf, "resultados/rf_peumo.tif", overwrite = TRUE)
saveRDS(mx_m, "resultados/maxent_peumo.rds")   # para proyectar en la Sem 14
saveRDS(rf_m, "resultados/rf_peumo.rds")
write.csv(evaluacion, "resultados/eval_modelos.csv", row.names = FALSE)


# ENTREGA 4 · MAXENT Y RANDOM FOREST (12 %) ============================
# Quarto (.qmd) renderizado con TU especie, desde tus archivos de la Eval. 1
# y tus modelos de las Semanas 8 y 9.
#
# DEBE INCLUIR
#  1. MaxEnt con regmult 1 y 4 (Seccion 2): reglas activas y curva.
#     Una frase: con cual te quedas y por que? Si eliges 4, cambia la linea
#     de mx_m.
#  2. RF balanceado y su salida OOB (Seccion 3): % de presencias reconocidas.
#  3. Figura MaxEnt vs RF (Seccion 4) y esta tabla:
#       variable | hipotesis (Entrega 2) | MaxEnt | RF   (sube, baja, optimo o plana)
#  4. Grafico de importancia (Seccion 4). Una frase: coinciden los dos modelos
#     en las variables que mas pesan?
#  5. Los cinco mapas con tus presencias de test (Seccion 5).
#  6. Tabla de evaluacion (Seccion 6) y 3-4 frases: que modelo elegirias hoy
#     y por que? Considera omision Y mapa apto, no solo una.
#
# RUBRICA (12 pts)
#  MaxEnt: comparacion de regmult y eleccion justificada ............ 2
#  RF balanceado y lectura de la salida OOB ......................... 2
#  Curvas + tabla de formas, interpretadas con tu especie ........... 3
#  Importancia de variables interpretada ............................ 1
#  Cinco mapas claros, rotulados y con presencias de test ........... 2
#  Evaluacion con la misma regla y eleccion justificada ............. 2
#  Requisito: el .qmd renderiza desde cero (Session > Restart R y Render).


# ADAPTAR EL SCRIPT A TU ESPECIE =======================================
# Solo hay que cambiar estas lineas (el resto corre igual para cualquier especie):
#
#  Linea 26   read.csv("datos/set_analisis.csv")
#             -> tu tabla de la Evaluacion 1.
#  Linea 27   rast("datos/env_peumo_sel.tif")
#             -> tu raster de variables seleccionadas (Semana 6).
#  Linea 51   classes = "lqh"
#             -> con menos de 15 presencias usa classes = "lq".
#  Linea 56   v1 <- vars[1]
#             -> la variable que quieras mirar en la Seccion 2.
#  Lineas 109 y 110  rast("resultados/bioclim_peumo.tif") y los otros dos
#             -> tus mapas BIOCLIM, GLM y GAM.
#  Lineas 141 a 144  maxent_peumo / rf_peumo
#             -> cambia "peumo" por el nombre de tu especie, para no
#                sobrescribir los archivos de la clase.
#
# No cambies: sampsize (Seccion 3), los votos OOB ni el umbral 0.10
# (Seccion 6): son la misma regla para todos y permiten comparar.
