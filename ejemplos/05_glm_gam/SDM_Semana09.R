# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#  CURSO SDM · SEMANA 9 · REGRESION: GLM Y GAM
#  Modelacion de la Distribucion de Especies (Geomatica II)
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#  Especie de la clase: Cryptocarya alba (peumo).
#  Requiere: datos/set_analisis.csv, datos/env_peumo_sel.tif (Sem 7)
#            resultados/bioclim_peumo.tif (Sem 8)
#  Crea:     resultados/glm_peumo.tif, gam_peumo.tif, .rds y eval_modelos.csv
#
#  COMO USAR ESTE SCRIPT (nuevo formato desde la Semana 9)
#   - 6 secciones; un comentario por seccion. La explicacion esta en el PPT.
#   - Plegar todas: Alt+O (Mac: Cmd+Option+O). Abrir: Shift+Alt+O.
#   - Correr la seccion donde esta el cursor: Ctrl+Alt+T (Mac: Cmd+Option+T).
#   - Correr todo el script: Ctrl+Alt+R. Las secciones van en orden.
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~


# 1. DATOS Y PESOS =========================================================
# Misma tabla y particion de la Sem 8; el background ahora SI entra al modelo.
library(terra)
library(mgcv)          # GAM. Si falta: install.packages("mgcv")

tabla <- read.csv("datos/set_analisis.csv")
env   <- rast("datos/env_peumo_sel.tif")
vars  <- names(env)
tabla <- tabla[complete.cases(tabla[, vars]), ]

train   <- tabla[tabla$particion == "train", ]
p_train <- train[train$pb == 1, ]
p_test  <- tabla[tabla$pb == 1 & tabla$particion == "test", ]
bg_test <- tabla[tabla$pb == 0 & tabla$particion == "test", ]
bg      <- tabla[tabla$pb == 0, ]

n_p  <- sum(train$pb == 1)
n_bg <- sum(train$pb == 0)
train$peso <- ifelse(train$pb == 1, 1, n_p / n_bg)   # bg suma lo mismo que las presencias
tapply(train$peso, train$pb, sum)                    # dos totales iguales (balanza)


# 2. UN GLM CON UNA VARIABLE: LINEAL vs CUADRATICO ========================
# glm() binomial: lineal = una S; con I(x^2) puede formar una campana.
v1 <- vars[1]
m1 <- glm(reformulate(v1, "pb"), family = binomial,
          data = train, weights = peso)
m2 <- glm(reformulate(c(v1, paste0("I(", v1, "^2)")), "pb"),
          family = binomial, data = train, weights = peso)
coef(m1)                # b1 > 0 sube, b1 < 0 baja
coef(m2)                # b2 < 0: campana; b2 > 0: valle

xs <- seq(min(bg[[v1]]), max(bg[[v1]]), length.out = 200)
nd <- setNames(data.frame(xs), v1)
plot(train[[v1]], jitter(train$pb, amount = 0.05), pch = 20, cex = 0.3,
     col = ifelse(train$pb == 1, "forestgreen", "grey70"),
     xlab = v1, ylab = "pb  /  idoneidad", main = paste("GLM con", v1))
lines(xs, predict(m1, nd, type = "response"), col = "grey40", lwd = 3, lty = 2)
lines(xs, predict(m2, nd, type = "response"), col = "darkorange", lwd = 3)
legend("topleft", c("lineal", "cuadratico"), col = c("grey40", "darkorange"),
       lwd = 3, lty = c(2, 1), bty = "n")


# 3. GLM COMPLETO ==========================================================
# Todas las variables de la Sem 6, cada una con su termino lineal y cuadratico.
f_glm <- reformulate(c(vars, paste0("I(", vars, "^2)")), "pb")
glm_m <- glm(f_glm, family = binomial, data = train, weights = peso)

signif(summary(glm_m)$coefficients, 3)           # 3 cifras significativas
c(terminos = length(vars) * 2, maximo_10a1 = floor(n_p / 10))   # regla 10:1


# 4. GAM ===================================================================
# s(x, k = 4): la forma la dibujan los datos; k limita cuan ondulada es.
f_gam <- reformulate(paste0("s(", vars, ", k = 4)"), "pb")
gam_m <- gam(f_gam, family = binomial, data = train, weights = peso,
             method = "REML")
# Los resultados del GAM se ven en las curvas (Seccion 5) y en el mapa (Seccion 6).


# 5. CURVAS DE RESPUESTA: GLM vs GAM =======================================
# Se mueve UNA variable y las demas quedan en la mediana de las presencias.
curva <- function(modelo, v, n = 100) {
  nd <- data.frame(t(sapply(p_train[vars], median)))[rep(1, n), ]
  nd[[v]] <- seq(min(bg[[v]]), max(bg[[v]]), length.out = n)
  data.frame(x = nd[[v]], y = as.numeric(predict(modelo, nd, type = "response")))
}

par(mfrow = c(2, ceiling(length(vars) / 2)))
for (v in vars) {
  plot(curva(glm_m, v), type = "l", lwd = 3, col = "forestgreen",
       ylim = c(0, 1), main = v, xlab = "", ylab = "idoneidad")
  lines(curva(gam_m, v), lwd = 3, col = "darkorange")
  rug(p_train[[v]], col = "grey40")
}
legend("topright", c("GLM", "GAM"), col = c("forestgreen", "darkorange"),
       lwd = 3, bty = "n")
par(mfrow = c(1, 1))


# 6. MAPAS, EVALUACION Y GUARDAR ===========================================
# Misma regla para los tres: umbral P10 = idoneidad que deja bajo ella al 10 %
# de las presencias de train de cada modelo.
mapa_glm <- predict(env, glm_m, type = "response", na.rm = TRUE)
mapa_gam <- predict(env, gam_m, type = "response", na.rm = TRUE)
mapas <- c(rast("resultados/bioclim_peumo.tif"), mapa_glm, mapa_gam)
names(mapas) <- c("BIOCLIM", "GLM", "GAM")
verdes <- hcl.colors(50, "YlGn", rev = TRUE)       # una sola escala 0-1 para los tres
par(mfrow = c(1, 3))
for (i in 1:3) {
  plot(mapas[[i]], col = verdes, range = c(0, 1), legend = (i == 3),
       main = names(mapas)[i])
  points(p_test$lon, p_test$lat, pch = 16, cex = 1, col = "darkorange")
}
par(mfrow = c(1, 1))

xy <- function(d) as.matrix(d[, c("lon", "lat")])
s_train <- extract(mapas, xy(p_train))
s_test  <- extract(mapas, xy(p_test))
s_bg    <- extract(mapas, xy(bg_test))

evaluacion <- data.frame(modelo = names(mapas), umbral = NA,
                         omision_test = NA, mapa_apto = NA)
for (i in seq_along(names(mapas))) {
  u <- quantile(s_train[[i]], 0.10, na.rm = TRUE)
  evaluacion$umbral[i]       <- round(u, 3)
  evaluacion$omision_test[i] <- round(100 * mean(s_test[[i]] < u, na.rm = TRUE), 1)
  evaluacion$mapa_apto[i]    <- round(100 * mean(s_bg[[i]] >= u, na.rm = TRUE), 1)
}
evaluacion                                     # omision y mapa apto en %

dir.create("resultados", showWarnings = FALSE)
writeRaster(mapa_glm, "resultados/glm_peumo.tif", overwrite = TRUE)
writeRaster(mapa_gam, "resultados/gam_peumo.tif", overwrite = TRUE)
saveRDS(glm_m, "resultados/glm_peumo.rds")     # para proyectar en la Sem 14
saveRDS(gam_m, "resultados/gam_peumo.rds")
write.csv(evaluacion, "resultados/eval_modelos.csv", row.names = FALSE)


# ENTREGA 3 · PRIMER MODELO (10 %) =========================================
# Quarto (.qmd) renderizado con TU especie, desde tus archivos de la Eval. 1
# y tu BIOCLIM de la Semana 8.
#
# DEBE INCLUIR
#  1. Tabla de coeficientes del GLM (Seccion 3). Una frase por variable:
#     sube, baja o tiene optimo (signos de b1 y b2)? Si tus terminos superan
#     el maximo de la regla 10:1, usa menos variables y explica cuales.
#  2. GAM con pesos y k = 4 (Seccion 4).
#  3. Figura GLM vs GAM (Seccion 5) y esta tabla:
#       variable | BIOCLIM | GLM | GAM   (sube, baja, optimo o plana)
#     Una frase: donde coinciden y donde difieren? Tiene sentido para tu especie?
#  4. Los tres mapas con tus presencias de test (Seccion 6).
#  5. Tabla de evaluacion (Seccion 6) y 3-4 frases: que modelo elegirias
#     hoy y por que? Considera omision Y mapa apto, no solo una.
#
# RUBRICA (10 pts)
#  GLM con pesos y cuadraticos; tabla de coeficientes leida ........ 2
#  GAM con pesos y k = 4 ............................................. 1
#  Curvas + tabla de formas, interpretadas con tu especie ............ 3
#  Tres mapas claros, rotulados y con presencias de test ............. 2
#  Evaluacion con la misma regla y eleccion justificada .............. 2
#  Requisito: el .qmd renderiza desde cero (Session > Restart R y Render).


# ADAPTAR EL SCRIPT A TU ESPECIE ===========================================
# Solo hay que cambiar estas lineas (el resto corre igual para cualquier especie):
#
#  Linea 23   read.csv("datos/set_analisis.csv")
#             -> tu tabla de la Evaluacion 1 (columnas pb, particion, lon, lat
#                y una columna por variable, con los mismos nombres del raster).
#  Linea 24   rast("datos/env_peumo_sel.tif")
#             -> tu raster de variables seleccionadas (Semana 6).
#  Linea 25   vars <- names(env)
#             -> si superas la regla 10:1 (Seccion 3), elige menos variables:
#                vars <- c("bio6", "bio15", "arboles")   # ejemplo
#  Linea 42   v1 <- vars[1]
#             -> la variable que quieras mirar en la Seccion 2, por ejemplo
#                v1 <- "bio12". Conviene la mas importante para tu especie.
#  Linea 72   k = 4
#             -> dejalo en 4. Con muy pocas presencias (< 50) prueba k = 3.
#  Linea 103  rast("resultados/bioclim_peumo.tif")
#             -> tu BIOCLIM de la Semana 8.
#  Lineas 130 a 133  glm_peumo / gam_peumo
#             -> cambia "peumo" por el nombre de tu especie, para no
#                sobrescribir los archivos de la clase.
#
# No cambies: los pesos (Seccion 1), family = binomial ni el umbral 0.10
# (Seccion 6): son la misma regla para todos y permiten comparar.
