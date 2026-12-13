# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#  CURSO SDM · SEMANA 8 · ENVOLTORIO CLIMATICO (BIOCLIM)
#  Modelacion de la Distribucion de Especies (Geomatica II)
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#  Hoy ajustamos el PRIMER MODELO del curso: BIOCLIM. La idea: la especie
#  vive dentro de un rango de cada variable; juntando los rangos se arma
#  una "caja" en el espacio ambiental (E). Primero lo calculamos a mano y
#  luego con el paquete predicts, que hace lo mismo en una linea.
#  Especie de la clase: Cryptocarya alba (peumo).
#
#  Requiere: datos/set_analisis.csv  y  datos/env_peumo_sel.tif (Sem 7)
#  Crea:     resultados/bioclim_peumo.tif  y  resultados/eval_bioclim.csv
#  Ejecuta linea por linea con Ctrl+Enter.
#
#  SECCIONES PLEGABLES: cada parte se oculta con el triangulo junto al
#  numero de linea. Plegar todas: Alt+O (Mac: Cmd+Option+O). Abrir todas:
#  Shift+Alt+O (Mac: Cmd+Shift+Option+O). Indice: Ctrl+Shift+O.
#  Las explicaciones largas estan en los bloques "### Nota".
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~


# 1. PARAMETROS Y DATOS ===============================================
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
library(terra)
library(predicts)     # si falta: install.packages("predicts")

## 1.1 Parametros: todo lo que podrias cambiar esta AQUI
archivo_set <- "datos/set_analisis.csv"   # la tabla de la Semana 7
archivo_env <- "datos/env_peumo_sel.tif"  # tus variables (Semana 6)
umbral      <- 0.1    # puntaje minimo para llamar "apto" a un lugar

## 1.2 Cargar
tabla <- read.csv(archivo_set)
env   <- rast(archivo_env)
vars  <- names(env)        # mismas variables y mismo orden de la Sem 6
vars

## 1.3 Separar lo que el modelo VE de lo que usamos para PROBARLO
p_train <- tabla[tabla$pb == 1 & tabla$particion == "train", ]
p_test  <- tabla[tabla$pb == 1 & tabla$particion == "test",  ]
bg      <- tabla[tabla$pb == 0, ]          # todo el background
c(train = nrow(p_train), test = nrow(p_test), background = nrow(bg))

### Nota · BIOCLIM solo mira presencias
# BIOCLIM se ajusta SOLO con las presencias de train: nunca "ve" el
# background. Aqui el background sirve solo para dibujar el ambiente
# disponible (Parte 2) y para medir el % del mapa apto (Parte 5).
# Desde la Semana 9 los modelos SI aprenderan de presencias Y background.


# 2. LA IDEA: UN RANGO POR VARIABLE, UNA CAJA =========================
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

## 2.1 El rango de la especie en la primera variable
v1 <- vars[1]                 # la primera de tu lista de prioridad
x1 <- p_train[[v1]]           # valores de v1 en las presencias de train
range(x1)                     # minimo y maximo: el rango "tolerado"

hist(x1, breaks = 30, col = "grey85", border = "white",
     main = paste("Presencias de train en", v1), xlab = v1)
abline(v = range(x1), col = "darkorange", lwd = 3)

## 2.2 Dentro o fuera del rango, en el mapa
dentro_v1 <- env[[v1]] >= min(x1) & env[[v1]] <= max(x1)
plot(dentro_v1, col = c("grey90", "forestgreen"),
     main = paste("Dentro del rango de", v1))

### Nota · Que hace esta linea
# env[[v1]] >= min(x1) responde TRUE o FALSE en cada celda; lo mismo con
# <= max(x1). El & ("y") exige las dos: la celda esta DENTRO del rango.
# Es algebra de mapas (Semana 4) con una pregunta.

## 2.3 Con dos variables: una caja en el espacio E
v2 <- vars[2]       # v1 y v2: cambialas por las dos variables clave de TU hipotesis
x2 <- p_train[[v2]]
plot(bg[[v1]], bg[[v2]], pch = ".", col = "grey60", xlab = v1, ylab = v2,
     main = "Espacio E: disponible (gris), presencias de train (verde)")
points(x1, x2, pch = 19, cex = 0.6, col = "forestgreen")
rect(min(x1), min(x2), max(x1), max(x2), border = "darkorange", lwd = 3)

### Nota · De dos variables a todas
# rect(izquierda, abajo, derecha, arriba) dibuja la caja: el rango de v1
# por el rango de v2. Con todas las variables la caja tiene tantas
# dimensiones como variables (el hipervolumen de Hutchinson, Semana 3).
# Un lugar queda DENTRO si cae en el rango de TODAS: un "y" por variable.
# No hace falta programar la caja completa: predict() lo hace (Parte 4).

### Nota · Mira las esquinas
# La nube de presencias rara vez es un rectangulo: suele ser una mancha
# inclinada. Las ESQUINAS de la caja quedan vacias de presencias, pero
# BIOCLIM igual las declara aptas. Si ahi hay puntos grises (ambiente que
# existe en el marco), el mapa marcara como aptas combinaciones donde
# nunca vimos a la especie: SOBREPREDICCION.
# BIOCLIM no lo resuelve del todo: en las esquinas las dos variables
# estan en su borde, asi que el puntaje es bajo y el umbral de la Parte
# 5 las recorta. Pero la caja no ve como se COMBINAN las variables. Los
# modelos desde la Semana 9 (GLM, MaxEnt, Random Forest) si lo hacen.


# 3. DE "DENTRO / FUERA" A UN PUNTAJE DE 0 A 1 ========================
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

## 3.1 El puntaje de un valor en una variable
puntaje_una <- function(z, ref) {
  r <- mean(ref < z) + 0.5 * mean(ref == z)   # fraccion de presencias bajo z
  2 * min(r, 1 - r)                            # 1 en el centro, 0 en los bordes
}

ref <- c(1, 1.5, 2, 2.2, 2.4, 3:17)   # 20 presencias de ejemplo
puntaje_una(2.5, ref)                 # 5 bajo 2.5 -> 2 * 5/20 = 0.5
puntaje_una(median(x1), x1)           # tu especie, en la mediana: 1

### Nota · Como leer puntaje_una()
# Contar: en el ejemplo hay 5 presencias mas hacia el borde frio que 2.5,
# y sus 5 "gemelas" hacia el borde calido: 5 + 5 = 10 de 20 = 0.5.
# Eso es lo que hace la funcion: mean(ref < z) cuenta la fraccion de
# presencias bajo z (mean() de TRUE/FALSE es la fraccion de TRUE), y
# 2 * min(r, 1 - r) suma las gemelas del otro lado.
# Puntaje 1 = el centro de la especie; 0 = el borde o fuera del rango.

## 3.2 La curva de respuesta de BIOCLIM
par(mfrow = c(2, ceiling(length(vars) / 2)))
for (v in vars) {
  xs <- seq(min(bg[[v]]), max(bg[[v]]), length.out = 200)  # todo lo disponible
  ys <- sapply(xs, puntaje_una, ref = p_train[[v]])         # un puntaje por valor
  plot(xs, ys, type = "l", lwd = 2, col = "forestgreen",
       main = v, xlab = "", ylab = "puntaje", ylim = c(0, 1))
  rug(p_train[[v]], col = "grey40")                       # las presencias
}
par(mfrow = c(1, 1))

### Nota · sapply() y la forma de la curva
# sapply(xs, f) aplica f a CADA valor de xs y junta los resultados en un
# vector: lo mismo que un for, en una linea.
# Todas las curvas son una "carpa": suben hasta la mediana y bajan. Si en
# tu tabla de hipotesis una variable SUBE o BAJA, BIOCLIM igual castiga
# los dos extremos.

## 3.3 El puntaje de un lugar: manda la variable mas limitante
i <- 1                                   # la primera presencia de test
punt_i <- c()
for (v in vars) {
  punt_i[v] <- puntaje_una(p_test[i, v], p_train[[v]])
}
round(punt_i, 2)                         # un puntaje por variable
min(punt_i)                              # el puntaje BIOCLIM del lugar
names(which.min(punt_i))                 # la variable que pone el limite

barplot(punt_i, col = ifelse(punt_i == min(punt_i), "darkorange", "grey70"),
        ylim = c(0, 1), main = "Presencia de test 1: puntaje por variable")

### Nota · Por que el minimo
# El puntaje del lugar es el de su PEOR variable, como un eslabon debil:
# si hace demasiado frio, no importa que la lluvia sea perfecta. Es el
# "factor limitante" (ley del minimo de Liebig) aplicado al nicho de
# Hutchinson (Semana 3). Si una variable da 0, el lugar queda en 0.
# Por eso la caja tiene CAPAS: para tener 0.5, un lugar debe tener al
# menos 0.5 en TODAS las variables.


# 4. EL MODELO CON predicts: envelope() Y predict() ===================
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

## 4.1 Paso 1, AJUSTAR: envelope() aprende y guarda el modelo
bc <- envelope(p_train[, vars])     # solo las presencias de train
class(bc)                           # "envelope_model" (paquete predicts)
bc@min                              # minimos de cada variable (bc@max: maximos)

## 4.2 Paso 2, APLICAR a una tabla: un puntaje por fila
predict(bc, p_test[i, vars])        # el mismo valor que min(punt_i) en 3.3

## 4.3 Paso 2, APLICAR a un raster: el mapa de idoneidad
mapa_bc <- predict(bc, env)         # un puntaje por celda (~1 minuto)
class(mapa_bc)                      # "SpatRaster": un mapa de terra
plot(mapa_bc, col = hcl.colors(50, "YlGn", rev = TRUE),
     main = "BIOCLIM: idoneidad del peumo (0 a 1)")
points(p_test$lon, p_test$lat, pch = 1, cex = 0.6, col = "darkorange")

### Nota · Ajustar no es predecir
# envelope() AJUSTA: aprende los rangos y guarda el modelo en 'bc'.
# predict() no aprende nada: APLICA 'bc' a datos nuevos. Con una tabla
# devuelve un numero por fila; con un raster, otro raster (mapa_bc).
# Es el mismo par en todo el curso: glm() (Semana 9), maxnet() (10) y
# randomForest() (11) ajustan; predict() aplica.
# En tutoriales antiguos veras dismo::bioclim(): hace lo mismo.

### Nota · Leer el mapa
# 0 = fuera del rango en al menos una variable (fuera de la caja).
# Cerca de 1 = el ambiente se parece al CENTRO de las presencias.
# No es una probabilidad de presencia: es una medida de parecido con las
# presencias de train. Los circulos naranjos son las presencias de TEST:
# el modelo nunca las vio. Caen en zonas con puntaje alto?
# Para ver solo la caja (puntaje > 0), prueba en la consola:
#   plot(mapa_bc > 0)


# 5. PROBAR EL MODELO CON DATOS QUE NO VIO ============================
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

## 5.1 Puntajes en las presencias de test y en el background
s_test <- predict(bc, p_test[, vars])
s_bg   <- predict(bc, bg[, vars])
boxplot(list("presencias de test" = s_test, "background" = s_bg),
        col = c("forestgreen", "grey85"), ylab = "puntaje BIOCLIM",
        main = "Un buen modelo separa las dos cajas")

## 5.2 Omision y mapa apto con dos umbrales
evaluacion <- data.frame(
  umbral       = c("> 0 (toda la caja)", paste(">=", umbral)),
  omision_test = round(100 * c(mean(s_test == 0), mean(s_test < umbral)), 1),
  mapa_apto    = round(100 * c(mean(s_bg   > 0), mean(s_bg  >= umbral)), 1)
)
evaluacion          # todo en %

### Nota · Como leer la tabla
# AREA APTA = los lugares con puntaje sobre el umbral (el modelo dice "si").
# omision_test: de cada 100 presencias de TEST, cuantas caen FUERA del
#   area apta. La especie vive ahi y el mapa dice "no". Mas bajo = mejor.
# mapa_apto: de cada 100 puntos tirados al azar en el mapa (eso es el
#   background), cuantos caen en el area apta. 41 = casi la mitad del
#   mapa es area apta.
# Un mapa donde todo es apto nunca falla, pero no sirve: por eso siempre
# se miran los dos numeros juntos.
# Fuera de la caja el puntaje es exactamente 0; por eso la primera fila
# usa == 0 y > 0.
# Subir el umbral RECORTA LOS EXTREMOS: con 0.1, en cada variable queda
# fuera el 5 % mas extremo de las presencias de cada lado. El area apta
# se achica, pero la omision sube. Elegirlo con criterio: Semana 12.


# 6. CADA VARIABLE ACHICA LA CAJA =====================================
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

### Nota · Antes de correr, apuesta
# Vamos a ajustar BIOCLIM con 1, 2, 3... variables, en tu orden de
# prioridad. Que crees que pasara con el % del mapa apto y con la
# omision del test? Escribelo en una linea, corre y compara.

## 6.1 De 1 a todas las variables
curva <- data.frame(n_variables = seq_along(vars),   # tabla para llenar
                    omision_test = NA, mapa_apto = NA)
for (n in seq_along(vars)) {
  vs     <- vars[1:n]                                  # las n primeras
  bc_n   <- envelope(p_train[, vs, drop = FALSE])      # BIOCLIM con n variables
  s_te_n <- predict(bc_n, p_test[, vs, drop = FALSE])
  s_bg_n <- predict(bc_n, bg[, vs, drop = FALSE])
  curva$omision_test[n] <- round(100 * mean(s_te_n < umbral), 1)
  curva$mapa_apto[n]    <- round(100 * mean(s_bg_n >= umbral), 1)
}
curva

plot(curva$n_variables, curva$mapa_apto, type = "b", pch = 19, ylim = c(0, 100),
     col = "forestgreen", xlab = "numero de variables (se suman en tu orden)",
     ylab = "porcentaje (%)", main = "Mas variables: caja mas chica")
lines(curva$n_variables, curva$omision_test, type = "b", pch = 19,
      col = "darkorange3")
legend("topright", c("% del mapa apto (puntos al azar en el area apta)",
                     "omision del test (presencias de test fuera del area apta)"),
       col = c("forestgreen", "darkorange3"), pch = 19, bty = "n")

### Nota · Que muestra la curva
# Cada variable suma una condicion: la linea verde solo puede bajar y la
# naranja solo puede subir. El ultimo punto (todas las variables) es la
# fila ">= 0.1" de la tabla 5.2.
# BIOCLIM da el MISMO peso a todas las variables: no sabe cual importa
# mas. Una variable irrelevante no es "neutra": solo achica el area apta.
# Por eso la seleccion de la Semana 6 importa tanto aqui (Barry y Elith
# 2006; Guisan et al. 2017).

## 6.2 Cuantas variables soportan tus datos
max_vars <- min(6, floor(nrow(p_train) / 10))
max_vars

### Nota · De 3 a 6, y nunca mas que tus presencias / 10
# Recomendacion del curso: de 3 a 6 variables, y NUNCA mas que tus
# presencias de train divididas por 10 (regla 10:1, Harrell et al. 1996;
# Guisan et al. 2017, p. 117). Ejemplo: 40 presencias -> maximo 4.
# El rango 3-6 es una convencion practica: con 1-2 la caja es enorme y
# sobre 6 BIOCLIM se vuelve muy estricto (Beaumont et al. 2005). Cuantas
# mas presencias, mas variables soporta el modelo (Ficetola et al. 2014).


# 7. GUARDAR (LINEA BASE PARA COMPARAR EN LAS SEMANAS 9 A 13) =========
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
dir.create("resultados", showWarnings = FALSE)   # crea la carpeta si no existe
writeRaster(mapa_bc, "resultados/bioclim_peumo.tif", overwrite = TRUE)
write.csv(evaluacion, "resultados/eval_bioclim.csv", row.names = FALSE)


# 8. FICHA RESUMEN ====================================================
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
message("SEMANA 8 lista. BIOCLIM del peumo con ", length(vars),
        " variables y ", nrow(p_train), " presencias de train.")
message("Umbral ", umbral, ": ", evaluacion$omision_test[2], " % de omision | ",
        evaluacion$mapa_apto[2], " % del mapa apto. Guardado en resultados/.")

### Nota · Puente a la Semana 9
# BIOCLIM solo uso presencias y solo sabe dibujar una "carpa". El GLM de
# la Semana 9 aprende comparando presencias con background, estima la
# FORMA de cada respuesta (sube, baja, optimo) y da un peso distinto a
# cada variable. Usaremos la misma tabla y la misma particion.


# PRACTICO · TU ESPECIE (formativo, sin nota) =========================
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Aplica esta clase a TU especie, partiendo de tus dos archivos de la
# Evaluacion 1: set_analisis.csv y tu raster de variables. Trabajalo en
# tu Quarto del proyecto: sera la LINEA BASE de la Entrega 3 (Semana 9),
# donde compararas tu GLM con este BIOCLIM.
#
# PRODUCE
#  1. Mapa BIOCLIM (4.3) con tus presencias de test encima.
#  2. Espacio E con la caja (2.3) para tus dos variables clave.
#     Una frase: hay esquinas vacias con ambiente disponible?
#  3. Curvas de respuesta (3.2) y una tabla:
#       variable | respuesta esperada (Entrega 2) | lo que dice BIOCLIM
#  4. Tabla de evaluacion (5.2) con 2-3 frases: cuanta omision y cuanto
#     mapa apto hay con cada umbral? cual elegirias y por que?
#  5. Curva de la Parte 6 y tu max_vars (6.2). Una frase: cuantas
#     variables usarias para tu especie?
#  6. Guarda resultados/bioclim_<tu_especie>.tif y eval_bioclim.csv.
#
# AUTOCHEQUEO antes de la Semana 9 (no se entrega)
#  Responde en una o dos frases y compara con RESPUESTAS (al final):
#   P1. Por que el puntaje BIOCLIM de un lugar es el minimo de sus
#       variables?
#   P2. Agregas una variable que no tiene nada que ver con tu especie.
#       Que le pasa al mapa?
#   P3. Con umbral 0.1 queda fuera el 35 % de tus presencias de test.
#       Que harias y que perderias?
#  Y marca si / no:
#  [ ] Mi BIOCLIM uso SOLO presencias de train.
#  [ ] Puedo explicar con mis palabras por que el puntaje es un minimo.
#  [ ] Mi tabla tiene omision Y % del mapa apto, no solo una de ellas.
#  [ ] Uso entre 3 y 6 variables, y no mas que max_vars.
#  [ ] Mi .qmd renderiza desde cero (Session > Restart R y Render).


# RESPUESTAS DEL AUTOCHEQUEO (lee despues de responder) ===============
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# P1 -> Porque basta UNA condicion fuera de lo tolerado para que el lugar
#       no sea apto: la variable mas desfavorable manda (factor limitante).
# P2 -> El area apta solo puede achicarse, nunca crecer: cada variable es
#       un "y" mas. Una variable irrelevante no es neutra en BIOCLIM.
# P3 -> Bajar el umbral (0.05, o > 0): baja la omision, pero sube el %
#       del mapa apto, es decir, mas sobreprediccion. Tambien revisar si
#       sobra alguna variable (Parte 6).
