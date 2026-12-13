# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#  CURSO SDM · SEMANA 7 · SET DE ANALISIS
#  Modelacion de la Distribucion de Especies (Geomatica II)
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#  Hoy juntamos presencias (Sem 5) y variables (Sem 6) en UNA TABLA:
#  la que vera cada modelo de las Semanas 8 a 13.
#  Especie de la clase: Cryptocarya alba (peumo).
#
#  Requiere: datos/presencias_limpias.csv  y  datos/env_peumo_sel.tif
#  No descarga nada. Ejecuta linea por linea con Ctrl+Enter.
#
#  NOTAS PLEGABLES: las explicaciones largas estan bajo los titulos
#  "### Nota". Haz clic en el triangulo junto al numero de linea para
#  ocultarlas o mostrarlas. El codigo queda siempre a la vista.
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~


# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# 1. PARAMETROS Y DATOS ===============================================
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
library(terra)

## 1.1 Parametros: todo lo que podrias cambiar esta AQUI ----
archivo_env   <- "datos/env_peumo_sel.tif"       # tu set de la Semana 6
archivo_pres  <- "datos/presencias_limpias.csv"  # tus presencias (Sem 5)
n_bg          <- 10000  # puntos de background (Parte 3)
prop_test     <- 0.25   # fraccion para PROBAR el modelo (Parte 7)
k             <- 5      # numero de grupos o "folds" (Parte 7)
tam_bloque_km <- 50     # lado de los bloques espaciales, en km (Parte 7)
semilla       <- 2025   # para que los sorteos se repitan igual

## 1.2 Cargar ----
env  <- rast(archivo_env)
env                      # resolucion ~0.0083 grados = 30" (~1 km)
vars <- names(env)       # las variables elegidas en la Semana 6
vars
plot(env)

occ <- read.csv(archivo_pres)   # columnas lon, lat
head(occ)
n_pres0 <- nrow(occ)            # presencias que traemos de la Sem 5


# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# 2. LAS PRESENCIAS SOBRE LA GRILLA DE 1 KM ===========================
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

## 2.1 Presencias fuera del marco ----
celda_pres <- cellFromXY(env, as.matrix(occ[, c("lon", "lat")]))
fuera      <- is.na(celda_pres)     # NA = no cae en ninguna celda
n_fuera    <- sum(fuera)            # sum() cuenta los TRUE
occ        <- occ[!fuera, ]
celda_pres <- celda_pres[!fuera]

## 2.2 Presencias repetidas en una misma celda ----
repetida   <- duplicated(celda_pres)
n_dup      <- sum(repetida)
occ        <- occ[!repetida, ]
celda_pres <- celda_pres[!repetida]
c(fuera = n_fuera, repetidas = n_dup, quedan = nrow(occ))

### Nota · Por que revisar de nuevo ----
# Limpiamos las presencias sobre una grilla de ~4.5 km (Semana 5),
# pero modelamos a ~1 km (Semana 6). Dos presencias en la misma celda
# aportan el mismo ambiente. Como ya adelgazamos a 4.5 km, en el peumo
# deberia dar 0; con tu especie podria no ser asi.


# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# 3. UN BACKGROUND NUEVO SOBRE LA GRILLA DE 1 KM ======================
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

## 3.1 El background de la Semana 5, de cerca ----
if (file.exists("datos/background.csv")) {
  bg_viejo <- read.csv("datos/background.csv")
  cx <- median(bg_viejo$lon); cy <- median(bg_viejo$lat)
  zoom <- ext(cx - 0.4, cx + 0.4, cy - 0.4, cy + 0.4)   # ventana ~80 km
  plot(env[[1]], ext = zoom, main = "Background de la Semana 5")
  points(bg_viejo$lon, bg_viejo$lat, pch = 19, cex = 0.5)
}

### Nota · Por que no reutilizarlo ----
# Esos puntos son CENTROS de celdas de ~4.5 km: sobre la grilla de
# 1 km quedan alineados como una malla y describen el ambiente solo en
# algunos puntos fijos. Por eso sorteamos uno nuevo.

### Nota · Revisa tu marco ----
# El background describe el ambiente DISPONIBLE dentro del marco: el
# marco define la pregunta. El de la Semana 5 (caja + margen) fue un
# punto de partida. Revisalo en 3 pasos:
#   1) Hipotesis: hasta donde pudo llegar la especie? (dispersion y
#      barreras: mar, Andes, desierto).
#   2) Mapa: buffer alrededor de las presencias, unidades biogeograficas
#      (ej. ecorregiones) o ambas combinadas.
#   3) Revision: incluye lugares cercanos sin la especie? excluye los
#      que nunca pudo alcanzar? esta justificado?
# Si cambias el marco, vuelve a correr las Semanas 5, 6 y 7 en orden.

## 3.2 Celdas disponibles: con dato en TODAS las capas ----
mascara <- ifel(noNA(env), 1, NA)
plot(mascara, main = "Celdas disponibles", legend = FALSE)
n_disponibles <- global(mascara, "sum", na.rm = TRUE)[1, 1]
n_disponibles
n_bg <- min(n_bg, n_disponibles)   # marco chico: se usan todas

### Nota · noNA() e ifel() ----
# noNA() responde TRUE donde ninguna capa es NA. ifel() (Semana 6)
# convierte ese TRUE en 1 y el resto en NA. Asi ningun punto de
# background queda con un valor faltante.

## 3.3 Sorteo de celdas ----
set.seed(semilla)
bg <- spatSample(mascara, size = n_bg, method = "random",
                 na.rm = TRUE, xy = TRUE)   # sin repetir celdas
bg <- bg[, c("x", "y")]                     # solo coordenadas
names(bg) <- c("lon", "lat")
n_bg_pedido <- nrow(bg)

### Nota · Cuantos puntos ----
# GLM, GAM y MaxEnt funcionan bien con muchos (~10.000; Barbet-Massin
# et al. 2012). Random Forest usara una submuestra balanceada de esta
# misma tabla (Semana 11).
# Marco pequeno: cada punto es una celda distinta, asi que no se pueden
# sortear mas puntos que celdas. Si hay menos de 10.000, se usan TODAS
# (lo hace min() en 3.2). Puede salir REVISAR en la Parte 8: basta
# explicarlo en el informe.

## 3.4 Que no caiga en una celda con presencia ----
celda_bg     <- cellFromXY(env, as.matrix(bg))
en_presencia <- celda_bg %in% celda_pres    # %in%: "esta en la lista?"
n_bg_en_pres <- sum(en_presencia)
bg <- bg[!en_presencia, ]

## 3.5 Mapa: presencias + background ----
plot(env[[1]], main = "Presencias (azul) y background (gris)")
points(bg$lon,  bg$lat,  pch = ".", col = "grey40")
points(occ$lon, occ$lat, pch = 19, cex = 0.6, col = "blue")


# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# 4. extract(): DE PUNTOS EN UN MAPA A FILAS EN UNA TABLA =============
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

## 4.1 De tabla lon/lat a puntos espaciales (Semana 4) ----
pres_v <- vect(occ, geom = c("lon", "lat"), crs = crs(env))
bg_v   <- vect(bg,  geom = c("lon", "lat"), crs = crs(env))

## 4.2 Un solo punto: devuelve UNA fila ----
extract(env, pres_v[1])

## 4.3 Todos los puntos ----
val_pres <- extract(env, pres_v, ID = FALSE)
val_bg   <- extract(env, bg_v,   ID = FALSE)
dim(val_pres)                    # filas = presencias, columnas = variables
head(val_pres)

### Nota · Que hace extract() ----
# Lee el valor de cada capa en la celda donde cae cada punto.
# La columna ID (4.2) es el numero de cada punto. En 4.3 la quitamos
# (ID = FALSE): con puntos solo repite el numero de fila, no es una
# variable y no la queremos en la tabla. (Con poligonos si sirve: un
# poligono devuelve muchas filas y el ID dice de cual viene cada una.)


# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# 5. LA TABLA PRESENCIA-BACKGROUND Y SU AUDITORIA =====================
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

## 5.1 Apilar: primero presencias (pb = 1), luego background (pb = 0) ----
tabla <- rbind(
  data.frame(pb = 1, occ[, c("lon", "lat")], val_pres),
  data.frame(pb = 0, bg,                      val_bg)
)
head(tabla)
table(tabla$pb)

## 5.2 Filas con NA ----
completa <- complete.cases(tabla[, vars])
table(pb = tabla$pb, completa = completa)

pres_na   <- tabla[tabla$pb == 1 & !completa, ]
n_na_pres <- nrow(pres_na)
n_na_bg   <- sum(tabla$pb == 0 & !completa)
colSums(is.na(pres_na[, vars]))   # en que variable esta el NA?

plot(env[[1]], main = "Presencias con NA (x roja)")
points(occ$lon, occ$lat, pch = 19, cex = 0.4, col = "blue")
points(pres_na$lon, pres_na$lat, pch = 4, cex = 1.3, lwd = 2, col = "red")

tabla <- tabla[completa, ]        # descartamos (y lo reportamos)

### Nota · Por que una presencia tendria NA ----
# El background no puede tener NA: se sorteo solo en celdas con dato.
# Una presencia SI: si cae en la costa o al otro lado de la frontera,
# alguna capa no tiene valor (el clima se bajo solo para Chile).
# Si fueran muchas, una alternativa es moverlas a la celda vecina con dato.

## 5.3 Tabla de auditoria (NA = ese paso no aplica) ----
auditoria <- data.frame(
  paso = c("Punto de partida",
           "Fuera del marco",
           "Repetidas en una misma celda de 1 km",
           "En una celda con presencia",
           "Con NA en alguna variable",
           "FINAL en la tabla"),
  presencias = c(n_pres0, n_fuera, n_dup, NA, n_na_pres, sum(tabla$pb == 1)),
  background = c(n_bg_pedido, 0, 0, n_bg_en_pres, n_na_bg, sum(tabla$pb == 0))
)
auditoria

## 5.4 Dos numeros que hay que mirar siempre ----
n_p <- sum(tabla$pb == 1)
n_b <- sum(tabla$pb == 0)
message("Presencias por variable: ", round(n_p / length(vars), 1),
        "  (regla practica: >= 10)")
message("Background por presencia: ", round(n_b / n_p, 1), " : 1")

### Nota · Variables categoricas ----
# Si una capa es una CLASE (ej. "clase_dominante" de MapBiomas),
# avisale a R que no es un numero, o la tratara como continua:
#   tabla$clase_dominante <- factor(tabla$clase_dominante)


# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# 6. PRIMERA MIRADA AL ESPACIO AMBIENTAL (E) ==========================
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

## 6.1 Una caja por grupo y por variable ----
par(mfrow = c(2, ceiling(length(vars) / 2)))   # divide la ventana
for (v in vars) {
  boxplot(tabla[[v]] ~ tabla$pb,
          names = c("background", "presencia"),
          col = c("grey85", "forestgreen"),
          main = v, xlab = "", ylab = "")
}
par(mfrow = c(1, 1))

### Nota · Como leer las cajas ----
# Gris = todo el marco (disponible). Verde = donde esta la especie.
# Lo que ves en las cajas  ->  respuesta probable de la especie:
#   Verde mas ARRIBA         ->  SUBE   (prefiere valores altos)
#   Verde mas ABAJO          ->  BAJA   (prefiere valores bajos)
#   Verde mas ANGOSTA        ->  OPTIMO (prefiere valores intermedios)
#   Verde IGUAL a la gris    ->  PLANA  (la variable casi no influye)
# Es solo una pista: el modelo de la Semana 9 estimara la curva.
# Comparalo con tu tabla de hipotesis de la Semana 6.

## 6.2 Mediana de cada variable en cada grupo ----
aggregate(tabla[, vars], by = list(pb = tabla$pb), FUN = median)

## 6.3 Cual variable separa mas? ----
separacion <- c()
for (v in vars) {
  p <- tabla[tabla$pb == 1, v]
  b <- tabla[tabla$pb == 0, v]
  separacion[v] <- (median(p) - median(b)) / sd(b)
}
round(sort(separacion), 2)

### Nota · Como leer 'separacion' ----
# Diferencia de medianas en "desviaciones estandar del background",
# para comparar variables con distintas unidades.
#   + : presencias en valores MAS ALTOS que lo disponible
#   - : en valores MAS BAJOS
#   ~0: no se desplaza (pero un optimo ∩ tambien da ~0: mira la caja)

## 6.4 El espacio E en dos dimensiones ----
v1 <- vars[1]      # cambia por las 2 variables clave de TU hipotesis
v2 <- vars[2]
bgx <- tabla[tabla$pb == 0, ]
prx <- tabla[tabla$pb == 1, ]
plot(bgx[[v1]], bgx[[v2]], pch = ".", col = "grey60", xlab = v1, ylab = v2,
     main = "Espacio E: disponible (gris) vs ocupado (verde)")
points(prx[[v1]], prx[[v2]], pch = 19, cex = 0.6, col = "forestgreen")

### Nota · Para reflexionar ----
# a) Coincide con tu tabla de hipotesis de la Semana 6?
# b) Separar NO prueba causa: el sesgo de muestreo (registros cerca de
#    caminos y ciudades, Semana 5) tambien desplaza las cajas.
# c) Hoy miramos de a una o dos variables. Un modelo mira TODAS a la
#    vez: eso empieza la proxima semana.


# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# 7. ENTRENAR Y PROBAR: COMO SEPARAR LOS DATOS ========================
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Un modelo se prueba con datos que NO uso para aprender (no se evalua
# a un estudiante con las mismas preguntas que estudio).

## 7.1 Una particion al azar: 75 % train, 25 % test ----
set.seed(semilla)
tabla$particion <- "train"
for (clase in c(1, 0)) {                      # por separado en pb = 1 y 0
  filas  <- which(tabla$pb == clase)
  n_test <- round(length(filas) * prop_test)
  tabla$particion[sample(filas, n_test)] <- "test"
}
table(pb = tabla$pb, particion = tabla$particion)

pres <- tabla[tabla$pb == 1, ]
plot(env[[1]], main = "Al azar: train (verde) y test (naranja)")
points(pres$lon, pres$lat, pch = 19, cex = 0.6,
       col = ifelse(pres$particion == "test", "darkorange", "forestgreen"))

### Nota · Estratificar ----
# Sorteamos por separado presencias y background para que ambos
# grupos queden con el mismo 25 % en test. sample() elige filas al azar.

## 7.2 k-fold al azar ----
set.seed(semilla)
tabla$fold_azar <- NA
for (clase in c(1, 0)) {
  filas <- which(tabla$pb == clase)
  tabla$fold_azar[filas] <- sample(rep(1:k, length.out = length(filas)))
}
table(pb = tabla$pb, fold = tabla$fold_azar)

### Nota · Que es k-fold ----
# FOLD = cada uno de los grupos en que repartimos los datos.
# K-FOLD = repartir en k folds y usarlos por turnos: en cada ronda un
# fold es test y los otros k - 1 son train. Asi hay k pruebas, no una
# sola que dependa de la suerte del sorteo.
# rep(1:k, length.out = n) escribe 1,2,3,4,5,1,2,... y sample() lo
# baraja, como repartir naipes.
# UN RIESGO: en el mapa de 7.1, muchos puntos naranjos pueden tener
# uno verde al lado, sobre todo si los datos estan agrupados. Lugares
# cercanos tienen ambientes parecidos (autocorrelacion espacial): la
# prueba puede salir demasiado facil (Hijmans 2012; Roberts et al.
# 2017). Pesa mas si vamos a proyectar a otras zonas o al clima
# futuro. Alternativa: bloques espaciales.

## 7.3 Tamano de los bloques en grados ----
# Objetivo de los bloques: que el test quede LEJOS del train,
# repartiendo zonas completas en vez de puntos sueltos.
lat_media <- mean(tabla$lat)
alto  <- tam_bloque_km / 111                                 # grados
ancho <- tam_bloque_km / (111 * cos(lat_media * pi / 180))   # grados
c(alto = alto, ancho = ancho)

### Nota · Por que alto y ancho distintos ----
# 1 grado de latitud mide ~111 km, pero 1 grado de longitud se encoge
# hacia los polos: 111 km x cos(latitud). A 35 S mide ~91 km.

## 7.4 Cada punto recibe el codigo de su bloque ----
tabla$bloque <- paste(floor((tabla$lon - xmin(env)) / ancho),   # columna
                      floor((tabla$lat - ymin(env)) / alto),    # fila
                      sep = "_")
ids <- unique(tabla$bloque)
length(ids)                       # bloques con al menos un punto

## 7.5 Repartir bloques ENTEROS entre los k folds ----
set.seed(semilla)
mejor_dif <- Inf                  # Inf = infinito
for (i in 1:100) {                # 100 repartos: nos quedamos con el mas parejo
  prueba <- sample(rep(1:k, length.out = length(ids)))
  names(prueba) <- ids
  n_por_fold <- tabulate(prueba[tabla$bloque[tabla$pb == 1]], nbins = k)
  dif <- max(n_por_fold) - min(n_por_fold)
  if (dif < mejor_dif) {
    mejor_dif      <- dif
    fold_de_bloque <- prueba
  }
}
tabla$fold_bloque <- unname(fold_de_bloque[tabla$bloque])
table(pb = tabla$pb, fold = tabla$fold_bloque)

## 7.6 Mapa de folds por bloques ----
pres    <- tabla[tabla$pb == 1, ]
colores <- hcl.colors(k, "Dark 3")
plot(env[[1]], main = paste0("Folds por bloques de ", tam_bloque_km, " km"))
abline(v = seq(xmin(env), xmax(env), by = ancho),
       h = seq(ymin(env), ymax(env), by = alto), col = "grey50", lty = 3)
points(pres$lon, pres$lat, pch = 19, cex = 0.7, col = colores[pres$fold_bloque])
legend("bottomleft", legend = paste("fold", 1:k), col = colores,
       pch = 19, bg = "white", cex = 0.8)

## 7.7 La evidencia: distancia de cada test al train mas cercano ----
dist_test_train <- function(datos, columna, k) {
  pres <- datos[datos$pb == 1, ]
  d <- c()
  for (f in 1:k) {
    test  <- vect(pres[pres[[columna]] == f, ], geom = c("lon", "lat"),
                  crs = "EPSG:4326")
    train <- vect(pres[pres[[columna]] != f, ], geom = c("lon", "lat"),
                  crs = "EPSG:4326")
    m <- distance(test, train)              # matriz en metros
    d <- c(d, apply(m, 1, min) / 1000)      # minimo por fila, en km
  }
  d
}

d_azar   <- dist_test_train(tabla, "fold_azar",   k)
d_bloque <- dist_test_train(tabla, "fold_bloque", k)

boxplot(list("Al azar" = d_azar, "Por bloques" = d_bloque),
        col = c("grey85", "steelblue"),
        ylab = "km al punto de train mas cercano",
        main = "Que tan lejos queda el test del train?")
round(c(azar = median(d_azar), bloques = median(d_bloque)), 1)

### Nota · Como leer las distancias ----
# Al azar, el test suele quedar a pocos km de un punto de train: el
# modelo "ya vio" casi el mismo lugar. Con bloques queda mucho mas
# lejos: una prueba mas honesta, clave si vamos a proyectar a otras
# zonas o al clima futuro (Semana 14).
# function() empaqueta codigo para reutilizarlo (como 'avance' en la
# Semana 6). distance() da una matriz test x train; apply(m, 1, min)
# toma el minimo de cada fila.
# Tamano del bloque: mayor que la distancia a la que el ambiente "se
# parece". El paquete blockCV la estima y arma los bloques solo
# (Valavi et al. 2019); aqui lo hacemos a mano para entender la logica.

### Nota · Que particion usar (recomendacion del curso) ----
# Las tres quedan guardadas en la tabla: particion, fold_azar, fold_bloque.
#   - Semanas 8 a 11 (aprender cada modelo): 'particion' (train/test).
#   - Semana 12 e informe final: 'fold_bloque' como evaluacion principal
#     y 'fold_azar' al lado, para comparar. Si el azar da mucho mejor,
#     la cercania entre puntos esta inflando el resultado.
#   - Mapa final: el modelo se ajusta con TODOS los datos. Las
#     particiones solo sirven para evaluarlo.


# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# 8. CONTROL DE CALIDAD DEL SET =======================================
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

## 8.1 Funcion de revision: OK o REVISAR ----
revisar_set <- function(datos, vars, k, r) {
  pres  <- datos[datos$pb == 1, ]
  bgr   <- datos[datos$pb == 0, ]
  cel_p <- cellFromXY(r, as.matrix(pres[, c("lon", "lat")]))
  cel_b <- cellFromXY(r, as.matrix(bgr[,  c("lon", "lat")]))
  chequeos <- c(
    "pb solo tiene 0 y 1"                       = all(datos$pb %in% c(0, 1)),
    "sin NA en las variables"                   = !anyNA(datos[, vars]),
    "al menos 30 presencias"                    = nrow(pres) >= 30,
    "al menos 10 presencias por variable"       = nrow(pres) / length(vars) >= 10,
    "background >= 10 veces las presencias"     = nrow(bgr) >= 10 * nrow(pres),
    "background fuera de celdas con presencia"  = !any(cel_b %in% cel_p),
    "el test tiene presencias"                  = sum(pres$particion == "test") > 0,
    "cada fold al azar con >= 5 presencias"     = all(tabulate(pres$fold_azar, k) >= 5),
    "cada fold por bloques con >= 5 presencias" = all(tabulate(pres$fold_bloque, k) >= 5)
  )
  for (i in seq_along(chequeos)) {
    message(ifelse(chequeos[i], "  OK       ", "  REVISAR  "), names(chequeos)[i])
  }
  invisible(chequeos)
}

## 8.2 Correla cada vez que cambies algo ----
revisar_set(tabla, vars, k, env)


# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# 9. GUARDAR EL SET (INSUMO DE LAS SEMANAS 8 A 13) ====================
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
write.csv(tabla,     "datos/set_analisis.csv",  row.names = FALSE)
write.csv(auditoria, "datos/auditoria_set.csv", row.names = FALSE)

# Las decisiones, por escrito (Araujo et al. 2019)
writeLines(c(
  paste("Set de analisis creado el:", Sys.Date()),
  paste("Raster de variables:", archivo_env),
  paste("Variables:", paste(vars, collapse = ", ")),
  paste("Presencias:", n_p, " | Background:", n_b),
  paste("Semilla:", semilla, " | Fraccion test:", prop_test),
  paste("k folds:", k, " | Bloques de", tam_bloque_km, "km"),
  paste("Version de R:", R.version.string,
        " | terra:", as.character(packageVersion("terra")))
), "datos/set_analisis_LEEME.txt")


# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# 10. FICHA RESUMEN ===================================================
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
message("=====================================================")
message(" SEMANA 7 completada  -  especie: Cryptocarya alba (peumo)")
message(" Variables (", length(vars), "): ", paste(vars, collapse = ", "))
message(" Presencias: ", n_p, "   Background: ", n_b)
message(" Particion: ", sum(tabla$particion == "train"), " train / ",
        sum(tabla$particion == "test"), " test")
message(" Distancia mediana test-train: ", round(median(d_azar), 1),
        " km (azar) vs ", round(median(d_bloque), 1), " km (bloques)")
message(" Archivos en 'datos/': set_analisis.csv, auditoria_set.csv,")
message("                       set_analisis_LEEME.txt")
message("=====================================================")

### Nota · Puente a la Semana 8 ----
# El primer modelo (BIOCLIM) usa SOLO presencias: se entrena con las
# filas pb == 1 y particion == "train", y se prueba con las de "test".


# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# MINI-DESAFIOS (intenta antes de mirar las soluciones) ===============
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# D1. n_bg <- 2000 y repite desde la Parte 3. Cambian mucho las cajas
#     grises de 6.1? Que dice eso del background?
# D2. Cambia 'semilla' y repite la Parte 7. Cuanto cambian las
#     presencias por fold y la mediana de d_azar?
# D3. tam_bloque_km <- 20 y luego 100 (7.3 a 7.7). Que pasa con la
#     distancia test-train y con el equilibrio de los folds?
# D4. Repite 6.4 con OTRO par de variables. Cual separa mejor?
# D5. Dibuja solo las presencias de TEST del fold 3, con fold_azar y
#     con fold_bloque. Describe la diferencia en una frase.


# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# SOLUCIONES (no espiar antes de intentar) ============================
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# D1 -> Casi no cambian: el background es una MUESTRA del ambiente
#       disponible y con 2000 puntos ya lo describe bien. Mas puntos =
#       descripcion mas estable, no "mas ausencias".
# D2 -> Al azar los folds quedan casi iguales (reparto parejo por
#       diseno). Con bloques cambia mas: se reparten pocas unidades grandes.
# D3 -> Bloques chicos: el test vuelve a quedar cerca (como al azar).
#       Bloques grandes: test lejos, pero pocos bloques y folds
#       desparejos (puede salir REVISAR). Si un fold queda con una sola
#       zona del rango, ya no se evalua: se extrapola.
# D4 -> v1 <- "bio6" ; v2 <- "bio17" (o tu par) ; repetir 6.4.
# D5
# t_az <- pres[pres$fold_azar == 3, ]
# t_bl <- pres[pres$fold_bloque == 3, ]
# par(mfrow = c(1, 2))
# plot(env[[1]], main = "Test fold 3: azar")
# points(t_az$lon, t_az$lat, pch = 19, cex = 0.6, col = "darkorange")
# plot(env[[1]], main = "Test fold 3: bloques")
# points(t_bl$lon, t_bl$lat, pch = 19, cex = 0.6, col = "darkorange")
# par(mfrow = c(1, 1))
#   -> Azar: puntos por todo el rango. Bloques: grupos concentrados en
#      algunas zonas, con huecos entre ellas.


# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# PRACTICO · EVALUACION 1 · SET DE ANALISIS ARMADO (12%) ==============
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Aplica esta clase a TU especie. Entrega un Quarto (.qmd + .html)
# que parta SOLO de dos archivos: tu raster de variables (Entrega 2) y
# tus presencias limpias (Entrega 1).
#
# DEBE INCLUIR
#  1. PARAMETROS con tus archivos, y 2-3 frases que justifiquen el
#     numero de background y el tamano de bloque.
#  2. Tabla de auditoria (5.3) con una frase por cada perdida: cuantas
#     presencias salieron, donde estaban (mapa de 5.2) y por que.
#  3. Mapa de presencias + background (3.5).
#  4. Espacio E: boxplots (6.1), grafico de dos variables (6.4) y esta
#     tabla:  variable | respuesta esperada (Entrega 2) |
#             lo que muestran las cajas | coincide? (si / no / en parte)
#  5. Particiones: tabla train/test, mapa de folds por bloques y boxplot
#     de distancias (7.1 a 7.7), con 3-4 frases de interpretacion.
#  6. Salida de revisar_set(). Si algo dice REVISAR, explica que hiciste.
#
# ANTES DE ENTREGAR: reinicia R (Session > Restart R) y renderiza. Si
# falla, a tu .qmd le falta algo que solo existia en tu sesion.
#
# RUBRICA (12 puntos = 12% de la nota)
#  - Background bien generado y justificado ........................ 2
#  - Extraccion y auditoria de perdidas, justificada ................ 2
#  - Espacio E contrastado con tu tabla de hipotesis (Entrega 2) .... 3
#  - Particiones correctas (azar, k-fold, bloques) + interpretacion . 3
#  - Control de calidad: sin REVISAR, o explicado ................... 1
#  - Reproducibilidad: el .qmd renderiza desde cero, partiendo solo
#    de tus dos archivos ............................................ 1
#
# Criterio central: este set alimenta TODOS los modelos de las
# Semanas 8 a 13. Un error aqui se arrastra a todo lo que viene.
