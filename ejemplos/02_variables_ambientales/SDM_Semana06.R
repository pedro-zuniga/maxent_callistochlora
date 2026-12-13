# =====================================================================
#  CURSO SDM  ·  SEMANA 6  ·  VARIABLES AMBIENTALES
#  Modelacion de la Distribucion de Especies (Geomatica II)
# ---------------------------------------------------------------------
#  Objetivo de hoy: pasar del ambiente EXPLORATORIO de la Semana 5
#  (3 capas a ~4.5 km) al set de variables con el que MODELAREMOS:
#    (1) definir la RESOLUCION de modelacion (el tamano del pixel),
#    (2) armar candidatas de cuatro familias: clima, topografia,
#        cobertura vegetal y (opcional) NDVI,
#    (3) medir cuanto se "repiten" entre si (correlacion),
#    (4) seleccionar combinando ecologia + estadistica,
#    (5) guardar el set final para la Semana 7.
#
#  Ideas clave:
#   - Una variable correlacionada con otra NO aporta informacion nueva,
#     pero SI confunde al modelo.
#   - El clima no lo es todo: el relieve crea MICROHABITATS (quebradas,
#     laderas sombrias) que el clima a escala gruesa no ve.
#   - "Calcular fino, resumir grueso": las variables de relieve se
#     calculan sobre un modelo de elevacion detallado (~90 m) y luego
#     se resumen al pixel del modelo.
#
#  Especie de la clase: Cryptocarya alba, el PEUMO.
#
#  Requiere haber corrido la Semana 5 (usa 'datos/env_peumo.tif' y
#  'datos/presencias_limpias.csv').
#
#  ATENCION - PRIMERA VEZ: este script descarga clima a 1 km, elevacion
#  a 90 m y cobertura vegetal. Puede tardar 15-30 minutos y ocupar
#  ~1-2 GB en disco. Corre las Partes 1 a 6 EN CASA, ANTES de la clase.
#  Todo queda guardado en 'datos/': las siguientes veces es rapido.
#
#  Como usarlo: ejecuta linea por linea con Ctrl+Enter (Cmd+Enter en Mac).
# =====================================================================


# ---------------------------------------------------------------------
# 0. ANTES DE CORRER NADA: TU APUESTA  (5 minutos, en papel)
# ---------------------------------------------------------------------
# El peumo es un arbol del bosque esclerofilo mediterraneo: veranos
# secos y calurosos, inviernos lluviosos y templados. En el norte de su
# rango se refugia en quebradas y laderas humedas.
# Mira el diccionario de la Parte 8 (todas las candidatas) y anota:
#   - 4 variables que TU crees que limitan su distribucion (al menos
#     una que NO sea climatica), y
#   - para cada una, como esperas que responda la especie:
#       sube (/)  ·  baja (\)  ·  tiene un optimo (campana).
# Al final compararemos tu apuesta con la seleccion. Guardala: en la
# Semana 9 la compararemos con las curvas de tu primer modelo.


# =====================================================================
# 1. PARAMETROS  <<< AQUI SE MODIFICA LA CONFIGURACION >>>
# =====================================================================
# --- 1.1 Resolucion de modelacion (en SEGUNDOS de arco) --------------
# Es el tamano del pixel de TODO lo que sigue en el curso. Se hereda:
# queda guardada dentro de 'env_peumo_sel.tif'.
#
#   res_seg   ~tamano en Chile central       uso tipico
#   -------   -------------------------      ------------------------
#       3     ~90 m                          especie muy local
#     7.5     ~250 m                         local (una cuenca, un parque)
#      15     ~500 m                         regional acotada
#      30     ~1 km                          regional / nacional  <- peumo
#     150     ~4.5 km                        solo exploracion (Semana 5)
#
# Como elegir (los tres criterios juntos):
#   a) EXTENSION de la especie: local (< ~10.000 km2) -> 100-250 m;
#      regional -> 500 m - 1 km; nacional o mayor -> 1 km.
#   b) PRECISION de tus registros: no uses pixeles mas finos que la
#      incertidumbre de tus coordenadas (campo GBIF
#      coordinateUncertaintyInMeters).
#   c) COSTO: dividir el pixel por 10 multiplica las celdas por 100.
#      El marco del peumo a 1 km: ~600 mil celdas por capa; a 100 m:
#      ~60 millones (no corre en un portatil comun).
# Ojo: el clima (WorldClim) llega hasta 30" (~1 km). Bajo 1 km el clima
# solo se INTERPOLA (no gana informacion); lo que si gana detalle es
# el relieve.
res_seg <- 30

# --- 1.2 Otros parametros --------------------------------------------
umbral         <- 0.7    # |r| maximo aceptado entre variables (Parte 9)
area_cauce_km2 <- 5      # area drenada minima para llamar "quebrada"
usar_ndvi      <- TRUE  # FLASO si no tienes 'datos/ndvi_peumo.tif' (Parte 7.2)
# Como representar las quebradas (Parte 6.3):
#   "distancia" = distancia media a la quebrada mas cercana (m). Mas
#                 intuitiva, pero mas lenta (~5-20 min la primera vez).
#   "densidad"  = fraccion de la celda ocupada por quebradas (0-1).
#                 Casi instantanea. Usala si tu computador es lento.
quebradas_como <- "distancia"

# --- 1.3 Valores derivados (no es necesario tocarlos) -----------------
# El relieve se calcula a partir de SRTM de 90 m. Si el pixel del modelo
# es de 500 m o mas, primero agregamos el DEM x3 (~270 m): se pierde
# poco detalle y el calculo es ~9 veces mas liviano.
fact_topo <- if (res_seg >= 15) 3 else 1
# Metodo para llevar las capas de 30" (clima y cobertura) al pixel:
#   "average"  = promedio de celdas finas (la capa es MAS fina o igual)
#   "bilinear" = interpolacion (el modelo es MAS fino que la capa)
# El relieve siempre se resume con "average": nace mas fino (90-270 m).
metodo_30s <- if (res_seg >= 30) "average" else "bilinear"


# ---------------------------------------------------------------------
# 2. PREPARAR LA SESION
# ---------------------------------------------------------------------
library(terra)    # rasters
library(geodata)  # descarga de clima, elevacion y cobertura

set.seed(2025)    # reproducibilidad (muestreo de pixeles)
dir.create("datos", showWarnings = FALSE)

# Recuperamos el MARCO DE ESTUDIO del peumo definido en la Semana 5.
env_prelim   <- rast("datos/env_peumo.tif")
region_peumo <- ext(env_prelim)
region_peumo

# Presencias limpias de la Semana 5. Quedaron adelgazadas a 1 por
# pixel de ~4.5 km: en la nueva grilla eso equivale a un adelgazado por
# DISTANCIA de ~4.5 km, dentro del rango recomendado (1-5 km). Por eso
# las reutilizamos tal cual.
occ <- read.csv("datos/presencias_limpias.csv")   # columnas lon, lat
nrow(occ)


# ---------------------------------------------------------------------
# 3. EL PROBLEMA EN PEQUENO: 3 VARIABLES QUE YA CONOCES
# ---------------------------------------------------------------------
# Calentamos con las 3 capas exploratorias (temp, precip, elev).
# spatSample() elige pixeles al azar; as.df = TRUE devuelve una tabla.
m3 <- spatSample(env_prelim, size = 5000, method = "random",
                 na.rm = TRUE, as.df = TRUE)
head(m3)

# pairs() dibuja cada variable contra cada otra: una "matriz de graficos".
pairs(m3, pch = ".", col = "grey30",
      main = "Peumo: 3 variables exploratorias")

# cor() resume cada nube de puntos en UN numero, de -1 a 1:
#    cerca de  1 -> suben juntas        (redundantes)
#    cerca de -1 -> una sube, otra baja (tambien redundantes!)
#    cerca de  0 -> independientes      (aportan cosas distintas)
round(cor(m3), 2)

# PREGUNTA: que par esta mas correlacionado? Tiene sentido fisico?
# (Pista: en Chile la temperatura baja ~0.6 C cada 100 m que subes.)


# ---------------------------------------------------------------------
# 4. LA PLANTILLA: LA GRILLA DE MODELACION
# ---------------------------------------------------------------------
# Una plantilla es un raster VACIO que solo define el marco y el tamano
# del pixel. Todas las capas se alinean a ella: asi comparten
# exactamente las mismas celdas.
plantilla <- rast(region_peumo, resolution = res_seg / 3600,
                  crs = "EPSG:4326")
plantilla
message("Celdas por capa: ", format(ncell(plantilla), big.mark = "."))
# En Chile central un pixel de 30" mide ~0.93 km (N-S) x ~0.76 km (E-O):
# en longitud/latitud los pixeles se "angostan" hacia el sur.


# ---------------------------------------------------------------------
# 5. FAMILIA 1: CLIMA (19 bioclimaticas de WorldClim 2.1)
# ---------------------------------------------------------------------
# WorldClim 2.1 = promedio 1970-2000; temperaturas en C y lluvia en mm.
# worldclim_country() baja SOLO Chile a 30" (~1 km): mucho mas liviano
# que el mapa mundial. Fuera de Chile (p. ej. Argentina) queda NA.
bio <- worldclim_country("CHL", var = "bio", path = "datos/_wc")
bio <- crop(bio, region_peumo)
names(bio) <- paste0("bio", 1:19)   # nombres cortos

# Alinear a la plantilla. Si res_seg = 30 la grilla ya coincide; si es
# mas gruesa se promedia; si es mas fina se interpola.
bio <- resample(bio, plantilla, method = metodo_30s)
plot(bio[[c("bio1", "bio12")]])


# ---------------------------------------------------------------------
# 6. FAMILIA 2: TOPOGRAFIA ("calcular fino, resumir grueso")
# ---------------------------------------------------------------------
# Por que importa para el peumo: en la zona mediterranea las laderas
# que miran al SUR reciben menos sol y conservan mas humedad, y las
# quebradas concentran agua. Son microhabitats que el clima a 1 km no
# distingue.
#
# Este bloque es el mas pesado: se calcula UNA vez y se guarda.
# if (!file.exists(...)) = "si el archivo NO existe, calculalo".
archivo_topo <- "datos/topo_peumo.tif"

# Mini-funcion para avisar en que paso vamos (con la hora), asi
# sabemos que el script avanza y no esta "colgado".
avance <- function(txt) message(format(Sys.time(), "%H:%M:%S"), "  ", txt)

if (!file.exists(archivo_topo)) {

  # 6.1 Modelo de elevacion SRTM de 90 m. Viene en "baldosas" de 5 x 5
  # grados: pedimos todas las que tocan el marco. try() evita que el
  # script se detenga si una baldosa cae en el mar (no existe).
  # El DEM unido tambien se guarda: si algo falla despues, no hay que
  # volver a armarlo.
  archivo_dem <- "datos/dem_peumo_fino.tif"
  if (!file.exists(archivo_dem)) {
    avance("[1/6] Bajando y uniendo baldosas SRTM...")
    lons <- unique(c(seq(xmin(region_peumo), xmax(region_peumo), by = 5),
                     xmax(region_peumo)))
    lats <- unique(c(seq(ymin(region_peumo), ymax(region_peumo), by = 5),
                     ymax(region_peumo)))
    baldosas <- list()
    for (lo in lons) {
      for (la in lats) {
        b <- try(elevation_3s(lon = lo, lat = la, path = "datos/_srtm"),
                 silent = TRUE)
        if (!inherits(b, "try-error") && !is.null(b)) {
          baldosas[[length(baldosas) + 1]] <- b
        }
      }
    }
    dem <- merge(sprc(baldosas))     # une las baldosas en un solo raster
    dem <- crop(dem, region_peumo)
    if (fact_topo > 1) dem <- aggregate(dem, fact = fact_topo, fun = "mean")
    names(dem) <- "elev"
    writeRaster(dem, archivo_dem, overwrite = TRUE)
  }
  dem <- rast(archivo_dem)
  avance(paste("DEM listo:", format(ncell(dem), big.mark = "."), "celdas"))

  # 6.2 Variables derivadas con terrain()
  avance("[2/6] Pendiente, rugosidad y orientacion...")
  pend <- terrain(dem, v = "slope", unit = "degrees")   # pendiente
  rug  <- terrain(dem, v = "TRI")                       # rugosidad (m)
  asp  <- terrain(dem, v = "aspect", unit = "radians")  # orientacion
  # La orientacion es un angulo (0 = norte, gira como un reloj): un
  # angulo no se puede promediar directo (359 y 1 grado son vecinos).
  # La convertimos en "orientacion al sur": -cos(angulo)
  #    +1 = ladera mira al SUR (sombria)  ·  -1 = mira al NORTE (soleada)
  sur <- -cos(asp)
  sur <- ifel(pend < 2, 0, sur)     # terreno plano: sin orientacion

  # 6.3 Quebradas a partir del propio DEM
  #   flowdir: hacia que vecino escurre el agua en cada celda
  #   flowAccumulation: cuantas celdas drenan hacia cada celda
  avance("[3/6] Direccion y acumulacion de flujo...")
  fdir <- terrain(dem, v = "flowdir")
  facc <- flowAccumulation(fdir)
  cel_km2 <- global(cellSize(dem, unit = "km"), "mean", na.rm = TRUE)[1, 1]
  cauces  <- ifel(facc * cel_km2 >= area_cauce_km2, 1, NA)
  # Nota: es una red de drenaje aproximada (no corrige depresiones del
  # DEM). Para un estudio formal se usaria una red hidrografica oficial.

  if (quebradas_como == "distancia") {
    avance("[4/6] Distancia a quebradas (el paso mas lento)...")
    # POR QUE PROYECTAMOS: en longitud/latitud, distance() calcula cada
    # distancia sobre la curvatura de la Tierra: con millones de celdas
    # puede tardar HORAS. En una proyeccion plana en metros (UTM 19 Sur)
    # el calculo es mucho mas rapido. Calculamos alli y volvemos.
    res_m      <- 90 * fact_topo                         # ~tamano en metros
    cauces_utm <- project(cauces, "EPSG:32719", res = res_m, method = "near")
    dist_utm   <- distance(cauces_utm)                   # metros al cauce
    q          <- project(dist_utm, dem, method = "bilinear")
    q          <- mask(q, dem)
    nombre_q   <- "dist_quebrada"
  } else {
    avance("[4/6] Densidad de quebradas...")
    # 1 = celda con quebrada, 0 = sin quebrada. Al promediar al pixel
    # del modelo (6.4) queda la FRACCION de la celda con quebradas.
    q        <- mask(ifel(is.na(cauces), 0, 1), dem)
    nombre_q <- "dens_quebrada"
  }

  # 6.4 Resumir al pixel del modelo (promedio de las celdas finas)
  avance("[5/6] Resumiendo al pixel del modelo...")
  topo_fina <- c(dem, pend, sur, rug, q)
  names(topo_fina) <- c("elev", "pendiente", "sur", "rugosidad", nombre_q)
  topo <- resample(topo_fina, plantilla, method = "average")
  avance("[6/6] Guardando...")
  writeRaster(topo, archivo_topo, overwrite = TRUE)
  avance("Topografia lista.")
}

topo <- rast(archivo_topo)
plot(topo)
# Lee cada capa como un PROMEDIO dentro del pixel de 1 km: p. ej.
# "sur" = que tanto predominan las laderas sombrias en esa celda.


# ---------------------------------------------------------------------
# 7. FAMILIA 3: COBERTURA VEGETAL (+ NDVI opcional)
# ---------------------------------------------------------------------
# 7.1 Fraccion de cada celda cubierta por arboles y por matorral, del
# mapa ESA WorldCover (resumido a 30" por geodata). Valores de 0 a 1.
arb <- landcover(var = "trees",  path = "datos/_lc")
mat <- landcover(var = "shrubs", path = "datos/_lc")
cob <- c(crop(arb, region_peumo), crop(mat, region_peumo))
cob <- resample(cob, plantilla, method = metodo_30s)
names(cob) <- c("arboles", "matorral")
plot(cob)

# CUIDADO - circularidad: la cobertura (y el NDVI) describen la
# vegetacion ACTUAL, que incluye al propio peumo y al uso humano del
# suelo. Sirven, pero en parte "explican la especie con la especie" y
# reflejan donde QUEDA bosque, no donde PODRIA estar. Ademas no tienen
# escenarios futuros: al proyectar a cambio climatico (Semana 14)
# habra que mantenerlas constantes.

# 7.2 NDVI (opcional). R no lo descarga tan directo como lo anterior:
# el equipo docente entrega 'datos/ndvi_peumo.tif' (NDVI medio anual
# de MODIS, preparado una vez, igual que el snapshot de GBIF).
# Para correr este bloque, deja el cursor en la linea "if (usar_ndvi) {"
# y presiona Ctrl+Enter: asi R ejecuta TODO lo que esta entre llaves.
if (usar_ndvi) {
  ndvi <- rast("datos/ndvi_peumo.tif")
  # project() hacia la plantilla: si el archivo viene en otra proyeccion
  # la cambia, y ademas lo alinea EXACTO a la grilla del modelo
  # (promediando los pixeles de 500 m dentro de cada pixel de 1 km).
  # Es mas seguro que resample() para archivos que vienen de afuera.
  ndvi <- project(ndvi, plantilla, method = "average")
  names(ndvi) <- "ndvi"
  print(compareGeom(ndvi, plantilla))   # debe decir TRUE
}


# ---------------------------------------------------------------------
# 8. TODAS LAS CANDIDATAS JUNTAS + DICCIONARIO
# ---------------------------------------------------------------------
env_cand <- c(bio, topo, cob)
if (usar_ndvi) env_cand <- c(env_cand, ndvi)

# Dejamos solo celdas con dato en TODAS las capas (evita huecos luego).
completas <- !any(is.na(env_cand))
env_cand  <- mask(env_cand, completas, maskvalues = 0)
names(env_cand)
nlyr(env_cand)                        # numero de candidatas

# Diccionario en espanol (tablas, mapas y Entrega 2).
desc <- c(
  bio1  = "Temperatura media anual (C)",
  bio2  = "Rango diurno medio de temperatura (C)",
  bio3  = "Isotermalidad (bio2/bio7 x 100)",
  bio4  = "Estacionalidad de la temperatura (DE x 100)",
  bio5  = "Temp. maxima del mes mas calido (C)",
  bio6  = "Temp. minima del mes mas frio (C)",
  bio7  = "Rango anual de temperatura (bio5 - bio6)",
  bio8  = "Temp. media del trimestre mas lluvioso (C)",
  bio9  = "Temp. media del trimestre mas seco (C)",
  bio10 = "Temp. media del trimestre mas calido (C)",
  bio11 = "Temp. media del trimestre mas frio (C)",
  bio12 = "Precipitacion anual (mm)",
  bio13 = "Precip. del mes mas lluvioso (mm)",
  bio14 = "Precip. del mes mas seco (mm)",
  bio15 = "Estacionalidad de la precipitacion (CV)",
  bio16 = "Precip. del trimestre mas lluvioso (mm)",
  bio17 = "Precip. del trimestre mas seco (mm)",
  bio18 = "Precip. del trimestre mas calido (mm)",
  bio19 = "Precip. del trimestre mas frio (mm)",
  elev          = "Elevacion media (m s.n.m.)",
  pendiente     = "Pendiente media (grados)",
  sur           = "Orientacion al sur (-1 norte a +1 sur)",
  rugosidad     = "Rugosidad del terreno (TRI, m)",
  dist_quebrada = "Distancia media a quebradas (m)",
  dens_quebrada = "Fraccion de la celda con quebradas (0-1)",
  arboles       = "Cobertura de arboles (fraccion 0-1)",
  matorral      = "Cobertura de matorral (fraccion 0-1)",
  ndvi          = "NDVI medio anual (-1 a 1)"
)
desc[names(env_cand)]


# ---------------------------------------------------------------------
# 9. CORRELACION ENTRE CANDIDATAS
# ---------------------------------------------------------------------
# Muestra de pixeles del marco (el "ambiente disponible").
muestra <- spatSample(env_cand, size = 5000, method = "random",
                      na.rm = TRUE, as.df = TRUE)
dim(muestra)

r <- cor(muestra)                    # matriz de correlaciones
round(r[1:6, 1:6], 2)                # un vistazo (es muy grande)

# Con tantas variables, pairs() seria ilegible: usamos un DENDROGRAMA,
# que agrupa las variables segun que tan parecidas son.
# Distancia entre dos variables = 1 - |r|
#   (r = 0.9 -> distancia 0.1 -> se unen abajo en el arbol)
d     <- as.dist(1 - abs(r))
arbol <- hclust(d, method = "average")

plot(arbol, main = "Candidatas del peumo agrupadas por correlacion",
     xlab = "", sub = "", ylab = "1 - |r|")
abline(h = 1 - umbral, col = "red", lty = 2)
# Lo que se une POR DEBAJO de la linea roja tiene |r| > umbral:
# son "familias" de variables que dicen casi lo mismo.
# FIJATE: se mezclan familias de origen distinto? (p. ej. elev con
# temperaturas, o pendiente con rugosidad)

grupos <- cutree(arbol, h = 1 - umbral)
grupos                               # numero de familia de cada variable
table(grupos)


# ---------------------------------------------------------------------
# 10. SELECCION: PRIMERO LA ECOLOGIA, LUEGO LA ESTADISTICA
# ---------------------------------------------------------------------
# La estadistica dice QUE variables se repiten; nuestro conocimiento de
# la especie decide CUAL conservar. Lista de PRIORIDAD (hipotesis):
#
#   bio6          : heladas invernales -> limitan a un arbol mediterraneo
#   bio17         : lluvia del trimestre seco -> sequia estival
#   dist_quebrada : cercania a agua en el paisaje (refugio en quebradas)
#                   (o dens_quebrada, si elegiste "densidad" en la Parte 1)
#   sur           : laderas sombrias y humedas
#   bio5          : calor extremo de verano
#   bio12         : agua total disponible en el ano
#   arboles       : habitat de bosque (ojo: circularidad, Parte 7.1)
#   bio15         : que tan concentrada esta la lluvia en el ano
#   bio4          : estacionalidad termica (costa vs. interior)
#   rugosidad, pendiente : relieve general
#   matorral, bio1, bio2 : generales
#   elev          : indirecta (actua a traves del clima)
#
# dist_quebrada y sur tambien son topograficas, pero representan un
# MECANISMO concreto (humedad local); la elevacion no.
#
# OJO al armar TU lista: no incluyas variables que sean COMBINACIONES
# de otras de la lista (p. ej. bio7 = bio5 - bio6, o bio3, que se
# calcula con bio2 y bio7). Aunque ningun par supere el umbral, una
# combinacion repite informacion que ya esta en el modelo. En la
# Semana 9 veremos una herramienta que lo detecta: el VIF.
prioridad <- c("bio6", "bio17", "dist_quebrada", "dens_quebrada", "sur", "bio5", "bio12",
               "arboles", "bio15", "bio4", "rugosidad", "pendiente",
               "matorral", "bio1", "bio2", "elev")
prioridad <- intersect(prioridad, names(muestra))   # deja solo las que existen

# Regla (se lee como receta):
#   - la primera de la lista entra siempre;
#   - cada siguiente entra SOLO si su |r| con TODAS las ya elegidas
#     es menor que el umbral.
seleccion <- prioridad[1]

for (v in prioridad[-1]) {                    # recorre el resto
  r_max <- max(abs(r[v, seleccion]))          # su peor correlacion
  if (r_max < umbral) {
    seleccion <- c(seleccion, v)
    message("ENTRA       ", v, "  (|r| max = ", round(r_max, 2), ")")
  } else {
    message("QUEDA FUERA ", v, "  (|r| max = ", round(r_max, 2), ")")
  }
}

seleccion
desc[seleccion]


# ---------------------------------------------------------------------
# 11. EL SET FINAL DEL PEUMO
# ---------------------------------------------------------------------
env_sel <- env_cand[[seleccion]]     # [[ ]] con nombres elige capas
env_sel                              # revisa: resolucion = res_seg / 3600

plot(env_sel)

# Control visual: presencias sobre una variable elegida
plot(env_sel[[1]], main = paste("Presencias sobre", names(env_sel)[1]))
points(occ$lon, occ$lat, pch = 20, cex = 0.5)

# Guardamos para la Semana 7. La GRILLA (marco + pixel) viaja dentro
# de este archivo: las semanas siguientes la heredan sin configurar
# nada. En la Semana 7 generaremos un background NUEVO sobre esta
# grilla (el de la Semana 5 estaba en pixeles de ~4.5 km).
writeRaster(env_sel, "datos/env_peumo_sel.tif", overwrite = TRUE)

# Tabla final. Agregamos la |r| maxima de cada variable con las demas
# elegidas: todas deben quedar bajo el umbral.
r_sel <- abs(r[seleccion, seleccion])   # correlaciones entre elegidas
diag(r_sel) <- NA                        # sin la de cada una consigo misma
tabla_sel <- data.frame(
  variable    = seleccion,
  descripcion = desc[seleccion],
  r_max       = round(apply(r_sel, 1, max, na.rm = TRUE), 2)
)
tabla_sel
write.csv(tabla_sel, "datos/variables_seleccionadas.csv", row.names = FALSE)


# ---------------------------------------------------------------------
# 12. LA CORRELACION DEPENDE DEL MARCO
# ---------------------------------------------------------------------
# Medimos la correlacion DENTRO del marco del peumo. Que pasa en un
# area mas grande? Repetimos el calculo para TODO Chile, con el mismo
# clima (ya descargado) y la elevacion de Chile a 30".
bio_ch  <- worldclim_country("CHL", var = "bio", path = "datos/_wc")
elev_ch <- elevation_30s("CHL", path = "datos/_elev")
elev_ch <- resample(elev_ch, bio_ch)
names(bio_ch) <- paste0("bio", 1:19)

env_ch <- c(bio_ch[[c("bio1", "bio12")]], elev_ch)
names(env_ch) <- c("bio1", "bio12", "elev")
m_ch <- spatSample(env_ch, size = 5000, method = "random",
                   na.rm = TRUE, as.df = TRUE)
r_ch <- cor(m_ch)

comparacion <- data.frame(
  par         = c("bio1 - elev", "bio1 - bio12", "bio12 - elev"),
  marco_peumo = round(c(r["bio1", "elev"], r["bio1", "bio12"],
                        r["bio12", "elev"]), 2),
  todo_chile  = round(c(r_ch["bio1", "elev"], r_ch["bio1", "bio12"],
                        r_ch["bio12", "elev"]), 2)
)
comparacion

# PARA DISCUTIR EN GRUPO:
#  a) Cambia algun r de forma importante entre un marco y otro? Por que?
#     (Pista: en todo Chile se mezclan desierto, zona mediterranea,
#     bosque lluvioso y Patagonia.)
#  b) La seleccion de variables vale para TU marco. Si cambias el marco,
#     repite las Partes 9 y 10.
#  c) Si proyectamos el modelo a otra region o a otro clima, la
#     correlacion puede cambiar y el modelo equivocarse (Semana 14).
#  d) Con el peumo no conocemos "la verdad" de su nicho: por eso la
#     seleccion necesita un argumento ecologico, no solo un numero.


# ---------------------------------------------------------------------
# 13. FICHA RESUMEN
# ---------------------------------------------------------------------
message("=====================================================")
message(" SEMANA 6 completada  -  especie: Cryptocarya alba (peumo)")
message(" Resolucion de modelacion: ", res_seg, " segundos de arco")
message(" Celdas por capa: ", format(ncell(env_sel), big.mark = "."))
message(" Candidatas evaluadas: ", nlyr(env_cand))
message(" Familias con |r| > ", umbral, ": ", max(grupos))
message(" Variables seleccionadas (", length(seleccion), "): ",
        paste(seleccion, collapse = ", "))
message(" |r| maxima entre elegidas: ", max(tabla_sel$r_max))
message(" Archivos escritos en 'datos/':")
message("   - topo_peumo.tif               (relieve resumido)")
message("   - env_peumo_sel.tif            (insumo de la Semana 7)")
message("   - variables_seleccionadas.csv")
message("=====================================================")


# =====================================================================
#  MINI-DESAFIOS  (intenta antes de mirar las soluciones)
# ---------------------------------------------------------------------
#  D1. Cambia 'umbral' a 0.8 y repite las Partes 9 y 10. Cuantas
#      variables entran ahora? Cuales se suman?
#  D2. Pon "bio1" PRIMERO en 'prioridad' y repite la Parte 10. Cambia
#      el set final? Que te dice eso sobre lo "objetiva" que es la
#      seleccion?
#  D3. RESOLUCION: cambia res_seg a 150 (~4.5 km), borra
#      'datos/topo_peumo.tif' y corre de nuevo desde la Parte 4.
#      Cuantas celdas quedan? Cambia la seleccion? Que le pasa a
#      "sur" y a "dist_quebrada" a esa escala?
#  D4. Agrega "bio7" a 'prioridad' justo despues de "bio5" y repite
#      la Parte 10. Entra? Si entra, tiene sentido, sabiendo que
#      bio7 = bio5 - bio6?
#  D5. Compara tu APUESTA de la Parte 0 con 'seleccion'. Las que no
#      entraron, cayeron en la misma familia (Parte 9) que alguna
#      elegida?
# =====================================================================


# ---------------------------------------------------------------------
#  SOLUCIONES  (no espiar antes de intentar)
# ---------------------------------------------------------------------
# D1 -> umbral <- 0.8 ; repetir Partes 9 y 10. Suelen entrar mas
#       variables: mas informacion, pero tambien mas redundancia.
# D2 -> prioridad <- c("bio1", setdiff(prioridad, "bio1"))
#       Si bio1 entra primero, puede dejar fuera a bio6 (misma familia
#       termica). La estadistica no elige por nosotros: el ORDEN
#       (la ecologia) cambia el resultado.
# D3 -> res_seg <- 150 ; file.remove("datos/topo_peumo.tif") ; Partes 4+
#       (el DEM fino 'dem_peumo_fino.tif' se reutiliza: no se vuelve a bajar)
#       ~25 veces menos celdas. "sur" tiende a 0 (en 4.5 km hay laderas
#       de todas las orientaciones y se cancelan) y dist_quebrada se
#       vuelve casi uniforme: pierden su sentido ecologico. La
#       resolucion decide que variables PUEDEN funcionar.
# D4 -> prioridad <- append(prioridad, "bio7", after = which(prioridad == "bio5"))
#       Puede entrar: su |r| con bio6 y con bio5 por separado puede ser
#       < 0.7. Pero si bio5 y bio6 ya estan, bio7 NO aporta nada nuevo:
#       es su resta exacta. La correlacion por pares no lo ve; por eso
#       excluimos a mano las combinaciones (y en la Semana 9, el VIF).
# D5 -> intersect(c("tu", "apuesta"), seleccion) ; grupos[c("tu", "apuesta")]
# =====================================================================


# =====================================================================
#  PRACTICO · ENTREGA 2 · SELECCION DE VARIABLES AMBIENTALES (8%)
# ---------------------------------------------------------------------
#  Aplica esta clase a TU especie. Entrega un documento Quarto (.qmd +
#  .html renderizado) dentro de tu proyecto de R.
#
#  PASOS
#   1. RESOLUCION: elige 'res_seg' con los tres criterios de la
#      Parte 1 (extension, precision de registros, costo) y
#      justificalo en 2-3 frases.
#   2. TABLA DE HIPOTESIS (antes de mirar correlaciones): 4 a 8
#      variables candidatas con (a) mecanismo ecologico en una frase,
#      (b) respuesta esperada: sube / baja / optimo, (c) una referencia
#      o fuente que lo respalde (paper, libro, ficha de especie).
#   3. VARIABLE NO CLIMATICA (obligatoria, al menos una) con sentido
#      ecologico para tu especie. Puedes:
#        - usar una del script (sur, dist_quebrada, rugosidad,
#          arboles, matorral...), u
#        - traer una fuente propia (suelo con geodata::soil_world(),
#          otra clase de cobertura con landcover(), distancia a rios o
#          caminos, etc.).
#      Si es propia: documenta la fuente, recortala al marco y alineala
#      a la plantilla (resample con "average" si es mas fina que tu
#      pixel; "bilinear" si es mas gruesa; "near" si es categorica).
#   4. Dendrograma de correlacion con la linea del umbral y una frase
#      sobre las familias que encontraste.
#   5. Seleccion (Parte 10) con TU lista de prioridad (sin variables
#      que sean combinaciones de otras). Tabla final: variable,
#      descripcion y |r| maxima (Parte 11).
#   6. Mapas de las variables seleccionadas con tus presencias encima.
#   7. Reflexion (max. 150 palabras): que variable de tu hipotesis
#      quedo fuera por colinealidad y por cual fue "reemplazada"? Tu
#      variable no climatica entro? Por que si o por que no?
#
#  RUBRICA (8 puntos = 8% de la nota)
#   - Tabla de hipotesis: mecanismo + respuesta esperada + fuente .. 2
#   - Variable no climatica: justificacion ecologica y procesamiento
#     correcto (recorte, alineacion, escala) ........................ 2
#   - Correlacion y seleccion bien calculadas e interpretadas ...... 2
#   - Mapas legibles (titulos, unidades, presencias) ................ 1
#   - Reflexion + reproducibilidad (el .qmd renderiza sin errores) .. 1
#
#  El criterio central: que puedas JUSTIFICAR cada variable y la
#  resolucion, no que el set salga "perfecto".
#
#  IMPORTANTE: guarda tu tabla de hipotesis. En la Semana 9
#  compararas cada "respuesta esperada" con la curva de respuesta
#  que estime tu primer modelo.
# =====================================================================
#  Cierre: ya tienes presencias (Sem 5), una grilla de modelacion y un
#  set de variables justificado (Sem 6). La Semana 7 los une en el SET
#  DE ANALISIS: background nuevo, extract, tabla presencia-background
#  y train/test.
# =====================================================================
