# =====================================================================
#  CURSO SDM  ·  SEMANA 5 · PRESENCIAS Y BACKGROUND . HJHP FCFCN UCHILE
#  Modelacion de la Distribucion de Especies (Geomatica II)
# ---------------------------------------------------------------------
#  Objetivo de hoy: aprender el flujo REAL de datos de una especie:
#    (1) bajar ocurrencias desde GBIF y limpiarlas,
#    (2) definir el MARCO de estudio propio de la especie,
#    (3) generar un ambiente PRELIMINAR para ese marco,
#    (4) generar los puntos de "background" (trasfondo).
#
#  Idea clave: los datos mandan. El marco de estudio y el ambiente los
#  define LA ESPECIE, no al reves. Aqui construimos capas ambientales
#  propias del PEUMO (Cryptocarya alba), distintas de las de la especie
#  virtual. Son preliminares/exploratorias: el detalle de variables
#  ambientales (colinealidad, seleccion) lo veremos la Semana 6.
#
#  Especie de la clase: Cryptocarya alba, el PEUMO -arbol nativo del
#  bosque esclerofilo de Chile central (Lauraceae)-.
#
#  Como usarlo: ejecuta linea por linea con Ctrl+Enter (Cmd+Enter en Mac).
#  Requiere INTERNET la primera vez (GBIF y, si no estan cacheadas,
#  las capas de WorldClim).
# =====================================================================


# ---------------------------------------------------------------------
# 0. PREPARAR LA SESION
# ---------------------------------------------------------------------
library(terra)    # rasters y puntos espaciales
library(geodata)  # bajar ocurrencias (GBIF) y clima (WorldClim)
library(dplyr)    # manejo comodo de tablas

set.seed(2025)                       # reproducibilidad (muestreo del background)
dir.create("datos", showWarnings = FALSE)


# ---------------------------------------------------------------------
# 1. DESCARGAR EL PEUMO DESDE GBIF
# ---------------------------------------------------------------------
# Buen habito: primero preguntamos CUANTOS registros hay, sin bajarlos.
sp_occurrence("Cryptocarya", "alba", download = FALSE)

# Reproducibilidad: bajamos UNA vez y congelamos un "snapshot" en disco.
# En adelante todos leen el MISMO archivo (GBIF cambia con el tiempo).
snapshot <- "datos/peumo_gbif_crudo.csv"

if (file.exists(snapshot)) {
  occ_crudo <- read.csv(snapshot)
  message("Snapshot encontrado: se lee de disco.")
} else {
  # geo = TRUE  -> solo registros con coordenadas.
  # removeZeros = FALSE -> dejamos los (0,0) para verlos y eliminarlos
  #                        nosotros mas abajo (es didactico).
  occ_crudo <- sp_occurrence("Cryptocarya", "alba",
                             geo = TRUE, removeZeros = FALSE)
  keep <- intersect(c("species", "lon", "lat", "year", "basisOfRecord",
                      "country", "ISO2"), names(occ_crudo))
  occ_crudo <- occ_crudo[, keep]
  write.csv(occ_crudo, snapshot, row.names = FALSE)
  message("Descargado de GBIF y guardado en ", snapshot)
}


# ---------------------------------------------------------------------
# 2. EXPLORAR LOS DATOS CRUDOS (mirar antes de tocar)
# ---------------------------------------------------------------------
dim(occ_crudo)
names(occ_crudo)
head(occ_crudo)
table(occ_crudo$country)             # revela registros de otros paises

# Mapa crudo CON un mundo de referencia detras: asi vemos si hay puntos
# fuera de Chile (cultivos, jardines botanicos, errores de digitacion).
# world() baja los limites de paises (se cachea la primera vez).
wrld <- world(resolution = 5, path = "datos/_wrld")   # SpatVector de paises

plot(wrld, col = "grey90", border = "grey70",
     main = "Peumo crudo (GBIF) con mundo de referencia")
points(occ_crudo$lon, occ_crudo$lat, pch = 19, cex = 0.5, col = "red")
# Lo esperable: casi todo el rojo concentrado en Chile central. Si ves
# puntos rojos sueltos en otros continentes, son registros a descartar.


# ---------------------------------------------------------------------
# 3. LIMPIEZA POR ATRIBUTOS (antes de tener el ambiente)
# ---------------------------------------------------------------------
n0 <- nrow(occ_crudo)                # conteo inicial, para reportar
n0
# --- 3.1 Coordenadas faltantes, elimimos esos registros --------------
occ_1 <- occ_crudo[complete.cases(occ_crudo[, c("lon", "lat")]), ]
dim(occ_1)
# --- 3.2 Ceros sospechosos (los inspeccionamos) ----------------------
subset(occ_1, lon == 0 | lat == 0) # si hay, ver script "eliminar_coors_ceros"

# --- 3.3 Recorte por el RANGO CONOCIDO de la especie -----------------
# El peumo es un arbol de Chile central. Usamos una caja GENEROSA de su
# distribucion conocida (aprox. Coquimbo por el norte hasta La Araucania
# por el Sur, y desde la costa hasta la precordillera) para descartar
# registros del extranjero y los ceros de una sola pasada.
# ESTE es el paso "considerando lo que se sabe de la especie".
# Regla: mejor pecar de generoso. Botar un registro real es peor que
# dejar algo de area de mas (el marco de estudio se ajusta despues).
lon_min <- -74; lon_max <- -69.5     # oeste hasta la costa; este hasta la precordillera
lat_min <- -40.5; lat_max <- -30.5     # sur amplio (limite austral); norte hasta Coquimbo
occ_2 <- occ_1 %>%
  filter(lon >= lon_min, lon <= lon_max,
         lat >= lat_min, lat <= lat_max)
message("Tras recorte por rango conocido: ", nrow(occ_2), " de ", n0)

# Mapa de referencia del AREA RECORTADA: acercamos la vista a Chile central.
# Recortamos el mundo a una ventana alrededor de la caja; asi no aparece
# tanto territorio vacio (Argentina/Atlantico) rellenando el costado.
vista <- ext(lon_min - 4, lon_max + 2, lat_min - 1, lat_max + 1)
wrld_zoom <- crop(wrld, vista)

plot(wrld_zoom, col = "grey90", border = "grey70",
     main = "Area recortada: rango conocido del peumo")
rect(lon_min, lat_min, lon_max, lat_max, border = "red", lwd = 2)  # la caja
points(occ_1$lon, occ_1$lat, pch = 19, cex = 0.5, col = "red")     # todos
points(occ_2$lon, occ_2$lat, pch = 19, cex = 0.5, col = "blue")    # los que quedan
legend(x = -65, y = -30, legend = c("Descartados", "Conservados", "Caja"),
       col = c("red", "blue", "red"), pch = c(19, 19, NA),
       lty = c(NA, NA, 1), bg = "white", cex = 0.8, xpd = TRUE)

# --- 3.4 Duplicados exactos de coordenadas ---------------------------
occ_sano <- occ_2[!duplicated(occ_2[, c("lon", "lat")]), ]
message("Tras quitar duplicados exactos: ", nrow(occ_sano))
# 'occ_sano' aun puede tener redundancia por pixel; eso lo resolvemos
# DESPUES de construir la grilla ambiental (Parte 5), porque el "pixel"
# lo define el ambiente.


# ---------------------------------------------------------------------
# 4. DEFINIR EL MARCO DE ESTUDIO DEL PEUMO
# ---------------------------------------------------------------------
# El marco = caja envolvente de las presencias sanas + un margen. El
# margen da "aire" para que el modelo vea ambiente disponible alrededor.
margen <- 1.0                          # grados (~110 km); ajustable

region_peumo <- ext(
  min(occ_sano$lon) - margen, max(occ_sano$lon) + margen,
  min(occ_sano$lat) - margen, max(occ_sano$lat) + margen
)
region_peumo                           # revisar los limites obtenidos
lines(region_peumo, col = "darkgreen", lwd = 2)

# ---------------------------------------------------------------------
# 5. AMBIENTE PRELIMINAR DEL PEUMO (recortado a su marco)
# ---------------------------------------------------------------------
# Bajamos WorldClim y elevacion a ~4.5 km. Si ya corriste el script
# maestro, estos tiles estan cacheados y esto es casi instantaneo.
bio  <- worldclim_global(var = "bio", res = 2.5, path = "datos/_wc")
elev <- elevation_global(res = 2.5, path = "datos/_elev")

# Recorte al MARCO DEL PEUMO (no al de la especie virtual).
bio  <- crop(bio,  region_peumo)
elev <- crop(elev, region_peumo)
elev <- resample(elev, bio)            # alinear a la misma grilla

# Elegimos 3 variables intuitivas (preliminares). En la Semana 6
# ampliaremos el set y trataremos colinealidad y seleccion.
#   bio1  = temperatura media anual   |  bio12 = precipitacion anual
env <- c(bio[[1]], bio[[12]], elev)
names(env) <- c("temp", "precip", "elev")

plot(env, main = c("temp", "precip", "elev"))
writeRaster(env, "datos/env_peumo.tif", overwrite = TRUE)   # ambiente propio del peumo


# ---------------------------------------------------------------------
# 6. LIMPIEZA POR GRILLA: 1 PRESENCIA POR PIXEL(a definir)
# ---------------------------------------------------------------------
# Dos puntos en el mismo pixel comparten el mismo ambiente: aportan lo
# mismo. Ahora que TENEMOS la grilla, reducimos a un punto por celda.
celda <- cellFromXY(env, as.matrix(occ_sano[, c("lon", "lat")]))
occ_limpio <- occ_sano[!duplicated(celda), ]
message("Presencias finales (1 por pixel): ", nrow(occ_limpio))

# Comparacion visual: crudo vs limpio, sobre el ambiente del peumo.
par(mfrow = c(1, 2))
plot(env[["temp"]], main = paste0("Crudo (", n0, ")"))
points(occ_crudo$lon, occ_crudo$lat, pch = 19, cex = 0.4)
plot(env[["temp"]], main = paste0("Limpio (", nrow(occ_limpio), ")"))
points(occ_limpio$lon, occ_limpio$lat, pch = 19, cex = 0.5, col = "blue")
par(mfrow = c(1, 1))


# ---------------------------------------------------------------------
# 7. GENERAR EL BACKGROUND (TRASFONDO)
# ---------------------------------------------------------------------
# Puntos al azar en el marco para describir el ambiente DISPONIBLE (no son
# ausencias). Regla practica: muy numerosos vs presencias (1:100 a 1:1000;
# Van Proosdij et al. 2016). Usamos un numero fijo manejable para la demo.
n_background <- 5000

bg_pts <- spatSample(env, size = n_background, method = "random",
                     na.rm = TRUE, as.points = TRUE)     # na.rm evita el mar
bg <- as.data.frame(geom(bg_pts))[, c("x", "y")]
names(bg) <- c("lon", "lat")

# Buena practica: que el background NO caiga en celdas con presencia.
celda_pres <- cellFromXY(env, as.matrix(occ_limpio[, c("lon", "lat")]))
celda_bg   <- cellFromXY(env, as.matrix(bg[, c("lon", "lat")]))
bg <- bg[!(celda_bg %in% celda_pres), ]
message("Background generado: ", nrow(bg), " puntos")


# ---------------------------------------------------------------------
# 8. MAPA FINAL: PRESENCIAS + BACKGROUND
# ---------------------------------------------------------------------
plot(env[["temp"]], main = "Peumo: presencias (azul) y background (gris)")
points(bg$lon, bg$lat, pch = ".", col = "red")
points(occ_limpio$lon, occ_limpio$lat, pch = 19, cex = 0.6, col = "blue")


# ---------------------------------------------------------------------
# 9. GUARDAR PARA LAS PROXIMAS SEMANAS
# ---------------------------------------------------------------------
write.csv(occ_limpio[, c("lon", "lat")], "datos/presencias_limpias.csv",
          row.names = FALSE)
write.csv(bg, "datos/background.csv", row.names = FALSE)

# Tabla combinada con columna 'pb': 1 = presencia, 0 = background.
pb <- rbind(
  data.frame(occ_limpio[, c("lon", "lat")], pb = 1),
  data.frame(bg[,        c("lon", "lat")], pb = 0)
)
View(pb)  # 1 para presencia; 0 para Bavkground
write.csv(pb, "datos/presencia_background.csv", row.names = FALSE)


# ---------------------------------------------------------------------
# 10. TU PROYECTO: REPITE EL FLUJO CON TU ESPECIE
# ---------------------------------------------------------------------
# El mismo camino sirve para cualquier especie:
#   1. sp_occurrence("TuGenero", "tuespecie", download = FALSE)  # cuenta
#   2. Baja con geo = TRUE y congela tu snapshot.
#   3. Limpia por atributos: faltantes -> ceros -> RANGO CONOCIDO de TU
#      especie (ajusta lon_min/lon_max/lat_min/lat_max a su distribucion).
#   4. Define tu marco (caja envolvente + margen) y recorta TU ambiente.
#   5. Adelgaza por pixel, genera background y guarda.
# OJO: GBIF pide citar la descarga. Anota fecha y consulta para el informe.


# ---------------------------------------------------------------------
# 11. PUENTE A LA ESPECIE VIRTUAL (proximas semanas)
# ---------------------------------------------------------------------
# Con datos reales nunca conocemos la "verdad". Por eso en la Semana 6/7
# volveremos a 'Nothofagus virtualis', cuyo nicho SI definimos, para
# comprobar si nuestras decisiones recuperan esa verdad. Nota que la
# virtual y el peumo viven en marcos distintos y en archivos distintos
# (env_chile_central.tif vs env_peumo.tif): son casos paralelos.


# ---------------------------------------------------------------------
# 12. ENTREGA 1  ·  OCURRENCIAS + MAPA   (8% de la nota)
# ---------------------------------------------------------------------
# Sube a la plataforma un documento Quarto (.qmd) renderizado a HTML o PDF
# que documente el trabajo de TU especie (no el peumo del ejemplo).
#
# Debe incluir:
#   1. Nombre de tu especie y fecha de la descarga desde GBIF (para citar).
#   2. El mapa mundial de referencia con los registros crudos (Parte 2).
#   3. El mapa del area recortada mostrando que descartaste y por que
#      (Parte 3.3): registros fuera de rango, ceros, duplicados.
#   4. Una TABLA DE AUDITORIA con el conteo en cada paso:
#         crudos -> tras rango conocido -> sin duplicados -> 1 por pixel.
#      Y una frase justificando cada decision (esto es lo que mas pesa).
#   5. El mapa final de presencias limpias + background (Parte 8).
#
# Rubrica (8 pts en total):
#   - Descarga reproducible y snapshot citado ............... 2 pts
#   - Limpieza correcta y JUSTIFICADA (la tabla de auditoria)  3 pts
#   - Background bien generado (numero y logica) ........... 1 pt
#   - Mapas claros y bien rotulados ........................ 2 pts
#
# Criterio central: no se evalua que los datos salgan "perfectos", sino
# que puedas EXPLICAR cada decision de limpieza. Un registro botado sin
# justificacion resta; un registro dudoso conservado y argumentado, no.


# ---------------------------------------------------------------------
# 13. FICHA RESUMEN
# ---------------------------------------------------------------------
message("=====================================================")
message(" SEMANA 5 completada  -  especie: Cryptocarya alba (peumo)")
message(" Registros crudos (GBIF): ", n0)
message(" Presencias limpias:      ", nrow(occ_limpio))
message(" Background:              ", nrow(bg))
message(" Marco de estudio (lon/lat): ",
        round(region_peumo[1], 2), " a ", round(region_peumo[2], 2), " | ",
        round(region_peumo[3], 2), " a ", round(region_peumo[4], 2))
message(" Archivos escritos en 'datos/':")
message("   - peumo_gbif_crudo.csv        (snapshot GBIF)")
message("   - env_peumo.tif              (ambiente propio del peumo)")
message("   - presencias_limpias.csv")
message("   - background.csv")
message("   - presencia_background.csv    (insumo de la Semana 7)")
message("=====================================================")


# =====================================================================
#  MINI-DESAFIOS  (intenta antes de mirar las soluciones)
# ---------------------------------------------------------------------
#  D1. Cambia 'margen' a 0.25 y vuelve a correr desde la Parte 4. Como
#      cambia el marco y el mapa? Que pasa con el background?
#  D2. Cuantos registros crudos caian FUERA del rango conocido? Pista:
#      n0 menos el nrow tras la Parte 3.3.
#  D3. Hay sesgo temporal? Mira table(occ_2$year): hay mas registros
#      recientes que antiguos?
#  D4. Reto: agrega bio5 (temp max del mes mas calido, capa 5) al 'env'
#      y vuelve a graficar. Pista: env <- c(env, bio[[5]]); names(...).
# =====================================================================


# ---------------------------------------------------------------------
#  SOLUCIONES  (no espiar antes de intentar)
# ---------------------------------------------------------------------
# D1  -> margen <- 0.25 ; repetir Partes 4 a 8. Marco mas ajustado,
#        menos ambiente "de contexto" alrededor de las presencias.
# D2  -> n0 - nrow(occ_2)
# D3  -> table(occ_2$year)
# D4
# env <- c(env, bio[[5]]); names(env)[4] <- "temp_max"
# plot(env)
# =====================================================================
#  Cierre: ya tienes presencias limpias, background y un ambiente
#  preliminar PROPIO del peumo. La Semana 6 profundiza en las VARIABLES
#  AMBIENTALES: mas capas, colinealidad y seleccion. Guarda 'datos/'.
# =====================================================================
