# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#  CURSO SDM · PREPARAR EL CLIMA FUTURO
#  Correr UNA VEZ, antes de la Seccion 5 de SDM_Semana12-14.R
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#  Requiere: datos/env_peumo_sel.tif (Sem 7)
#  Crea:     datos/env_peumo_2070.tif = las mismas variables, con el clima
#            2061-2080 (modelo MPI-ESM1-2-HR, escenario SSP2-4.5)
#
#  ANTES DE CORRERLO
#   - Abrir el mismo proyecto de RStudio de siempre (carpetas datos/ y resultados/).
#   - install.packages("geodata")   (una sola vez)
#   - Necesita internet. Descarga un archivo grande de WorldClim: puede
#     tardar varios minutos. Queda en datos/cmip6 y no se vuelve a bajar.
#   - Correr todo de una vez: Ctrl+Alt+R (Mac: Cmd+Option+R).
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~


# 1. DESCARGAR EL CLIMA FUTURO =========================================
# lon y lat: un punto dentro del area de estudio. Se baja la baldosa que lo contiene.
library(terra)
library(geodata)      # Si falta: install.packages("geodata")

env   <- rast("datos/env_peumo_sel.tif")
clima <- grep("^bio", names(env), value = TRUE)   # las variables climaticas

fut <- cmip6_tile(lon = -71, lat = -35, model = "MPI-ESM1-2-HR", ssp = "245",
                  time = "2061-2080", var = "bioc", path = "datos/cmip6")


# 2. AJUSTAR A NUESTRO MARCO ===========================================
# Mismas variables y misma grilla que hoy. Lo no climatico (relieve, cobertura) queda igual.
fut <- fut[[as.integer(sub("bio", "", clima))]]   # bio6 es la capa 6
names(fut) <- clima
fut <- project(crop(fut, ext(env) + 0.5), env, method = "bilinear")

fijas   <- setdiff(names(env), clima)
env_fut <- mask(c(fut, env[[fijas]])[[names(env)]], env[[1]])


# 3. REVISAR Y GUARDAR =================================================
# Hoy y futuro deben tener valores parecidos y el mapa no debe tener partes vacias.
data.frame(variable = clima,
           hoy      = global(env[[clima]], "mean", na.rm = TRUE)$mean,
           futuro   = global(fut, "mean", na.rm = TRUE)$mean)
plot(env_fut[[clima[1]]], main = paste(clima[1], "2061-2080"))

writeRaster(env_fut, "datos/env_peumo_2070.tif", overwrite = TRUE)


# ADAPTAR A TU ESPECIE (opcional: la proyeccion no va en la Entrega) ===
#  Linea 23   rast("datos/env_peumo_sel.tif")  -> tu raster de variables
#  Linea 26   lon = -71, lat = -35             -> un punto en el centro de tu area
#  Linea 47   "datos/env_peumo_2070.tif"       -> cambia "peumo" por tu especie
#
#  Tus variables climaticas deben llamarse bio1, bio2, ... (como en la Semana 6).
#  Si el mapa de la Seccion 3 sale con una parte vacia, tu area cruza dos
#  baldosas: avisa al equipo docente.
