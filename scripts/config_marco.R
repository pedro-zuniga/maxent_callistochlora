# config_marco.R
# Polígono de distribución / área de estudio (Entrega 1+).
# Fuente única: edítalo aquí y vuelve a correr 01, descargar_ambiente y 02.

lon_min <- -74.0
lon_max <- -68.5
lat_min <- -40.0
lat_max <- -29.0

marco_descripcion <- paste(
  "Sur región de Atacama → norte región de Los Lagos;",
  "costa a Andes (caja administrativa aproximada)"
)

region_marco <- terra::ext(lon_min, lon_max, lat_min, lat_max)