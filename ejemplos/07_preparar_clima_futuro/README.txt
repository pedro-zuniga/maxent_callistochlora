Paso 07 — Preparar clima futuro (auxiliar)
==========================================
Archivo: SDM_Preparar_Clima_Futuro.R

Qué hace
--------
Correr UNA vez, antes de la sección 5 del paso 08.
  1. Descarga clima futuro CMIP6 (WorldClim / geodata):
       modelo MPI-ESM1-2-HR, escenario SSP2-4.5, periodo 2061–2080.
  2. Recorta/reproyecta a la misma grilla que tus variables actuales.
  3. Mantiene fijas las capas no climáticas (relieve, cobertura).
  4. Guarda el stack futuro para proyectar el modelo.

Entradas / salidas típicas
--------------------------
Requiere: datos/env_peumo_sel.tif (variables actuales).
Crea:     datos/env_peumo_2070.tif
Necesita internet y geodata; la descarga puede tardar varios minutos.

Para tu especie
---------------
Cambia la ruta del raster, un punto (lon, lat) dentro de tu área, y el
nombre del archivo de salida. Las bioclimáticas deben llamarse bio1, bio2, …
Si el área cruza dos baldosas de WorldClim y sale un mapa a medias,
avisa al equipo docente.
