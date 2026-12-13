Variables ambientales
=====================
Coloca aquí los rasters (.tif) alineados (misma extensión, resolución y CRS).

Opción recomendada: correr scripts/descargar_ambiente.R (después del paso 01).
Eso genera env_candidatas.tif con clima, topografía, cobertura, y opcionalmente
NDVI/SAVI (Google Earth Engine) y suelos CLSoilMaps/Zenodo recortados al polígono.

Carpetas relacionadas en datos/:
  _wc, _srtm, _lc     caches geodata
  _gee                 NDVI/SAVI exportados
  _zenodo/CLSoilMaps   ZIP Zenodo (7464210) y extracción parcial
  suelo/               capas de suelo ya recortadas al AOI

Orden:
  1) descargar_ambiente.R  →  env_candidatas.tif (todas las capas)
  2) 02_variables.R        →  stack_candidatas.tif + colinealidad.csv
  3) Tú filtras (ecología + |r|) y guardas stack_analisis.tif
  4) 03_set_analisis.R     →  solo lee stack_analisis.tif

Justifica cada variable del set final (sube / baja / óptimo).
