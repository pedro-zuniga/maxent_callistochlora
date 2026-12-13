Paso 02 — Variables ambientales (Semana 6)
==========================================
Archivo: SDM_Semana06.R

Qué hace
--------
Pasa del ambiente exploratorio del paso 01 al set con el que modelarás:
  1. Define la resolución de modelación (tamaño de píxel).
  2. Arma candidatas: clima, topografía, cobertura vegetal (y opcional NDVI).
  3. Mide colinealidad (correlación entre variables).
  4. Selecciona combinando ecología + estadística.
  5. Guarda el set final para el paso 03.

Entradas / salidas típicas
--------------------------
Requiere: datos/env_peumo.tif y datos/presencias_limpias.csv (paso 01).
Crea:     datos/env_peumo_sel.tif (variables seleccionadas).
Primera vez: descarga clima ~1 km, elevación ~90 m y cobertura; puede tardar
15–30 min y ocupar ~1–2 GB.

Para tu especie
---------------
Antes de correr: apuesta 4 variables limitantes (al menos una no climática)
y la forma esperada de respuesta (sube / baja / óptimo). Eso alimenta
hipótesis del informe y se compara luego con las curvas.
