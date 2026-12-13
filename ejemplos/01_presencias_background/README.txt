Paso 01 — Presencias y background (Semana 5)
============================================
Archivo: SDM_Semana05.R

Qué hace
--------
Arma el flujo real de datos de la especie:
  1. Baja ocurrencias desde GBIF y las limpia (coordenadas, país, errores).
  2. Define el MARCO de estudio a partir de la especie (no al revés).
  3. Genera un ambiente PRELIMINAR / exploratorio para ese marco.
  4. Genera puntos de background (trasfondo).

Entradas / salidas típicas
--------------------------
Crea/usa: datos/ (p. ej. peumo_gbif_crudo.csv, presencias_limpias.csv,
          env_peumo.tif, background.csv).
Requiere internet la primera vez (GBIF y, si no están cacheadas, WorldClim).

Para tu especie
---------------
Sustituye "Cryptocarya alba" / peumo por Callistochlora chloris y ajusta
filtros geográficos. El detalle de variables (colinealidad) viene en el paso 02.
