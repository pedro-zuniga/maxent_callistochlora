Paso 08 — Validación, ensamble y proyección (Semanas 12–14)
===========================================================
Archivo: SDM_Semana12-14.R

Qué hace
--------
Cierra el ciclo de modelación SIN reajustar modelos (lee lo ya guardado):
  1. Extrae puntajes de los 5 modelos en train/test.
  2. Valida con AUC y TSS (umbral P10) → validacion.csv.
  3. Arma ensamble y mapa de desacuerdo entre modelos.
  4. Genera el mapa apto (binario) con el umbral elegido.
  5. (Opcional) Proyecta al clima futuro (requiere paso 07).

Entradas / salidas típicas
--------------------------
Requiere: set_analisis, variables, los 5 .tif/.rds de resultados/
          y, para la proyección, datos/env_peumo_2070.tif (paso 07).
Crea:     resultados/ensamble_peumo.tif, desacuerdo_peumo.tif,
          apto_peumo.tif y validacion.csv.

Para el trabajo final
---------------------
El mapa apto/final de aquí es el que cruzas con otra capa en el
análisis aplicado (scripts/06_analisis_aplicado.R del entregable).
