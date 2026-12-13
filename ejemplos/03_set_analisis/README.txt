Paso 03 — Set de análisis (Semana 7)
====================================
Archivo: SDM_Semana07.R

Qué hace
--------
Junta presencias (paso 01) y variables (paso 02) en UNA tabla que verán
todos los modelos siguientes:
  - Revisa presencias fuera del marco y duplicadas en la misma celda.
  - Genera un background nuevo sobre la grilla de modelación.
  - Extrae valores ambientales en presencias y background.
  - Parte en train / test (y folds / bloques espaciales para validación).

Entradas / salidas típicas
--------------------------
Requiere: datos/presencias_limpias.csv y datos/env_peumo_sel.tif.
Crea:     datos/set_analisis.csv (y objetos auxiliares de partición).
No descarga nada.

Para tu especie
---------------
Ajusta n_bg, prop_test, k y tamaño de bloques en la sección de parámetros.
Esta tabla es la base de los pasos 04 a 08.
