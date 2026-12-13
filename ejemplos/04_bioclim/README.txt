Paso 04 — Envoltorio climático / BIOCLIM (Semana 8)
===================================================
Archivo: SDM_Semana08.R

Qué hace
--------
Ajusta el PRIMER modelo del curso: BIOCLIM.
  - Idea: la especie vive dentro de un rango por variable → "caja" en
    el espacio ambiental (E).
  - Primero se calcula a mano; luego con el paquete predicts.
  - Evalúa el mapa apto y guarda métricas básicas.

Entradas / salidas típicas
--------------------------
Requiere: datos/set_analisis.csv y datos/env_peumo_sel.tif (paso 03).
Crea:     resultados/bioclim_peumo.tif y resultados/eval_bioclim.csv.

Nota conceptual
---------------
BIOCLIM se ajusta SOLO con presencias de train (no usa background para
aprender). El background sirve para dibujar el ambiente disponible y
medir % de mapa apto. Desde el paso 05 los modelos sí usan ambos.
