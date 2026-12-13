Paso 05 — Regresión: GLM y GAM (Semana 9)
=========================================
Archivo: SDM_Semana09.R

Qué hace
--------
Ajusta dos modelos de la familia de regresión:
  1. Prepara pesos para que el background sume lo mismo que las presencias.
  2. Explora GLM lineal vs cuadrático en una variable.
  3. Ajusta un GLM completo (términos lineales + cuadráticos).
  4. Ajusta un GAM con splines suaves (s(x, k = 4)).
  5. Compara curvas de respuesta GLM vs GAM.
  6. Predice mapas de idoneidad y evalúa.

Entradas / salidas típicas
--------------------------
Requiere: set_analisis + env_peumo_sel (paso 03) y bioclim (paso 04).
Crea:     resultados/glm_peumo.tif, gam_peumo.tif, .rds y eval_modelos.csv.

Para tu especie
---------------
Compara las curvas con tus hipótesis del paso 02 (sube / baja / óptimo).
