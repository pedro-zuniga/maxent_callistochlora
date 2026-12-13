Paso 06 — MaxEnt y Random Forest (Semanas 10–11)
================================================
Archivo: SDM_Semana10_11.R

Qué hace
--------
Suma dos familias más de modelos (además de BIOCLIM, GLM y GAM):
  1. MaxEnt (maxnet): features (l/q/h) y regularización (regmult).
  2. Random Forest balanceado (sampsize con igual n de presencias y bg).
  3. Curvas de respuesta e importancia de variables.
  4. Mapas de idoneidad y evaluación conjunta de los cinco modelos.

Entradas / salidas típicas
--------------------------
Requiere: set_analisis, variables, y mapas/objetos de pasos 04–05.
Crea:     resultados/maxent_peumo.tif, rf_peumo.tif, .rds
          y eval_modelos.csv actualizado (cinco modelos).

Para tu especie
---------------
Documenta por qué eliges features/regmult y cómo interpretas la
importancia del RF frente a tus hipótesis ecológicas.
