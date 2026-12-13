Ejemplos del curso SDM (Geomática II) — peumo (Cryptocarya alba)
================================================================
Scripts de clase ordenados por paso. Úsalos como referencia para
adaptar tu pipeline de Callistochlora chloris (carpeta scripts/).

Orden de corrida
----------------
01  presencias y background
02  variables ambientales
03  set de análisis
04  BIOCLIM (primer modelo)
05  GLM y GAM
06  MaxEnt y Random Forest
07  preparar clima futuro   ← correr UNA vez antes de la sección 5 del paso 08
08  validación, ensamble y proyección

Notas
-----
- Están pensados para el peumo; cambia rutas y nombres a tu especie.
- Varios pasos descargan datos (GBIF, WorldClim): necesitan internet la 1ª vez.
- Trabajan con carpetas datos/ y resultados/ en la raíz del proyecto RStudio.
