Trabajo Final — Geomática II · Modelación de la Distribución de Especies
=========================================================================
Especie: Callistochlora chloris (abeja joya / abeja verde esmeralda)
Estudiante: Victoria Fuentes
Curso: Geomática II
Fecha: 2026

Estructura de la carpeta (según pauta del trabajo final)
--------------------------------------------------------
trabajo_final_fuentes/         ← al entregar, renombra esta carpeta así
  informe.pdf                  ← informe escrito final (aún por agregar)
  README.txt                   ← este archivo
  scripts/                     ← scripts .R de TU especie (orden de ejecución)
  ejemplos/                    ← scripts de clase (peumo), ordenados por paso 01–08
  datos/                       ← presencias, variables y capas del análisis aplicado
  resultados/                  ← mapas, tablas y figuras generados por el código

Cómo reproducir
---------------
1. Abrir RStudio en esta carpeta (Session → Set Working Directory → To Source File Location
   o File → Open Project si usas un .Rproj).
2. Session → Restart R
3. Correr los scripts en el orden indicado abajo.
4. Los mapas y tablas del informe deben aparecer en resultados/.

Orden de ejecución
------------------
01  scripts/01_presencias.R
      Limpia y filtra registros de presencia (Entrega 1).
      Entrada:  datos/presencias/presencias_crudas.csv
      Salida:   datos/presencias/presencias_limpias.csv
                resultados/figuras/mapa_presencias.png

     (opcional, fuera del pipeline numerado)
     scripts/descargar_ambiente.R
      Descarga variables a la carpeta datos/ (geodata + opcional GEE y Zenodo).
      Cuadro de confirmación antes de bajar. Ver datos/CREDENCIALES_GEE.txt.
      Entrada:  presencias limpias; EARTHENGINE_PROJECT si usas GEE (NDVI/SAVI).
      Fuentes:  WorldClim, SRTM/topo, WorldCover; GEE Sentinel-2; CLSoilMaps
                https://zenodo.org/records/7464210 (recorte al polígono de 01).
      Salida:   datos/variables/env_candidatas.tif (todas las capas; filtrar después)
                datos/_gee/, datos/suelo/, caches _wc/_srtm/_lc/_zenodo/
      Corre una vez (o al cambiar marco/resolución), luego paso 02.

02  scripts/02_variables.R
      Alinea candidatas y mide colinealidad. Aún no filtra.
      Entrada:  datos/variables/env_candidatas.tif
      Salida:   datos/variables/stack_candidatas.tif
                resultados/tablas/colinealidad.csv
                resultados/figuras/mapas_variables.png
      Después: elige capas y guarda datos/variables/stack_analisis.tif (set final).

03  scripts/03_set_analisis.R
      Define área de estudio, background y partición train/test (Evaluación 1).
      Entrada:  datos/presencias/presencias_limpias.csv
                datos/variables/
      Salida:   datos/presencias/train.csv
                datos/presencias/test.csv
                datos/presencias/background.csv

04  scripts/04_modelos.R
      Ajusta al menos 3 modelos de familias distintas (Entregas 3 y 4).
      Entrada:  set de análisis (paso 03) + variables
      Salida:   resultados/tablas/metricas_modelos.csv
                resultados/mapas/pred_*.tif
                resultados/figuras/curvas_respuesta.png

05  scripts/05_validacion_ensamble.R
      Validación (AUC, sens, esp, TSS con umbral P10), ensamble y desacuerdo
      (Entrega 5). Elige el mapa final.
      Entrada:  salidas del paso 04 + test
      Salida:   resultados/tablas/validacion.csv
                resultados/mapas/mapa_final.tif
                resultados/mapas/mapa_apto.tif
                resultados/mapas/desacuerdo.tif
                resultados/figuras/mapa_final.png

06  scripts/06_analisis_aplicado.R
      Cruza el mapa final/apto con la capa del análisis aplicado y responde
      la pregunta con cifras (superficies, %, sitios).
      Entrada:  resultados/mapas/mapa_apto.tif
                datos/aplicado/  (capa auxiliar: AP, uso de suelo, comunas, etc.)
      Salida:   resultados/tablas/analisis_aplicado.csv
                resultados/mapas/cruzamiento.tif
                resultados/figuras/analisis_aplicado.png

Requisitos de software
----------------------
- R >= 4.x y RStudio
- Paquetes: ver scripts/00_paquetes.R (se instalan si faltan)

Rutas
-----
Todos los scripts usan rutas relativas desde la raíz de esta carpeta
(ej. "datos/presencias/presencias_limpias.csv"). No uses rutas absolutas
tipo C:/Users/...

Datos pesados
-------------
Si los rasters no caben en la entrega, súbelos a una carpeta compartida y
deja el enlace aquí:

  [PENDIENTE: pegar enlace Drive / OneDrive / etc.]

Archivos aún por completar
--------------------------
- informe.pdf
- video (.mp4 o enlace)
- datos reales en datos/
- pregunta aplicada validada con el equipo docente
- completar/ajustar los scripts según tus entregas 1–5
