# 02_variables.R
# Entrega 2 — variables ambientales y colinealidad.
# Entrada:  datos/variables/*.tif
# Salida:   resultados/tablas/colinealidad.csv
#           resultados/figuras/mapas_variables.png (opcional)

source("scripts/00_paquetes.R")

dir.create("datos/variables", recursive = TRUE, showWarnings = FALSE)
dir.create("resultados/tablas", recursive = TRUE, showWarnings = FALSE)
dir.create("resultados/figuras", recursive = TRUE, showWarnings = FALSE)

tifs <- list.files("datos/variables", pattern = "\\.tif$", full.names = TRUE)
if (length(tifs) == 0) {
  stop(
    "No hay rasters en datos/variables/.\n",
    "Coloca aquí las capas ambientales (.tif) alineadas (misma extensión, resolución y CRS)."
  )
}

vars <- terra::rast(tifs)
message("Stack de variables: ", paste(names(vars), collapse = ", "))

# Muestreo para matriz de correlación (colinealidad)
set.seed(123)
muestra <- terra::spatSample(vars, size = min(5000, terra::ncell(vars)),
                             method = "random", na.rm = TRUE, as.df = TRUE)
cor_mat <- cor(muestra, use = "pairwise.complete.obs")
cor_df <- as.data.frame(as.table(cor_mat))
names(cor_df) <- c("var1", "var2", "correlacion")
readr::write_csv(cor_df, "resultados/tablas/colinealidad.csv")

# Guardar stack (opcional; útil para pasos siguientes)
terra::writeRaster(
  vars,
  "datos/variables/stack_analisis.tif",
  overwrite = TRUE
)

message("Listo: colinealidad y stack guardados.")
message("Revisa pares con |r| > 0.7 y justifica la selección final de variables.")
