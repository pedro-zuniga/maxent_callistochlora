# 00_paquetes.R
# Instala (si falta) y carga los paquetes usados en el pipeline.
# Correr una vez al inicio de la sesión, o source()-arlo desde los demás scripts.

paquetes <- c(
  "terra",
  "sf",
  "dplyr",
  "readr",
  "ggplot2",
  "dismo",
  "randomForest",
  "maxnet",
  "PresenceAbsence",
  "corrplot"
)

instalar_si_falta <- function(pkgs) {
  faltan <- pkgs[!pkgs %in% rownames(installed.packages())]
  if (length(faltan) > 0) {
    message("Instalando: ", paste(faltan, collapse = ", "))
    install.packages(faltan, dependencies = TRUE)
  }
}

instalar_si_falta(paquetes)
invisible(lapply(paquetes, library, character.only = TRUE))

# Asegura que el working directory sea la raíz del entregable
# (carpeta que contiene scripts/, datos/, resultados/).
if (basename(getwd()) == "scripts") {
  setwd("..")
}

message("Paquetes listos. WD: ", getwd())
