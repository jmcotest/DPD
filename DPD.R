rm(list=ls(all=TRUE))
library(writexl)
#Generando estructuras de carpetas
# Eliminar la carpeta salidas y todo su contenido
if (dir.exists(file.path(".", "salidas"))) {
  unlink(file.path(".", "salidas"), recursive = TRUE)
}

# Crear nuevamente las carpetas
for (carpeta in c("graficos", "excel", "pdf", "html")) {
  dir.create(
    file.path(".", "salidas", carpeta),
    recursive = TRUE,
    showWarnings = FALSE
  )
}
dir.create(file.path(".","script"),showWarnings = FALSE, recursive=TRUE)
dir.create(file.path(".","rmd"),showWarnings = FALSE, recursive=TRUE)
dir.create(file.path(".","qmd"),showWarnings = FALSE, recursive=TRUE)
dir.create(file.path(".","BD"),showWarnings = FALSE, recursive=TRUE)

# Construcción del data.frame
rendimiento_avena <- c(
  # Vicland (1) - Bloques 1 al 4
  42.9, 53.8, 49.5, 44.4,
  41.6, 58.5, 53.8, 41.8,
  28.9, 43.9, 40.7, 28.3,
  30.8, 46.3, 39.4, 34.7,
  
  # Vicland (2) - Bloques 1 al 4
  53.3, 57.6, 59.8, 64.1,
  69.6, 69.6, 65.8, 57.4,
  45.4, 42.4, 41.4, 44.1,
  35.1, 51.9, 45.4, 51.6,
  
  # Clinton - Bloques 1 al 4
  62.3, 63.4, 64.5, 63.6,
  58.5, 50.4, 46.1, 56.1,
  44.6, 45.0, 62.6, 52.7,
  50.3, 46.7, 50.3, 51.8,
  
  # Branch - Bloques 1 al 4
  75.4, 70.3, 68.8, 71.6,
  65.6, 67.3, 65.3, 69.4,
  54.0, 57.6, 45.6, 56.6,
  52.7, 58.5, 51.0, 47.4
)

# Definición de los factores
factor_A <- rep(c("Vicland (1)", "Vicland (2)", "Clinton", "Branch"), each = 16)
bloques <- rep(rep(1:4, each = 4), times = 4)
factor_B <- rep(c("Control", "Ceresan M", "Panogen", "Agrox"), times = 16)

# Creación de la estructura final
datos_avena <- data.frame(
  Bloque = as.factor(bloques),
  Semilla = as.factor(factor_A),         # Parcela principal (Factor A)
  Tratamiento = as.factor(factor_B),     # Subparcela (Factor B)
  Rendimiento = rendimiento_avena        # Variable de respuesta
)
