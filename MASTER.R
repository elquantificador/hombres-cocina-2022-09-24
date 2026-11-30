# ============================================================
# Reproducir el artículo
# Author: Christian Salas Márquez
# Purpose: Ejecutar en orden los scripts de limpieza y análisis desde la
#   raíz del repositorio. Ver el artículo es un paso aparte, documentado
#   en README.md.
# Inputs:  Los scripts de code/cleaning y code/analysis; las bases del INEC
#   versionadas en data/raw
# Outputs: data/raw (base EUT 2012 extraída), data/final y outputs/
# ============================================================

# 0. Setup ----

library(purrr)

pipeline_scripts <- c(
  "code/cleaning/00_download_eut_2012.R",
  "code/cleaning/01_clean_uso_tiempo.R",
  "code/analysis/01_describe_cocina.R"
)

# 1. Run the pipeline ----

# Cada script corre en su propio entorno para que los objetos no pasen de
# un paso a otro; un stop() en cualquier script detiene la corrida.

walk(
  pipeline_scripts,
  \(pipeline_script) {
    source(pipeline_script, local = new.env(), encoding = "UTF-8")
  }
)

# 2. Write run record ----

dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)

writeLines(
  capture.output(sessionInfo()),
  "outputs/tables/session_info.txt"
)

message("Pipeline completo. Revisa outputs/.")
