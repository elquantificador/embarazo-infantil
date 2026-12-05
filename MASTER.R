# ============================================================
# Reproducir el artículo
# Author: Carolina Espinosa
# Purpose: Ejecutar en orden los scripts de limpieza y análisis desde la
#   raíz del repositorio. Ver el artículo es un paso aparte, documentado en
#   README.md.
# Inputs:  Los scripts de code/cleaning y code/analysis
# Outputs: data/intermediate, outputs/graphs y
#   outputs/tables/session_info.txt
# ============================================================

# 0. Setup ----

library(purrr)

pipeline_scripts <- c(
  "code/cleaning/00_download_proyecciones.R",
  "code/cleaning/01_clean_env.R",
  "code/analysis/02_estimate_tasas_embarazo.R",
  "code/analysis/03_export_observable_json.R"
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
