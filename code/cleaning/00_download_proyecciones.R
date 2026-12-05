# ============================================================
# Descargar las proyecciones de población del INEC
# Author: Daniel Sánchez Pazmiño
# Purpose: Bajar las Estimaciones y Proyecciones de Población del INEC,
#   revisión 2024 (basada en el Censo 2022), y guardar el tabulado
#   provincial por sexo y grupo quinquenal de edad, 1990-2035. Reemplaza
#   como denominador a Proyecciones_poblacionales.xlsx, que tenía un solo
#   grupo quinquenal de mujeres y llegaba hasta 2019.
# Inputs:  https://www.ecuadorencifras.gob.ec/estimaciones-y-proyecciones-de-poblacion-revision-2024/
# Outputs: data/raw/Tabulado_provincial_edad_quinquenal_1990-2035_rev2024.xlsx
# ============================================================

# 0. Setup ----

proyecciones_url <- paste0(
  "https://www.ecuadorencifras.gob.ec/documentos/web-inec/",
  "Poblacion_y_Demografia/Proyecciones_Poblacionales/censo_2022/",
  "revision_2024/1_TABULADOS_excel.zip"
)
proyecciones_member <- paste0(
  "1_TABULADOS/2_PROVINCIAL/",
  "Tabulado_provincial_edad_quinquenal_1990-2035_rev2024.xlsx"
)
zip_path <- "data/raw/1_TABULADOS_excel.zip"

# El zip pesa unos 10 MB; el tiempo de espera por defecto de R es corto.

options(timeout = 600)

# 1. Download ----

download.file(proyecciones_url, zip_path, mode = "wb")

# 2. Extract the provincial table and remove the zip ----

unzip(zip_path, files = proyecciones_member, exdir = "data/raw", junkpaths = TRUE)
file.remove(zip_path)
