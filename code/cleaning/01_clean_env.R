# Articulo El Quantificador Embarazo en niñas y adolescentes en Ecuador
# Limpieza: primera parte del script original code/embarazo_analysis.R
# Autor: Carolina Espinosa

# Preliminares ---------------------------------------------------------------

# Carga de paquetes

library(readr)
library(haven)
library(tidyr)
library(dplyr)
library(readxl)
library(RColorBrewer)
library(ggplot2)

# Carga de base de datos ------------------------------------------------------

read_env <- function(year) {
  path <- file.path("data/raw", sprintf("ENV_%s", year))
  if (year >= 2018) {
    read_delim(paste0(path, ".csv"), delim = ";",
               locale = locale(encoding = "UTF-8"),
               col_types = cols(fecha_mad = col_character(),
                                fecha_insc = col_character()),
               trim_ws = TRUE)
  } else {
    read_sav(paste0(path, ".sav"))
  }
}

years <- 2013:2022
env_list <- lapply(years, read_env)
names(env_list) <- paste0("ENV_", years)
list2env(env_list, envir = globalenv())

# Proyecciones de población del INEC, revisión 2024 (Censo 2022): una hoja
# por provincia y sexo. Las hojas de mujeres terminan en "_m" y siguen el
# orden de los códigos provinciales 01 a 24. La fila 9 tiene los años y las
# filas 12 y 13 a las mujeres de 10 a 14 y de 15 a 19 años, al 30 de junio.
# La descarga está en code/cleaning/00_download_proyecciones.R.

proyecciones_path <- "data/raw/Tabulado_provincial_edad_quinquenal_1990-2035_rev2024.xlsx"
hojas_mujeres <- grep("_m$", excel_sheets(proyecciones_path), value = TRUE)

# Limpieza de datos -----------------------------------------------------------

#LIMPIEZA: VARIABLES ANIO_NAC, PROV_RES, EDAD_MAD

# Las tasas usan la provincia de residencia habitual de la madre, que es la
# que corresponde a la población del denominador. La provincia donde
# ocurrió el parto (prov_nac) asigna a cada provincia los partos de madres
# que viajan a dar a luz en otra.

for (y in years) {
  df <- get(paste0("ENV_", y))
  assign(paste0("ENV_", y, "_LIMPIA"),
         df[, c("anio_nac", "prov_res", "edad_mad")])
}

# Quitar las etiquetas de prov_res en las bases .sav (2013-2017)
for (y in 2013:2017) {
  df_name <- paste0("ENV_", y, "_LIMPIA")
  df <- get(df_name)
  df$prov_res <- as.character(zap_labels(df$prov_res))
  assign(df_name, df)
}

# Definir un diccionario de mapeo de números a palabras

mapeo <- c("01" = "Azuay",
           "02" = "Bolívar",
           "03" = "Cañar",
           "04" = "Carchi",
           "05" = "Cotopaxi",
           "06" = "Chimborazo",
           "07" = "El Oro",
           "08" = "Esmeraldas",
           "09" = "Guayas",
           "10" = "Imbabura",
           "11" = "Loja",
           "12" = "Los Ríos",
           "13" = "Manabí",
           "14" = "Morona Santiago",
           "15" = "Napo",
           "16" = "Pastaza",
           "17" = "Pichincha",
           "18" = "Tungurahua",
           "19" = "Zamora Chinchipe",
           "20" = "Galápagos",
           "21" = "Sucumbíos",
           "22" = "Orellana",
           "23" = "Santo Domingo de los Tsáchilas",
           "24" = "Santa Elena",
           "88" = "Exterior",
           "90" = "Zonas No Delimitadas")

# Aplicar la transformación usando case_when para los años 2013-2017
for (y in 2013:2017) {
  df_name <- paste0("ENV_", y, "_LIMPIA")
  df <- get(df_name) %>%
    mutate(prov_res = case_when(
      prov_res %in% names(mapeo) ~ mapeo[prov_res],
      TRUE ~ prov_res
    ))
  assign(df_name, df)
}

# FILTRAR EDAD < 19 2013-2022
for (y in years) {
  df_name <- paste0("ENV_", y, "_LIMPIA_filtr")
  df <- get(paste0("ENV_", y, "_LIMPIA")) %>%
    filter(edad_mad < 20)
  df$edad_mad <- as.character(df$edad_mad)
  df$prov_res <- as.character(df$prov_res)
  assign(df_name, df)
}

datos_combinados <- bind_rows(lapply(years, function(y) {
  get(paste0("ENV_", y, "_LIMPIA_filtr"))
}))
  
# Filtrar datos combinados año < 2012
datos_combinados <- datos_combinados %>%
  filter(anio_nac > 2012 )

# Proyecciones de mujeres de 10 a 14 y de 15 a 19 años por provincia, 2013-2022

PROYECCIONES_long <- bind_rows(lapply(seq_along(hojas_mujeres), function(i) {
  hoja <- read_excel(proyecciones_path, sheet = hojas_mujeres[i],
                     col_names = FALSE, .name_repair = "minimal")
  anios <- as.character(unlist(hoja[9, -1]))
  tibble(prov_res = unname(mapeo[sprintf("%02d", i)]),
         anio_nac = rep(anios, times = 2),
         grupo_edad = rep(c("10-14", "15-19"), each = length(anios)),
         num_proy = as.numeric(c(unlist(hoja[12, -1]), unlist(hoja[13, -1]))))
})) %>%
  filter(anio_nac %in% as.character(years))

# Guardar bases para code/analysis/02_estimate_tasas_embarazo.R --------------

dir.create("data/intermediate", recursive = TRUE, showWarnings = FALSE)
saveRDS(datos_combinados, "data/intermediate/datos_combinados.rds")
saveRDS(PROYECCIONES_long, "data/intermediate/proyecciones_long.rds")
saveRDS(ENV_2022_LIMPIA_filtr, "data/intermediate/env_2022_limpia_filtr.rds")
