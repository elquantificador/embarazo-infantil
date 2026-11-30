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

#Proyecciones poblacionales mujeres de 10 a 19 años - nivel provincial 2010-2019

#Proyecciones poblacionales mujeres de 10 a 19 años - nivel provincial 2010-2019

Proyecciones_poblacionales <- read_excel("data/raw/Proyecciones_poblacionales.xlsx")

# Limpieza de datos -----------------------------------------------------------

#LIMPIEZA: VARIABLES ANIO_NAC, PROV_NAC, EDAD_MAD

pos_map <- list(
  `2022` = c(9,21,32),
  `2021` = c(9,21,32),
  `2020` = c(9,21,32),
  `2019` = c(9,21,32),
  `2018` = c(10,21,32),
  `2017` = c(9,21,32),
  `2016` = c(9,21,32),
  `2015` = c(9,21,32),
  `2014` = c(15,21,32),
  `2013` = c(16,23,32)
)

for (y in names(pos_map)) {
  df <- get(paste0("ENV_", y))
  assign(paste0("ENV_", y, "_LIMPIA"), df[, pos_map[[y]]])
}

# Desetiquetar la columna prov_nac de 2017
ENV_2017_LIMPIA$prov_nac <- as.character(ENV_2017_LIMPIA$prov_nac)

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
    mutate(prov_nac = case_when(
      prov_nac %in% names(mapeo) ~ mapeo[prov_nac],
      TRUE ~ prov_nac
    ))
  assign(df_name, df)
}

# FILTRAR EDAD < 19 2013-2022
for (y in years) {
  df_name <- paste0("ENV_", y, "_LIMPIA_filtr")
  df <- get(paste0("ENV_", y, "_LIMPIA")) %>%
    filter(edad_mad < 20)
  df$edad_mad <- as.character(df$edad_mad)
  df$prov_nac <- as.character(df$prov_nac)
  assign(df_name, df)
}

datos_combinados <- bind_rows(lapply(years, function(y) {
  get(paste0("ENV_", y, "_LIMPIA_filtr"))
}))
  
# Filtrar datos combinados año < 2012
datos_combinados <- datos_combinados %>%
  filter(anio_nac > 2012 )

# Limpieza variables Proyecciones poblacionales mujeres de 10 a 19 años de 2013 a 2019

Proyecciones_poblacionales2013.2019  <- Proyecciones_poblacionales[,c(1,5,6,7,8,9,10,11)]

#Cambio de nombre variable en proyecciones_poblacionales2013.2019 de "Provincia" a "prov_nac"

colnames(Proyecciones_poblacionales2013.2019)[colnames(Proyecciones_poblacionales2013.2019) == "Provincia"] <- "prov_nac"

# Crear tres nuevos años -2020,2021,2022- con la misma proyección que en 2019

Proyecciones_poblacionales2013.2022  <-  
  Proyecciones_poblacionales2013.2019 %>%
  mutate(`2020` = `2019`, `2021` = `2019`, `2022` = `2019`)

PROYECCIONES_long <- Proyecciones_poblacionales2013.2022 %>%
  pivot_longer(cols = -prov_nac, names_to = "anio_nac", values_to = "num_proy")

# Guardar bases para code/analysis/02_estimate_tasas_embarazo.R --------------

dir.create("data/intermediate", recursive = TRUE, showWarnings = FALSE)
saveRDS(datos_combinados, "data/intermediate/datos_combinados.rds")
saveRDS(PROYECCIONES_long, "data/intermediate/proyecciones_long.rds")
saveRDS(ENV_2022_LIMPIA_filtr, "data/intermediate/env_2022_limpia_filtr.rds")
