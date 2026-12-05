# Articulo El Quantificador Embarazo en niñas y adolescentes en Ecuador
# Autor: Carolina Espinosa
# Análisis: segunda parte del script original code/embarazo_analysis.R

# Preliminares ---------------------------------------------------------------

# Carga de paquetes

library(tidyr)
library(dplyr)
library(RColorBrewer)
library(ggplot2)

# Bases que guarda code/cleaning/01_clean_env.R

datos_combinados <- readRDS("data/intermediate/datos_combinados.rds")
PROYECCIONES_long <- readRDS("data/intermediate/proyecciones_long.rds")
ENV_2022_LIMPIA_filtr <- readRDS("data/intermediate/env_2022_limpia_filtr.rds")

# Denominadores: mujeres de cada grupo de edad por provincia y año, y la
# suma de los dos grupos para la tasa de 10 a 19 años.

proy_10.14 <- PROYECCIONES_long %>% filter(grupo_edad == "10-14") %>% select(-grupo_edad)
proy_15.19 <- PROYECCIONES_long %>% filter(grupo_edad == "15-19") %>% select(-grupo_edad)
proy_10.19 <- PROYECCIONES_long %>%
  group_by(prov_res, anio_nac) %>%
  summarize(num_proy = sum(num_proy), .groups = "drop")

#TASA DE 10 A 19 AÑOS POR PROVINCIA 2013-2022
embarazos_filtrados.10.19 <- datos_combinados %>%
  filter(edad_mad >= 10 & edad_mad <= 19)

#Agrupa por provincia y año + número de registros
nacimientos_por_provincia10.19 <- embarazos_filtrados.10.19 %>%
  group_by(prov_res, anio_nac) %>%
  summarize(num_nacimientos = n())

# Creación base de datos con provincia, año, núm nacidos por año y núm proyección madres 10 a 19 años 

tasa_embarazo_prov_10.19 <- merge(nacimientos_por_provincia10.19, proy_10.19, by.x = c("prov_res", "anio_nac"), 
                                  by.y = c("prov_res", "anio_nac"), all.x = TRUE)

tasa_embarazo_prov_10.19$Tasa <- (tasa_embarazo_prov_10.19$num_nacimientos / tasa_embarazo_prov_10.19$num_proy) * 1000 # Por cada 1,000 niñas de 10 a 19 años 

#TASA DE 10 A 14 AÑOS POR PROVINCIA 2013-2022

#Filtro para obtener solo los registros de madres de 10 a 14 años

embarazos_filtrados.10.14 <- datos_combinados %>%
  filter(edad_mad >= 10 & edad_mad <= 14)

#Agrupa por provincia y año + número de registros
nacimientos_por_provincia10.14 <- embarazos_filtrados.10.14 %>%
  group_by(prov_res, anio_nac) %>%
  summarize(num_nacimientos = n())

# Creación base de datos con provincia, año, núm nacidos por año y núm proyección madres 10 a 14 años 

tasa_embarazo_prov_10.14 <- merge(nacimientos_por_provincia10.14, proy_10.14, by.x = c("prov_res", "anio_nac"), by.y = c("prov_res", "anio_nac"), all.x = TRUE)
tasa_embarazo_prov_10.14$Tasa <- (tasa_embarazo_prov_10.14$num_nacimientos / tasa_embarazo_prov_10.14$num_proy) * 1000 # Por cada 1,000 niñas de 10 a 14 años 

#TASA DE 15 A 19 AÑOS POR PROVINCIA 2013-2022

#Filtro para obtener solo los registros de madres de 15 a 19 años

embarazos_filtrados.15.19 <- datos_combinados %>%
  filter(edad_mad >= 15 & edad_mad <= 19)

#Agrupa por provincia y año + número de registros
nacimientos_por_provincia15.19 <- embarazos_filtrados.15.19 %>%
  group_by(prov_res, anio_nac) %>%
  summarize(num_nacimientos = n())

# Creación base de datos con provincia, año, núm nacidos por año y núm proyección madres 10 a 14 años 

tasa_embarazo_prov_15.19 <- merge(nacimientos_por_provincia15.19, proy_15.19, by.x = c("prov_res", "anio_nac"), by.y = c("prov_res", "anio_nac"), all.x = TRUE)
tasa_embarazo_prov_15.19$Tasa <- (tasa_embarazo_prov_15.19$num_nacimientos / tasa_embarazo_prov_15.19$num_proy) * 1000 # Por cada 1,000 niñas de 10 a 14 años 

#############################################

#Base de datos proyección poblacional por año y grupo de edad
pr_total_por_anio.10.14 <- proy_10.14 %>%
  group_by(anio_nac) %>%
  summarize(total_poblacion = sum(num_proy))

pr_total_por_anio.15.19 <- proy_15.19 %>%
  group_by(anio_nac) %>%
  summarize(total_poblacion = sum(num_proy))

pr_total_por_anio.10.19 <- proy_10.19 %>%
  group_by(anio_nac) %>%
  summarize(total_poblacion = sum(num_proy))

#TASA DE EMBARAZO POR AÑO (2013-2022) 10 a 14 años 

#Total de embarazos por año 10 a 14 años 

total_embarazos_por_año.10.14 <- aggregate(. ~ anio_nac, data = embarazos_filtrados.10.14, FUN = length)
total_embarazos_por_año.10.14 <- total_embarazos_por_año.10.14[, -which(names(total_embarazos_por_año.10.14) == "prov_res")]

# Combinación de dos bases de datos (total_embarazos_por_año.15.14 y pr_total_por_anio) por la columna "Anio nac"
tasatotal10.14 <- merge(total_embarazos_por_año.10.14, pr_total_por_anio.10.14, by = "anio_nac", all = TRUE)

# Tasa por cada 1000 niñas 10-14
tasatotal10.14$Tasa_Embarazos <- tasatotal10.14$edad_mad/ tasatotal10.14$total_poblacion * 1000

tasatotal10.14 <- tasatotal10.14[, -which(names(tasatotal10.14) == "edad_mad")]
tasatotal10.14 <- tasatotal10.14[, -which(names(tasatotal10.14) == "total_poblacion")]

#Crear gráfico 

# Convierte la columna "Anio_nac" en un factor
tasatotal10.14$anio_nac <- factor(tasatotal10.14$anio_nac)

# GRÁFICO LINEAL niñas 10 a 14 años 

ggplot(tasatotal10.14, aes(x = anio_nac, y = Tasa_Embarazos)) +
  geom_path(aes(group = 1), color = "#647A8F", size = 1) +  # Especificar group = 1
  geom_point(color = "#647A8F", size = 3) +
  labs(title = "Tasa de Madres de 10 a 14 años a lo largo del tiempo",
       x = "",
       y = "Tasa de Nacidos vivos \n(por cada mil adolescentes habitantes en Ecuador)", caption = "Nota: La tasa representa el número de nacimientos vivos por cada mil niñas habitantes \nen Ecuador. Fuente: Instituto Nacional de Estadísticas y Censos (INEC).") +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 12),  # Centrar y ajustar estilo del título
    axis.title.y = element_text(size = 7, margin = margin(r = 20)),  # Ajustar espacio y tamaño del eje y
    plot.caption = element_text(hjust = 0, face = "italic"),  # Añadir nota en cursiva en la parte inferior
    panel.grid.major = element_blank(),  # Eliminar la cuadrícula mayor
    panel.grid.minor = element_blank()   # Eliminar la cuadrícula menor
  ) 

#TASA DE EMBARAZO POR AÑO (2013 A 2022) NIÑAS de 15 a 19 años 
#Total de embarazos por año 15 a 19 años

total_embarazos_por_año.15.19 <- aggregate(. ~ anio_nac, data = embarazos_filtrados.15.19, FUN = length)
total_embarazos_por_año.10.19 <- aggregate(. ~ anio_nac, data = embarazos_filtrados.10.19, FUN = length)
total_embarazos_por_año.15.19 <- total_embarazos_por_año.15.19[, -which(names(total_embarazos_por_año.15.19) == "prov_res")]

# Combinación de dos bases de datos (total_embarazos_por_año.15.14 y pr_total_por_anio) por la columna "Anio nac"
tasatotal15.19 <- merge(total_embarazos_por_año.15.19, pr_total_por_anio.15.19, by = "anio_nac", all = TRUE)

# Tasa por cada 1000 niñas 15-19
tasatotal15.19$Tasa_Embarazos <- tasatotal15.19$edad_mad/ tasatotal15.19$total_poblacion * 1000

tasatotal15.19 <- tasatotal15.19[, -which(names(tasatotal15.19) == "edad_mad")]
tasatotal15.19 <- tasatotal15.19[, -which(names(tasatotal15.19) == "total_poblacion")]

#Crear gráfico 

# Convierte la columna "Anio_nac" en un factor
tasatotal15.19$anio_nac <- factor(tasatotal15.19$anio_nac)

#GRáfico

# Gráfico lineal niñas 15 a 19 años 

ggplot(tasatotal15.19, aes(x = anio_nac, y = Tasa_Embarazos)) +
  geom_path(aes(group = 1), color = "#647A8F", size = 1) +
  geom_point(color = "#647A8F", size = 3) +
  labs(title = "Tasa de Madres de 15 a 19 años a lo largo del tiempo",
       x = "",
       y = "Tasa de Nacidos vivos \n(por cada mil adolescentes habitantes en Ecuador)", caption = "Nota: La tasa representa el número de nacimientos vivos por cada mil adolescentes habitantes \nen Ecuador. Fuente: Instituto Nacional de Estadísticas y Censos (INEC).") +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 12),  # Centrar y ajustar estilo del título
    axis.title.y = element_text(size = 7, margin = margin(r = 20)),  # Ajustar espacio y tamaño del eje y
    plot.caption = element_text(hjust = 0, face = "italic"),  # Añadir nota en cursiva en la parte inferior
    panel.grid.major = element_blank(),  # Eliminar la cuadrícula mayor
    panel.grid.minor = element_blank()   # Eliminar la cuadrícula menor
  ) 


#Tasa por año 

# Combinación de dos bases de datos (total_embarazos_por_año.15.14 y pr_total_por_anio) por la columna "Anio nac"
tasatotal10.19 <- merge(total_embarazos_por_año.10.19, pr_total_por_anio.10.19, by = "anio_nac", all = TRUE)

# Tasa por cada 1000 niñas 10-19
tasatotal10.19$Tasa_Embarazos <- (tasatotal10.19$edad_mad/ tasatotal10.19$total_poblacion) * 1000

# Convierte la columna "Anio_nac" en un factor
tasatotal10.19$anio_nac <- factor(tasatotal10.19$anio_nac)

#Gráfico lineal dos grupos etarios 

# Combina los conjuntos de datos y agrega una variable para distinguir las tasas
tasatotal10.14$Grupo <- "10-14 años"
tasatotal15.19$Grupo <- "15-19 años"
tasas_combinadas <- dplyr::bind_rows(tasatotal10.14, tasatotal15.19)


Gráfico_1= ggplot(tasas_combinadas, aes(x = anio_nac, y = Tasa_Embarazos, group = Grupo, color = Grupo)) +
  geom_path(size = 1) +
  geom_point(size = 3) +
  labs(title = "Tasa de Madres de 10 a 19 años a lo largo del tiempo",
       x = "",
       y = "Tasa de Nacidos vivos \n(por cada mil niñas y adolescentes habitantes en Ecuador)",
       caption = "Fuente: Instituto Nacional de Estadísticas y Censos (INEC).") +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 12),
    axis.title.y = element_text(size = 7, margin = margin(r = 20)),
    plot.caption = element_text(hjust = 0, face = "italic"),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank()
  ) +
  facet_wrap(~Grupo, scales = "free_y", ncol = 1)

print(Gráfico_1)

# Datos para el texto --------------------------------------------------------

#Porcentaje de reducción 

# Definir las tasas de 2013 y 2022
tasa_2013 <- tasatotal15.19$Tasa_Embarazos[tasatotal15.19$anio_nac == "2013"]
tasa_2022 <- tasatotal15.19$Tasa_Embarazos[tasatotal15.19$anio_nac == "2022"]

# Calcular la reducción absoluta
reduccion_absoluta <- tasa_2013 - tasa_2022

# Calcular el porcentaje de reducción
porcentaje_reduccion.15.19 <- (reduccion_absoluta / tasa_2013) * 100

# SOLO AÑO 2022 ---------------------------------------------------------------

# Estimación diaria de Embarazo infantil y adolescente niñas de 10 a 14 años en Ecuador 2022

año_2022 <- 2022
edad_min <- 10
edad_max <- 14

niñas10.14_2022 <- subset(datos_combinados, anio_nac == año_2022 & edad_mad >= edad_min & edad_mad <= edad_max)

total_embarazos_niñas10.14_2022 <- nrow(niñas10.14_2022)

Estimación_diaria_2022_niñas10.14_2022 = total_embarazos_niñas10.14_2022 / 365

# Estimación diaria de Embarazo infantil y adolescente niñas de 15 a 19 años en Ecuador 2022

año_2022 <- 2022
edad_min2 <- 15
edad_max2 <- 19

niñas15.19_2022 <- subset(datos_combinados, anio_nac == año_2022 & edad_mad >= edad_min2 & edad_mad <= edad_max2)

total_embarazos_niñas15.19_2022 <- nrow(niñas15.19_2022)

Estimación_diaria_2022_niñas15.19_2022 = total_embarazos_niñas15.19_2022 / 365

# Agrupar prov + año + edad mad 2022 

Por_prov_2022.filtr <- ENV_2022_LIMPIA_filtr %>%
  filter(anio_nac == 2022)

colores <- brewer.pal(5, "Set1")

Por_prov_2022 <- Por_prov_2022.filtr%>%
  group_by(prov_res, anio_nac) %>%
  summarize(num_nacimientos = n())

# Tasa embarazo infantil por provincia solo del 2022 
tasa_embarazo_2022_prov <- tasa_embarazo_prov_10.19 %>%
  select(prov_res, anio_nac, Tasa)

tasa_embarazo_2022_prov <- tasa_embarazo_2022_prov %>%
  filter(anio_nac == 2022)

tasa_embarazo_2022_prov <- tasa_embarazo_2022_prov %>%
  arrange(desc(Tasa))

#Crear gráfico de barras 
# Gráfico de barras horizontales - Por provinica 2022

Gráfico_2= ggplot(data = head(tasa_embarazo_2022_prov, 8), aes(x = reorder(prov_res, desc(-Tasa)), y = Tasa)) +
  geom_col(width = 0.8, fill = "#647A8F", color = "black") +
  geom_text(aes(label = sprintf("%.2f", Tasa)),
            color = "black", size = 3, hjust = -0.1) +
  labs(title = "Tasa de natalidad de Madres Niñas y Adolescentes por Provincia",
       x = "",
       y = "") +
  theme(
    axis.text.x = element_blank(), 
    axis.ticks.x = element_blank(),  
    plot.title = element_text(size = 10, hjust = 0, margin = margin(t = unit(1, "lines"))),  # Ajustar el margen superior del título
    panel.grid.major = element_blank(),  # Eliminar la cuadrícula principal
    panel.grid.minor = element_blank(),  # Eliminar la cuadrícula secundaria
    panel.background = element_blank(),  # Eliminar el fondo gris
    plot.background = element_blank()    # Ajustar el margen inferior para dejar espacio para el caption
  ) +
  coord_flip(ylim = c(0, max(head(tasa_embarazo_2022_prov, 8)$Tasa) * 1.15)) +
  theme(plot.caption = element_text(hjust = 0, color = "black", face = "italic", margin = margin(t = unit(1, "lines")))) +
  labs(caption = "Nota: La tasa representa el número de nacimientos vivos por cada mil niñas \ny adolescentes habitantes en cada provincia del Ecuador. \nFuente: Instituto Nacional de Estadísticas y Censos (INEC).")

print(Gráfico_2)

# Guardar gráficos ------------------------------------------------------------

# El script original solo imprimía los gráficos; se guardan con el mismo
# tamaño en píxeles (937 x 498) que las figuras publicadas.

dir.create("outputs/graphs", recursive = TRUE, showWarnings = FALSE)

ggsave("outputs/graphs/grafico1.png",
       plot = Gráfico_1,
       width = 937 / 120,
       height = 498 / 120,
       dpi = 120,
       bg = "white")

ggsave("outputs/graphs/grafico2.png",
       plot = Gráfico_2,
       width = 937 / 120,
       height = 498 / 120,
       dpi = 120,
       bg = "white")
