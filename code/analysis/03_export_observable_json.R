# ============================================================
# Exportar los datos de los gráficos interactivos
# Author: Daniel Sánchez Pazmiño
# Purpose: Escribir un JSON por gráfico del artículo para la versión
#   interactiva (Observable Plot) en elquantificador.org. Repite las
#   tasas de code/analysis/02_estimate_tasas_embarazo.R: nacidos vivos
#   por cada mil niñas y adolescentes, por año (gráfico 1) y por
#   provincia en 2022 (gráfico 2).
# Inputs:  data/intermediate/datos_combinados.rds,
#   data/intermediate/proyecciones_long.rds
# Outputs: outputs/observable/grafico1.json, outputs/observable/grafico2.json
# ============================================================

# 0. Setup ----

library(dplyr)
library(jsonlite)
library(purrr)
library(tidyr)

output_dir <- "outputs/observable"
script_path <- "code/analysis/03_export_observable_json.R"
chart_prefix <- "embarazo-infantil-2024"
anio_provincias <- 2022
n_provincias <- 8

# Colores de los gráficos publicados: los dos tonos por defecto de
# ggplot2 en el gráfico 1 y el gris azulado de las barras del gráfico 2.

color_10_14 <- "#F8766D"
color_15_19 <- "#00BFC4"
color_barras <- "#647A8F"

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

# 1. Read inputs ----

nacimientos <- readRDS("data/intermediate/datos_combinados.rds")
proyecciones <- readRDS("data/intermediate/proyecciones_long.rds")

# 2. Gráfico 1: tasa anual por grupo de edad ----

# La edad de la madre viene como texto y el script original la compara
# con números; se repite la misma comparación para obtener las mismas
# tasas. El denominador de cada grupo es la población de mujeres de esa
# edad en el año.

poblacion_anual <- proyecciones |>
  mutate(grupo = if_else(grupo_edad == "10-14", "tasa_10_14", "tasa_15_19")) |>
  summarise(total_poblacion = sum(num_proy), .by = c(anio_nac, grupo)) |>
  mutate(anio_nac = as.numeric(anio_nac))

tasas_anuales <- nacimientos |>
  mutate(
    grupo = case_when(
      edad_mad >= 10 & edad_mad <= 14 ~ "tasa_10_14",
      edad_mad >= 15 & edad_mad <= 19 ~ "tasa_15_19"
    )
  ) |>
  filter(!is.na(grupo)) |>
  count(anio_nac, grupo, name = "nacimientos") |>
  left_join(poblacion_anual, by = join_by(anio_nac, grupo)) |>
  mutate(tasa = round(nacimientos / total_poblacion * 1000, 3)) |>
  select(anio_nac, grupo, tasa) |>
  pivot_wider(names_from = grupo, values_from = tasa) |>
  arrange(anio_nac)

grafico1_json <- list(
  id = paste0(chart_prefix, "-grafico1"),
  kind = "separate-lines",
  config = list(
    x = "anio_nac",
    panels = list(
      list(field = "tasa_10_14", label = "10-14 años", color = color_10_14),
      list(field = "tasa_15_19", label = "15-19 años", color = color_15_19)
    )
  ),
  source_script = script_path,
  data = tasas_anuales
)

# 3. Gráfico 2: provincias con las tasas más altas ----

# Nacidos vivos de madres de 10 a 19 años por cada mil niñas y
# adolescentes de 10 a 19 años residentes en la provincia, solo para 2022.

tasas_provincia <- nacimientos |>
  filter(anio_nac == anio_provincias, edad_mad >= 10 & edad_mad <= 19) |>
  count(prov_res, name = "nacimientos") |>
  inner_join(
    proyecciones |>
      filter(anio_nac == as.character(anio_provincias)) |>
      summarise(num_proy = sum(num_proy), .by = prov_res),
    by = join_by(prov_res)
  ) |>
  mutate(tasa = nacimientos / num_proy * 1000) |>
  slice_max(tasa, n = n_provincias) |>
  transmute(
    provincia = prov_res,
    tasa = round(tasa, 2),
    etiqueta = sprintf("%.2f", tasa),
    nacimientos
  )

grafico2_json <- list(
  id = paste0(chart_prefix, "-grafico2"),
  kind = "horizontal-bar",
  config = list(
    category = "provincia",
    series = "provincia",
    category_order = tasas_provincia$provincia,
    value = "tasa",
    label = "etiqueta",
    label_offset = 1,
    x_domain = c(0, ceiling(max(tasas_provincia$tasa) * 1.15)),
    margin_left = 210,
    x_ticks_compact = 3,
    hide_legend = TRUE,
    category_mobile_labels = list(
      `Santo Domingo de los Tsáchilas` = "Santo Domingo"
    ),
    palette = set_names(
      as.list(rep(color_barras, nrow(tasas_provincia))),
      tasas_provincia$provincia
    ),
    tip_fields = list(
      list(field = "provincia", label = "Provincia"),
      list(field = "etiqueta", label = "Tasa por cada mil"),
      list(field = "nacimientos", label = "Nacidos vivos")
    )
  ),
  source_script = script_path,
  data = tasas_provincia
)

# 4. Write outputs ----

charts <- list(grafico1 = grafico1_json, grafico2 = grafico2_json)

iwalk(
  charts,
  \(chart, name) write_json(
    chart,
    file.path(output_dir, paste0(name, ".json")),
    auto_unbox = TRUE,
    digits = NA,
    pretty = TRUE,
    dataframe = "rows"
  )
)

message("JSON de los gráficos interactivos escritos en ", output_dir)
