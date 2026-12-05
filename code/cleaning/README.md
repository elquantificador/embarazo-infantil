# Cleaning

## Propósito

Lectura y limpieza de las fuentes.

## Contenido

- `00_download_proyecciones.R`: descarga del INEC el tabulado provincial de población por sexo y grupo quinquenal de edad, 1990-2035 (revisión 2024, Censo 2022).
- `01_clean_env.R`: lee las Estadísticas de Nacidos Vivos 2013-2022 y las proyecciones de población, filtra madres de menos de 20 años y guarda en `data/intermediate/` las bases que usa el análisis. Es la primera parte del script original `code/embarazo_analysis.R`.

## Convención de nombres

`NN_clean_<base>.R`.

## Dependencias

Lee `data/raw/`.
