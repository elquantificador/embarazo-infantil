# Ficha del artículo

Completa esta ficha al crear el repositorio y mantenla al día. Es el único
lugar con datos propios del artículo; el README es igual en todos los
repositorios.

## Identificación

- **Título:** ¿Cuáles son las tasas de embarazo infantil y adolescente en
  Ecuador? Una radiografía cuantitativa de un desafío persistente
- **Autoría:** Carolina Espinosa (nombre completo en `CITATION.cff`:
  Carolina Espinosa Espinoza)
- **Fecha de publicación:** 2024-11-19
- **Artículo publicado:** https://elquantificador.org/post/salud/2024-11-19-embarazo-infantil-ecuador/
- **Categoría:** Salud (el sitio lo clasifica también en Valores y
  comportamiento)
- **Edición:** Septiembre-Diciembre 2024

## Estado

Publicado el 2024-11-19. El texto publicado está en `article/index.md` y su PDF
en `pdf/articulos/2024-11-19-embarazo.pdf`. En 2026 el repositorio se adaptó a
la estructura de la plantilla: `Rscript MASTER.R` corre de punta a punta (unos
3 minutos) con los datos versionados y reproduce las cifras del texto y los dos
gráficos del artículo.

Cambios al adaptar el repositorio, sin tocar los cálculos:

- `code/embarazo_analysis.R` se dividió en `code/cleaning/01_clean_env.R`
  (lectura y limpieza) y `code/analysis/02_estimate_tasas_embarazo.R` (tasas,
  cifras y gráficos). La limpieza guarda en `data/intermediate/` las tres bases
  que usa el análisis.
- El script original solo imprimía los gráficos; ahora el análisis los guarda
  en `outputs/graphs/grafico1.png` y `grafico2.png`, con el tamaño en píxeles
  de las figuras publicadas (937 × 498). Los valores coinciden; el tamaño de la
  letra difiere un poco de la exportación original.
- `code/validate.R` pasó a `code/setup/check_env_columns.R`, fuera del
  pipeline.

## Pregunta y alcance

El artículo pregunta cuáles son las tasas de embarazo infantil y adolescente en
Ecuador. Calcula tasas de nacidos vivos por cada mil mujeres de 10 a 14 años y
de 15 a 19 años, para el total nacional y por provincia, entre 2013 y 2022. La
unidad de análisis es el nacido vivo registrado según la edad y la provincia de
residencia de la madre; el denominador son las mujeres del mismo grupo de edad
según las Estimaciones y Proyecciones de Población del INEC, revisión 2024
(Censo 2022), para cada año de 2013 a 2022. El análisis es descriptivo.

Corrección del 4 de diciembre de 2026: la versión publicada en 2024 usaba como
denominador un solo grupo quinquenal de mujeres (`Proyecciones_poblacionales.xlsx`
suma unas 786 mil en 2019), repetía 2019 para 2020-2022 y asignaba los
nacimientos a la provincia del parto. Las tasas provinciales quedaban cerca del
doble. `code/cleaning/00_download_proyecciones.R` descarga las proyecciones
nuevas; el archivo viejo queda en `data/raw/` solo como registro.

## Requisitos

- R 4.5.2 (versión con la que se verificó la corrida en 2026; el README
  anterior pedía R >= 4.0).
- Paquetes de R: dplyr, ggplot2, haven, purrr, RColorBrewer, readr, readxl,
  tidyr. Para el texto archivado en R Markdown también knitr y rmarkdown.
- Git LFS para clonar los CSV de 2018 a 2022 (ver `.gitattributes`).
- Sin otros pasos manuales: los datos vienen en `data/raw/`.

## Fuentes de datos

| Fuente | Institución | Periodo | Acceso | Script |
|---|---|---|---|---|
| Estadísticas de Nacidos Vivos y Defunciones Fetales (ENV), bases anuales | INEC | 2013 a 2022 | Descarga manual del portal del INEC; versionadas en `data/raw/` | `code/cleaning/01_clean_env.R` |
| Proyecciones poblacionales, mujeres de 10 a 19 años por provincia | INEC | 2010 a 2019 (2020 a 2022 repiten 2019) | Extracción manual de las proyecciones por edad y provincia; versionada en `data/raw/` | `code/cleaning/01_clean_env.R` |

Enlaces oficiales: https://www.ecuadorencifras.gob.ec/nacidos-vivos-y-defunciones-fetales/
y https://www.ecuadorencifras.gob.ec/proyecciones-poblacionales-2010-2020/.

Excepción a la regla de no versionar `data/raw/`: el repositorio no tiene
scripts de descarga y los archivos se obtuvieron a mano del portal del INEC,
así que se mantienen versionados (excepción en `.gitignore`): 2013 a 2017 en
`.sav`, 2018 a 2022 en `.csv` con separador `;` (con Git LFS) y
`Proyecciones_poblacionales.xlsx`. Para reemplazarlos, descarga las bases
anuales de la página de Nacidos Vivos del INEC y colócalas en `data/raw/` con
los mismos nombres (`ENV_AAAA.sav` o `ENV_AAAA.csv`). La limpieza selecciona
columnas por posición, distinta según el año, así que una versión nueva de las
bases puede requerir revisar `pos_map` en `01_clean_env.R`.

## Salidas

- `outputs/graphs/grafico1.png`: tasa de nacidos vivos de madres de 10 a 14 y
  de 15 a 19 años por cada mil, 2013 a 2022. Corresponde a
  `article/images/grafico1.png`.
- `outputs/graphs/grafico2.png`: tasa de nacidos vivos de madres de 10 a 19
  años por provincia en 2022 (las ocho provincias con mayor tasa). Corresponde
  a `article/images/grafico2.png`.
- `data/intermediate/*.rds`: bases que la limpieza pasa al análisis.
- `outputs/tables/session_info.txt`: registro de la corrida.

Cifras del texto que reproduce el pipeline: tasa de 10 a 14 años de 3,29 (2013)
a 2,44 (2022), con 2,13 en 2020; tasa de 15 a 19 años de 80,2 (2013) a 48,5
(2022), una reducción de 39,6 %; 40 008 nacidos vivos de madres de 10 a 19
años en 2022 (1 921 de 10 a 14 y 38 087 de 15 a 19), unos 5 y 104 por día.

## Archivo

`documentation/archive/report/` guarda el texto original del artículo en R
Markdown (`report.Rmd`, con su bibliografía y estilo de citas). Sus rutas
apuntan a la antigua carpeta `figures/` y no se actualizaron.

## README anterior

Texto del README de este repositorio antes de adoptar el README estándar,
conservado sin cambios de contenido para no perder información.

### Embarazo infantil y adolescente en Ecuador: Una radiografía cuantitativa

Este repositorio contiene el código y los archivos necesarios para reproducir el análisis del artículo de El Quantificador sobre las tasas de embarazo infantil y adolescente en Ecuador.

Fuente de los datos: [Registros Estadísticos de Nacidos Vivos y Defunciones Fetales del Instituto Ecuatoriano de Estadísticas y Censos](https://www.ecuadorencifras.gob.ec/nacidos-vivos-y-defunciones-fetales/).

#### Requisitos
- R (>= 4.0) (se recomienda usar RStudio).
- Paquetes de R que se instalarán automáticamente al ejecutar los scripts:
  ```r
  install.packages(c("readr", "haven", "tidyr", "dplyr", "readxl",
                     "RColorBrewer", "ggplot2", "rmarkdown"))
  ```
- Opcionalmente LaTeX para compilar el artículo en PDF.

#### Cómo reproducir el análisis

1. Clona o descarga este repositorio.
2. Instala los paquetes de R mencionados en los requisitos.
3. Ejecuta `rmarkdown::render("report/report.Rmd")` para generar `report.html`.
   El script `code/analysis.R` cargará todos los archivos de `data/` y generará los gráficos utilizados en el artículo.

Para más información, revisa el perfil de GitHub de la [autora](https://github.com/carolinaespinosa).
