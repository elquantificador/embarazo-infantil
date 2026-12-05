# Raw

## Propósito

Datos originales, sin modificar.

## Contenido

- `ENV_2013.sav` a `ENV_2017.sav` y `ENV_2018.csv` a `ENV_2022.csv`: Estadísticas de Nacidos Vivos y Defunciones Fetales del INEC (los CSV con Git LFS).
- `Tabulado_provincial_edad_quinquenal_1990-2035_rev2024.xlsx`: Estimaciones y Proyecciones de Población del INEC, revisión 2024, por provincia, sexo y grupo quinquenal de edad. Lo descarga `code/cleaning/00_download_proyecciones.R`.
- `Proyecciones_poblacionales.xlsx`: denominador de la versión de 2024 del artículo. Tiene un solo grupo quinquenal de mujeres por provincia, 2010-2019, y ya no se usa.

Se versionan porque se descargaron a mano del portal del INEC y no hay script de descarga (ver `documentation/ficha.md`).

## Convención de nombres

Nombres originales del autor.
