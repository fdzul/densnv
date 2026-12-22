# Base de datos del SINAVE

[English
version](https://fdzul.github.io/densnv/articles/sinave_dataset.md)

## Introducción

El Sistema Nacional de Vigilancia Epidemiológica
([SINAVE](https://www.sinave.gob.mx)) de la Secretaría de Salud tiene 11
bases de datos de enfermedades transmitidas por vector: RICKETT, CHAGAS,
FIEBRE_NILO, LEISHMAN, ENCEFALITIS, FIEBREMAYARO, FIEBREAMARILLA,
PALUDISMO, ZIKA, CHIKUNGUNYA y DENGUE. Su uso es exclusivo del personal
de la Secretaría de Salud (estatal y federal), en particular de los
departamentos de Epidemiología y de Enfermedades Transmitidas por
Vector.

La resolución temporal de las bases es diaria y la espacial es la
vivienda, así que pueden agregarse por colonia, localidad, municipio y
estado para elaborar tablas, gráficos y mapas.

En el dengueverse, las bases se cargan en R con dos funciones de
**densnv**:

1.  [`read()`](https://fdzul.github.io/densnv/reference/read.md): lee
    uno o varios archivos txt de una carpeta.
2.  [`read_dengue_dataset()`](https://fdzul.github.io/densnv/reference/read_dengue_dataset.md):
    lee la base de dengue y la filtra por nivel geográfico y estatus del
    caso.

El paquete boldenr está siendo sustituido por densnv; se recomienda usar
estas dos funciones.

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`densnv`](https://github.com/fdzul/densnv)`)`

\
`ruta``     ``<-`` ``"dge/denv/2026"``                  ``# carpeta con los archivos txt`\
`ruta_txt`` ``<-`` ``"dge/denv/2026/DENGUE2_.txt"``     ``# archivo de dengue`

## Columnas principales

| columna | contenido |
|:---|:---|
| ANO, SEM | Año y semana epidemiológica |
| FEC_INI_SIGNOS_SINT | Fecha de inicio de síntomas |
| ESTATUS_CASO | 1 probable, 2 confirmado, 3 descartado |
| CVE_EDO_RES, CVE_MPO_RES, CVE_LOC_RES | Estado, municipio y localidad de residencia (claves INEGI) |
| CVE_EDO_REP, CVE_MPO_REP, CVE_LOC_REP | Estado, municipio y localidad de reporte (claves INEGI) |
| DES_DIAG_FINAL | Diagnóstico final: dengue no grave, con signos de alarma o grave |
| IDE_EDA_ANO, IDE_SEX | Edad (años) y sexo |

En las áreas no endémicas, los casos positivos se reportan en el lugar
donde se expusieron, así que el lugar de **reporte** (`*_REP`) es el
lugar de transmisión. En las áreas endémicas, reporte y residencia casi
coinciden.

## `read()`

| argumento | valor | definición |
|:---|:---|:---|
| path | texto | Ruta de la carpeta donde están los archivos txt |
| vbd | texto | Enfermedad de interés (RICKETT, CHAGAS, FIEBRE_NILO, LEISHMAN, ENCEFALITIS, FIEBREMAYARO, FIEBREAMARILLA, PALUDISMO, ZIKA, CHIKUNGUNYA o DENGUE) |
| complete | lógico | TRUE para las arbovirosis (dengue, chikungunya y Zika); FALSE para las otras enfermedades |

\
[`read`](https://fdzul.github.io/densnv/reference/read.md)`(``path ``=`` ``ruta``, vbd ``=`` ``"DENGUE"``, complete ``=`` ``TRUE``)`` ``|>`\
`  `[`dim`](https://rdrr.io/r/base/dim.html)`(``)`\
`#> [1] 81352   432`

\
[`read`](https://fdzul.github.io/densnv/reference/read.md)`(``path ``=`` ``ruta``, vbd ``=`` ``"DENGUE"``, complete ``=`` ``FALSE``)`` ``|>`\
`  `[`dim`](https://rdrr.io/r/base/dim.html)`(``)`\
`#> [1] 81352    34`

Un resumen de la base, sin mostrar renglones:

\
[`read`](https://fdzul.github.io/densnv/reference/read.md)`(``path ``=`` ``ruta``, vbd ``=`` ``"DENGUE"``, complete ``=`` ``FALSE``)`` ``|>`\
`  ``dplyr``::`[`select`](https://dplyr.tidyverse.org/reference/select.html)`(``dplyr``::`[`any_of`](https://tidyselect.r-lib.org/reference/all_of.html)`(`[`c`](https://rdrr.io/r/base/c.html)`(``"ANO"``, ``"SEM"``, ``"ESTATUS_CASO"``, ``"IDE_EDA_ANO"``,`\
`                                ``"IDE_SEX"``, ``"DES_DIAG_FINAL"``)``)``)`` ``|>`\
`  ``skimr``::`[`skim`](https://docs.ropensci.org/skimr/reference/skim.html)`(``)`

|                                                  |                  |
|:-------------------------------------------------|:-----------------|
| Name                                             | dplyr::select(…) |
| Number of rows                                   | 81352            |
| Number of columns                                | 6                |
| Key                                              | NULL             |
| \_\_\_\_\_\_\_\_\_\_\_\_\_\_\_\_\_\_\_\_\_\_\_   |                  |
| Column type frequency:                           |                  |
| character                                        | 1                |
| numeric                                          | 5                |
| \_\_\_\_\_\_\_\_\_\_\_\_\_\_\_\_\_\_\_\_\_\_\_\_ |                  |
| Group variables                                  | None             |

Data summary {.table}

**Variable type: character**

| skim_variable  | n_missing | complete_rate | min | max | empty | n_unique | whitespace |
|:---------------|----------:|--------------:|----:|----:|------:|---------:|-----------:|
| DES_DIAG_FINAL |         0 |             1 |   0 |  27 | 41471 |        6 |          0 |

**Variable type: numeric**

| skim_variable | n_missing | complete_rate |    mean |    sd |   p0 |  p25 |  p50 |  p75 | p100 | hist  |
|:--------------|----------:|--------------:|--------:|------:|-----:|-----:|-----:|-----:|-----:|:------|
| ANO           |         0 |             1 | 2025.99 |  0.08 | 2025 | 2026 | 2026 | 2026 | 2026 | ▁▁▁▁▇ |
| SEM           |         0 |             1 |   28.19 | 13.19 |    1 |   18 |   31 |   40 |   53 | ▃▃▆▇▃ |
| ESTATUS_CASO  |         0 |             1 |    1.85 |  0.92 |    1 |    1 |    1 |    3 |    3 | ▇▁▂▁▆ |
| IDE_EDA_ANO   |         0 |             1 |   29.59 | 18.53 |    0 |   15 |   27 |   42 |  105 | ▇▇▃▁▁ |
| IDE_SEX       |         0 |             1 |    1.53 |  0.50 |    1 |    1 |    2 |    2 |    2 | ▇▁▁▁▇ |

## `read_dengue_dataset()`

| argumento | valor | definición |
|:---|:---|:---|
| path | texto | Ruta del archivo txt de dengue |
| spatial_resolution | texto | Nivel geográfico: “country”, “state” o “municipality” |
| case_status | entero | Estatus del caso: 1 probable, 2 confirmado, 3 descartado (uno o varios) |
| des_edo_res | texto | Estado de residencia, en mayúsculas (para “state” y “municipality”) |
| des_mpo_res | texto | Municipio de residencia, en mayúsculas (para “municipality”) |

### País

\
`x`` ``<-`` `[`read_dengue_dataset`](https://fdzul.github.io/densnv/reference/read_dengue_dataset.md)`(``path ``=`` ``ruta_txt``,`\
`                         spatial_resolution ``=`` ``"country"``,`\
`                         case_status ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``1``, ``2``, ``3``)``)`\
[`dim`](https://rdrr.io/r/base/dim.html)`(``x``)`\
`#> [1] 81346    35`\
[`table`](https://rdrr.io/r/base/table.html)`(``x``$``ESTATUS_CASO``)`\
`#> `\
`#>     1     2     3 `\
`#> 41470 10870 29006`

Casos por estado de residencia y estatus:

\
[`table`](https://rdrr.io/r/base/table.html)`(``estado ``=`` ``x``$``DES_EDO_RES``, estatus ``=`` ``x``$``ESTATUS_CASO``)`` ``|>`\
`  `[`as.data.frame.matrix`](https://rdrr.io/r/base/as.data.frame.html)`(``)`` ``|>`\
`  ``knitr``::`[`kable`](https://rdrr.io/pkg/knitr/man/kable.html)`(``)`

|                     |    1 |    2 |    3 |
|:--------------------|-----:|-----:|-----:|
| AGUASCALIENTES      |   53 |  617 |  664 |
| BAJA CALIFORNIA     |   53 |   27 |   83 |
| BAJA CALIFORNIA SUR | 5385 |  719 |  529 |
| CAMPECHE            |  808 |   87 |  421 |
| CHIAPAS             | 2353 |  607 | 1040 |
| CHIHUAHUA           |   22 |   47 |   88 |
| COAHUILA            |  252 |   78 |  392 |
| COLIMA              |  957 |    5 |  600 |
| DISTRITO FEDERAL    |   25 |   22 |  107 |
| DURANGO             |   22 |   15 |   72 |
| GUANAJUATO          |  630 |  256 |  582 |
| GUERRERO            | 2141 |   36 |  854 |
| HIDALGO             |  111 |   61 |  273 |
| JALISCO             | 2098 |  286 | 4992 |
| MEXICO              |  171 |  177 |  323 |
| MICHOACAN           | 1175 |  274 |  940 |
| MORELOS             | 2022 |   50 | 1362 |
| NAYARIT             | 2431 |  292 |  629 |
| NUEVO LEON          |  191 |   44 | 1024 |
| OAXACA              | 2224 |   77 |  398 |
| PUEBLA              |  561 |   99 |  563 |
| QUERETARO           |   41 |    3 |  182 |
| QUINTANA ROO        | 1812 |  702 | 2298 |
| SAN LUIS POTOSI     |  231 |   54 |  490 |
| SINALOA             | 2140 |  883 | 1339 |
| SONORA              | 2839 | 2736 | 1975 |
| TABASCO             | 3096 |  890 | 1880 |
| TAMAULIPAS          |  567 |   65 |  855 |
| TLAXCALA            |    3 |    2 |    9 |
| VERACRUZ            | 5475 | 1496 | 2984 |
| YUCATAN             | 1575 |  138 | 1024 |
| ZACATECAS           |    6 |   25 |   34 |

### Estado: Yucatán

Casos confirmados por municipio de residencia:

\
[`read_dengue_dataset`](https://fdzul.github.io/densnv/reference/read_dengue_dataset.md)`(``path ``=`` ``ruta_txt``,`\
`                    spatial_resolution ``=`` ``"state"``,`\
`                    des_edo_res ``=`` ``"YUCATAN"``,`\
`                    case_status ``=`` ``2``)`` ``|>`\
`  ``dplyr``::`[`count`](https://dplyr.tidyverse.org/reference/count.html)`(``DES_MPO_RES``, name ``=`` ``"casos"``, sort ``=`` ``TRUE``)`` ``|>`\
`  ``knitr``::`[`kable`](https://rdrr.io/pkg/knitr/man/kable.html)`(``)`

| DES_MPO_RES       | casos |
|:------------------|------:|
| MERIDA            |    43 |
| TICUL             |    36 |
| TIZIMIN           |    11 |
| KANASIN           |     8 |
| BUCTZOTZ YUC      |     4 |
| PETO              |     4 |
| CALOTMUL          |     3 |
| CHEMAX            |     3 |
| TECOH             |     3 |
| VALLADOLID        |     3 |
| IZAMAL            |     2 |
| PROGRESO YUC      |     2 |
| TINUM             |     2 |
| TZUCACAB          |     2 |
| CANSAHCAB         |     1 |
| DZILAM DE BRAVO   |     1 |
| DZILAM GONZALEZ   |     1 |
| ESPITA            |     1 |
| MOTUL             |     1 |
| OXKUTZCAB         |     1 |
| SOTUTA            |     1 |
| TEMOZON           |     1 |
| TIXCACALCUPUL YUC |     1 |
| TIXMEHUAC         |     1 |
| TIXPEHUAL         |     1 |
| UMAN              |     1 |

### Municipio: Acapulco de Juárez

Casos confirmados por localidad de residencia:

\
[`read_dengue_dataset`](https://fdzul.github.io/densnv/reference/read_dengue_dataset.md)`(``path ``=`` ``ruta_txt``,`\
`                    spatial_resolution ``=`` ``"municipality"``,`\
`                    des_edo_res ``=`` ``"GUERRERO"``,`\
`                    des_mpo_res ``=`` ``"ACAPULCO DE JUAREZ"``,`\
`                    case_status ``=`` ``2``)`` ``|>`\
`  ``dplyr``::`[`count`](https://dplyr.tidyverse.org/reference/count.html)`(``DES_LOC_RES``, name ``=`` ``"casos"``, sort ``=`` ``TRUE``)`` ``|>`\
`  ``knitr``::`[`kable`](https://rdrr.io/pkg/knitr/man/kable.html)`(``)`

| DES_LOC_RES        | casos |
|:-------------------|------:|
| ACAPULCO DE JUÁREZ |    19 |

## Otra forma de leer la base

Para usar la base completa, sin filtros, con las demás funciones de
densnv
([`plt_pyramid()`](https://fdzul.github.io/densnv/reference/plt_pyramid.md),
[`mp_animated_mpo()`](https://fdzul.github.io/densnv/reference/mp_animated_mpo.md),
[`rt_dengue()`](https://fdzul.github.io/densnv/reference/rt_dengue.md)…):

\
`x`` ``<-`` ``data.table``::`[`fread`](https://rdrr.io/pkg/data.table/man/fread.html)`(``"DENGUE2_.txt"``, quote ``=`` ``""``, fill ``=`` ``TRUE``)`

Los argumentos `quote = ""` y `fill = TRUE` evitan errores con las
comillas y los renglones incompletos de los archivos del SINAVE.

## Confidencialidad

Las bases tienen domicilios y datos personales. No deben compartirse ni
publicarse renglones individuales; en informes, presentaciones y
repositorios solo deben aparecer conteos agregados.
