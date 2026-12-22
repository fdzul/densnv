# Gráficos de casos de dengue

[English version](https://fdzul.github.io/densnv/articles/graphs.md)

## Introducción

**densnv** tiene cuatro funciones para graficar los casos de dengue de
la base del SINAVE:

| función | gráfico | salida |
|:---|:---|:---|
| plt_pyramid() | Pirámide de casos confirmados por grupo de edad y sexo | ggplot |
| plt_serotype() | Casos confirmados por estado o municipio y diagnóstico, con los serotipos | ggplot (cowplot) |
| plt_treemap() | Treemap de casos por estado o municipio y diagnóstico final | ggplot |
| plt_heatmap() | Mapa de calor interactivo (plotly) de casos por municipio y semana | plotly |

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`densnv`](https://github.com/fdzul/densnv)`)`

## Datos

\
`x`` ``<-`` ``data.table``::`[`fread`](https://rdrr.io/pkg/data.table/man/fread.html)`(``"DENGUE2_.txt"``, quote ``=`` ``""``, fill ``=`` ``TRUE``)`

\
`anio`` ``<-`` `[`max`](https://rdrr.io/r/base/Extremes.html)`(``x``$``ANO``, na.rm ``=`` ``TRUE``)`\
`anio`\
`#> [1] 2026`

## Pirámide por edad y sexo

[`plt_pyramid()`](https://fdzul.github.io/densnv/reference/plt_pyramid.md)
usa los casos confirmados (`ESTATUS_CASO == 2`) en 15 grupos de edad,
con hombres a la izquierda y mujeres a la derecha. Cada lado lleva un
ícono de Font Awesome y el total de casos por sexo, que funcionan como
leyenda. Para un estado o municipio, se filtra la base antes:

\
`oax`` ``<-`` ``x``[``x``$``CVE_EDO_REP`` ``==`` ``20`` ``&`` ``x``$``ANO`` ``==`` ``anio``, ``]`\
[`plt_pyramid`](https://fdzul.github.io/densnv/reference/plt_pyramid.md)`(``data ``=`` ``oax``,`\
`            col_male ``=`` ``"#0072B2"``,`\
`            col_female ``=`` ``"#CC79A7"``,`\
`            gap ``=`` ``0.18``,`\
`            size_age ``=`` ``3.5``,`\
`            size_count ``=`` ``3``,`\
`            icon_male ``=`` ``"person"``,`\
`            icon_female ``=`` ``"person-dress"``,`\
`            show_zero ``=`` ``FALSE``,`\
`            title ``=`` ``"Casos confirmados de dengue por grupo de edad y sexo"``,`\
`            subtitle ``=`` `[`paste0`](https://rdrr.io/r/base/paste.html)`(``"Oaxaca, "``, ``anio``)``,`\
`            caption ``=`` ``"Fuente: SINAVE/DGE, Secretaría de Salud."``)`

![plot of chunk piramide](figures/plt-es-piramide-1.png)

plot of chunk piramide

Para guardarla en alta resolución:
`ggplot2::ggsave("piramide.png", width = 8, height = 7, dpi = 300)`.

## Casos por diagnóstico y serotipo

[`plt_serotype()`](https://fdzul.github.io/densnv/reference/plt_serotype.md)
grafica los casos confirmados por estado (o por municipio, con
`cve_edo`) y diagnóstico final, e inserta un gráfico de los serotipos.
`scale_serotype`, `x_serotype` y `y_serotype` definen el tamaño y la
posición del gráfico insertado (ver
[`cowplot::draw_plot()`](https://wilkelab.org/cowplot/reference/draw_plot.html));
conviene ajustarlos según el número de barras.

\
[`plt_serotype`](https://fdzul.github.io/densnv/reference/plt_serotype.md)`(``data ``=`` ``x``,`\
`             year ``=`` ``anio``,`\
`             scale_serotype ``=`` ``1.7``,`\
`             x_serotype ``=`` ``0.5``,`\
`             y_serotype ``=`` ``0.17``,`\
`             cve_edo ``=`` ``NULL``)`

![plot of chunk serotipo_pais](figures/plt-es-serotipo_pais-1.png)

plot of chunk serotipo_pais

Un estado (Oaxaca), por municipio:

\
[`plt_serotype`](https://fdzul.github.io/densnv/reference/plt_serotype.md)`(``data ``=`` ``x``,`\
`             year ``=`` ``anio``,`\
`             scale_serotype ``=`` ``1.7``,`\
`             x_serotype ``=`` ``0.5``,`\
`             y_serotype ``=`` ``0.17``,`\
`             cve_edo ``=`` ``20``)`

![plot of chunk serotipo_oaxaca](figures/plt-es-serotipo_oaxaca-1.png)

plot of chunk serotipo_oaxaca

## Treemap

[`plt_treemap()`](https://fdzul.github.io/densnv/reference/plt_treemap.md)
muestra el peso de cada estado (o municipio) en el total de casos, por
diagnóstico final (dengue no grave, con signos de alarma y grave).

\
[`plt_treemap`](https://fdzul.github.io/densnv/reference/plt_treemap.md)`(``snv_dataset ``=`` ``x``,`\
`            country ``=`` ``TRUE``,`\
`            cve_edo ``=`` ``NULL``,`\
`            year ``=`` ``anio``)`

![plot of chunk treemap_pais](figures/plt-es-treemap_pais-1.png)

plot of chunk treemap_pais

\
[`plt_treemap`](https://fdzul.github.io/densnv/reference/plt_treemap.md)`(``snv_dataset ``=`` ``x``,`\
`            country ``=`` ``FALSE``,`\
`            cve_edo ``=`` ``20``,`\
`            year ``=`` ``anio``)`

![plot of chunk treemap_oaxaca](figures/plt-es-treemap_oaxaca-1.png)

plot of chunk treemap_oaxaca

## Mapa de calor por municipio y semana

[`plt_heatmap()`](https://fdzul.github.io/densnv/reference/plt_heatmap.md)
hace un mapa de calor interactivo (plotly): municipios en las filas,
semanas epidemiológicas en las columnas y el número de casos en el
color. Con `hospitalizados = TRUE` solo cuenta los casos hospitalizados.

\
[`plt_heatmap`](https://fdzul.github.io/densnv/reference/plt_heatmap.md)`(``dataset ``=`` ``x``,`\
`            state ``=`` ``"OAXACA"``,`\
`            year ``=`` ``anio``,`\
`            status ``=`` ``2``,`\
`            hospitalizados ``=`` ``FALSE``)`

![plot of chunk heatmap_fig](figures/plt-es-heatmap.png)

plot of chunk heatmap_fig

## Notas

1.  Las funciones usan el estado y municipio de **reporte** (`*_REP`).
2.  [`plt_pyramid()`](https://fdzul.github.io/densnv/reference/plt_pyramid.md)
    necesita los paquetes fontawesome y rsvg para los íconos; se
    conservan al guardar con `ggsave()`.
3.  Para presentaciones, los gráficos ggplot se pueden modificar con
    capas de ggplot2 (`+ ggplot2::theme(...)`).
