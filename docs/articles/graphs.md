# Graphs of dengue cases

[Versión en
español](https://fdzul.github.io/densnv/articles/graficos.md)

## Introduction

**densnv** has four functions to plot the dengue cases of the SINAVE
dataset:

| function | graph | output |
|:---|:---|:---|
| plt_pyramid() | Pyramid of confirmed cases by age group and sex | ggplot |
| plt_serotype() | Confirmed cases by state or municipality and diagnosis, with the serotypes | ggplot (cowplot) |
| plt_treemap() | Treemap of cases by state or municipality and final diagnosis | ggplot |
| plt_heatmap() | Interactive heatmap (plotly) of cases by municipality and week | plotly |

Titles and labels are in Spanish, the language of the users of the
Mexican vector-borne disease program.

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`densnv`](https://github.com/fdzul/densnv)`)`

## Data

\
`x`` ``<-`` ``data.table``::`[`fread`](https://rdrr.io/pkg/data.table/man/fread.html)`(``"DENGUE2_.txt"``, quote ``=`` ``""``, fill ``=`` ``TRUE``)`

\
`year`` ``<-`` `[`max`](https://rdrr.io/r/base/Extremes.html)`(``x``$``ANO``, na.rm ``=`` ``TRUE``)`\
`year`\
`#> [1] 2026`

## Pyramid by age and sex

[`plt_pyramid()`](https://fdzul.github.io/densnv/reference/plt_pyramid.md)
uses the confirmed cases (`ESTATUS_CASO == 2`) in 15 age groups, with
males on the left and females on the right. Each side is headed by a
Font Awesome icon and the total cases by sex, which act as the legend.
For a state or municipality, filter the dataset first:

\
`oax`` ``<-`` ``x``[``x``$``CVE_EDO_REP`` ``==`` ``20`` ``&`` ``x``$``ANO`` ``==`` ``year``, ``]`\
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
`            subtitle ``=`` `[`paste0`](https://rdrr.io/r/base/paste.html)`(``"Oaxaca, "``, ``year``)``,`\
`            caption ``=`` ``"Fuente: SINAVE/DGE, Secretaría de Salud."``)`

![plot of chunk pyramid](figures/plt-en-pyramid-1.png)

plot of chunk pyramid

To save it in high resolution:
`ggplot2::ggsave("pyramid.png", width = 8, height = 7, dpi = 300)`.

## Cases by diagnosis and serotype

[`plt_serotype()`](https://fdzul.github.io/densnv/reference/plt_serotype.md)
plots the confirmed cases by state (or by municipality, with `cve_edo`)
and final diagnosis, and inserts a plot of the serotypes.
`scale_serotype`, `x_serotype` and `y_serotype` set the size and
position of the inserted plot (see
[`cowplot::draw_plot()`](https://wilkelab.org/cowplot/reference/draw_plot.html));
adjust them to the number of bars.

\
[`plt_serotype`](https://fdzul.github.io/densnv/reference/plt_serotype.md)`(``data ``=`` ``x``,`\
`             year ``=`` ``year``,`\
`             scale_serotype ``=`` ``1.7``,`\
`             x_serotype ``=`` ``0.5``,`\
`             y_serotype ``=`` ``0.17``,`\
`             cve_edo ``=`` ``NULL``)`

![plot of chunk serotype_country](figures/plt-en-serotype_country-1.png)

plot of chunk serotype_country

One state (Oaxaca), by municipality:

\
[`plt_serotype`](https://fdzul.github.io/densnv/reference/plt_serotype.md)`(``data ``=`` ``x``,`\
`             year ``=`` ``year``,`\
`             scale_serotype ``=`` ``1.7``,`\
`             x_serotype ``=`` ``0.5``,`\
`             y_serotype ``=`` ``0.17``,`\
`             cve_edo ``=`` ``20``)`

![plot of chunk serotype_oaxaca](figures/plt-en-serotype_oaxaca-1.png)

plot of chunk serotype_oaxaca

## Treemap

[`plt_treemap()`](https://fdzul.github.io/densnv/reference/plt_treemap.md)
shows the weight of each state (or municipality) in the total cases, by
final diagnosis (non-severe dengue, with warning signs and severe).

\
[`plt_treemap`](https://fdzul.github.io/densnv/reference/plt_treemap.md)`(``snv_dataset ``=`` ``x``,`\
`            country ``=`` ``TRUE``,`\
`            cve_edo ``=`` ``NULL``,`\
`            year ``=`` ``year``)`

![plot of chunk treemap_country](figures/plt-en-treemap_country-1.png)

plot of chunk treemap_country

\
[`plt_treemap`](https://fdzul.github.io/densnv/reference/plt_treemap.md)`(``snv_dataset ``=`` ``x``,`\
`            country ``=`` ``FALSE``,`\
`            cve_edo ``=`` ``20``,`\
`            year ``=`` ``year``)`

![plot of chunk treemap_oaxaca](figures/plt-en-treemap_oaxaca-1.png)

plot of chunk treemap_oaxaca

## Heatmap by municipality and week

[`plt_heatmap()`](https://fdzul.github.io/densnv/reference/plt_heatmap.md)
makes an interactive heatmap (plotly): municipalities in the rows,
epidemiological weeks in the columns and the number of cases in the
colour. With `hospitalizados = TRUE` only hospitalised cases are
counted.

\
[`plt_heatmap`](https://fdzul.github.io/densnv/reference/plt_heatmap.md)`(``dataset ``=`` ``x``,`\
`            state ``=`` ``"OAXACA"``,`\
`            year ``=`` ``year``,`\
`            status ``=`` ``2``,`\
`            hospitalizados ``=`` ``FALSE``)`

![plot of chunk heatmap_fig](figures/plt-en-heatmap.png)

plot of chunk heatmap_fig

## Notes

1.  The functions use the state and municipality of **report**
    (`*_REP`).
2.  [`plt_pyramid()`](https://fdzul.github.io/densnv/reference/plt_pyramid.md)
    needs the fontawesome and rsvg packages for the icons; they are kept
    when saving with `ggsave()`.
3.  The ggplot graphs can be modified with ggplot2 layers
    (`+ ggplot2::theme(...)`).
