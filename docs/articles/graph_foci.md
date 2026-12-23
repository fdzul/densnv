# Transmission foci from the space-time link graph

[Versión en
español](https://fdzul.github.io/densnv/articles/focos_grafo.md)

## Introduction

Two dengue cases are linked when they are close enough in space and time
for one to have infected the other through the mosquito: at most 400 m
apart, the flight range of *Aedes aegypti*, and at most 21 days apart in
their onset of symptoms, the intrinsic plus extrinsic incubation
periods. This is the rule of the Knox test.

If case A is linked to B, and B to C, the three belong to the same
**transmission chain**, even when A and C are farther apart than 400 m
or 21 days.
[`mp_graph_foci()`](https://fdzul.github.io/densnv/reference/mp_graph_foci.md)
builds a graph with the cases as vertices and the links as edges, and
takes each connected component of the graph as a chain. A chain with at
least `min_cases` cases is a **transmission focus**. With the window of
active transmission (the last 28 days up to the reference date), each
focus gets a status:

| status          | meaning                                             | colour |
|:----------------|:----------------------------------------------------|:-------|
| Foco activo     | All its cases have onset in the window: a new focus | Red    |
| Foco recurrente | It has cases in the window but started before it    | Orange |
| Foco inactivo   | It has no cases in the window                       | Grey   |

The status names are in Spanish, the language of the users of the
Mexican vector-borne disease program.

### How it differs from the other space-time functions

| function | question | method |
|:---|:---|:---|
| denhotspots::transmission_chains_map() | Is there space-time interaction, and where are the links? | Global Knox test; draws each linked pair |
| densnv::mp_graph_foci() | Which chains do the linked cases form, and which are still active? | Connected components of the link graph (single linkage) |
| densnv::mp_active_foci() | Where are the active foci today, and which blocks must be treated? | DBSCAN or ST-DBSCAN (density), Knox test by focus, Rt and scenario |

Linking is transitive, so chains can grow: with a whole year of cases in
an endemic locality, many chains join into one large focus.
[`mp_graph_foci()`](https://fdzul.github.io/densnv/reference/mp_graph_foci.md)
shows the history of each focus (when it started, how long it lasted,
whether it is still active). To separate the foci of the moment and
decide where to act, use
[`mp_active_foci()`](https://fdzul.github.io/densnv/reference/mp_active_foci.md).

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`densnv`](https://github.com/fdzul/densnv)`)`

## Data

The example uses `sim_dengue`, a simulated dataset of the
**denhotspots** package with the structure of the SINAVE geocoded
dataset (Guadalajara metropolitan area, 2019–2024). Only the cases of
2024 are used. The required columns are:

| column              | use                                               |
|:--------------------|:--------------------------------------------------|
| long, lat           | Coordinates of the address (EPSG:4326)            |
| ESTATUS_CASO        | Case status: 1 probable, 2 confirmed, 3 discarded |
| FEC_INI_SIGNOS_SINT | Date of onset of symptoms                         |

\
`x`` ``<-`` `[`subset`](https://rdrr.io/r/base/subset.html)`(``denhotspots``::`[`sim_dengue`](https://fdzul.github.io/denhotspots/reference/sim_dengue.html)`, ``ANO`` ``==`` ``2024``)`\
[`nrow`](https://rdrr.io/r/base/nrow.html)`(``x``)`\
`#> [1] 1680`\
[`table`](https://rdrr.io/r/base/table.html)`(``x``$``ESTATUS_CASO``)`\
`#> `\
`#>    1    2 `\
`#> 1039  641`

## Arguments

| argument | default | meaning |
|:---|:---|:---|
| cve_edo, locality | NULL, NULL | State and locality whose cases are used (NULL: all the cases) |
| case_status | c(1, 2) | Probable (1) and confirmed (2) cases |
| spatial_scale | 400 | Maximum distance between linked cases (m) |
| temporal_scale | 21 | Maximum time between the onsets of linked cases (days) |
| active_transmission_days | 28 | Window of active transmission up to ref_date (days) |
| min_cases | 3 | Minimum cases of a chain to be a focus |
| buffer_m | 200 | Control area around the cases of each focus (m) |
| ref_date | NULL | Reference date (NULL: last date of onset) |
| map_engine | “mapgl” | “mapgl”, “leaflet” or “mapview” |

With SINAVE data, `cve_edo` and `locality` select the cases of a state
or a locality (for example `cve_edo = "14"` and
`locality = c("Guadalajara", "Zapopan", "Tlaquepaque", "Tonala")`). The
simulated dataset already covers one area, so here `cve_edo = NULL`.

## Foci of 2024

\
`res`` ``<-`` `[`mp_graph_foci`](https://fdzul.github.io/densnv/reference/mp_graph_foci.md)`(``geocoded_dataset ``=`` ``x``,`\
`                     cve_edo ``=`` ``NULL``,`\
`                     case_status ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``1``, ``2``)``,`\
`                     spatial_scale ``=`` ``400``,`\
`                     temporal_scale ``=`` ``21``,`\
`                     active_transmission_days ``=`` ``28``,`\
`                     min_cases ``=`` ``3``,`\
`                     buffer_m ``=`` ``200``,`\
`                     map_engine ``=`` ``"mapgl"``,`\
`                     print_map ``=`` ``FALSE``)`

The summary gives the reference date, the number of cases, links, chains
and foci, and the foci by status:

\
`res``$``summary`\
`#>     ref_date spatial_scale temporal_scale active_transmission_days case_status`\
`#> 1 2024-12-30           400             21                       28         1,2`\
`#>   cases links chains foci active recurrent inactive cases_in_foci`\
`#> 1  1680  4272    514   89      3         9       77          1112`

Of the 1680 cases, 1112 (66%) belong to one of the 89 foci. On
30/12/2024, 3 foci are active (new), 9 recurrent and 77 inactive.

`foci_table` describes each focus. The largest ones:

\
`ft`` ``<-`` ``res``$``foci_table`\
[`head`](https://rdrr.io/r/utils/head.html)`(``ft``[`[`order`](https://rdrr.io/r/base/order.html)`(``-``ft``$``n_cases``)``, ``]``, ``10``)`\
`#>    focus n_cases first_onset last_onset duration_days cases_in_window`\
`#> 5      5     237  2024-06-04 2024-12-23           203            TRUE`\
`#> 12    12     158  2024-07-03 2024-12-24           175            TRUE`\
`#> 14    14     145  2024-07-08 2024-12-21           167            TRUE`\
`#> 22    22     129  2024-07-25 2024-12-10           139            TRUE`\
`#> 23    23      84  2024-07-29 2024-12-13           138            TRUE`\
`#> 33    33      32  2024-08-14 2024-11-14            93           FALSE`\
`#> 7      7      11  2024-06-18 2024-08-01            45           FALSE`\
`#> 61    61       9  2024-09-29 2024-11-18            51           FALSE`\
`#> 2      2       8  2024-04-15 2024-05-22            38           FALSE`\
`#> 18    18       8  2024-07-17 2024-10-08            84           FALSE`\
`#>    started_in_window    focus_status`\
`#> 5              FALSE Foco recurrente`\
`#> 12             FALSE Foco recurrente`\
`#> 14             FALSE Foco recurrente`\
`#> 22             FALSE Foco recurrente`\
`#> 23             FALSE Foco recurrente`\
`#> 33             FALSE   Foco inactivo`\
`#> 7              FALSE   Foco inactivo`\
`#> 61             FALSE   Foco inactivo`\
`#> 2              FALSE   Foco inactivo`\
`#> 18             FALSE   Foco inactivo`

`duration_days` counts calendar days from the first to the last onset,
both included. The duration of the foci by status:

\
[`aggregate`](https://rdrr.io/r/stats/aggregate.html)`(``duration_days`` ``~`` ``focus_status``, data ``=`` ``ft``,`\
`          FUN ``=`` ``function``(``d``)`` `[`c`](https://rdrr.io/r/base/c.html)`(``foci ``=`` `[`length`](https://rdrr.io/r/base/length.html)`(``d``)``, median ``=`` `[`median`](https://rdrr.io/r/stats/median.html)`(``d``)``, max ``=`` `[`max`](https://rdrr.io/r/base/Extremes.html)`(``d``)``)``)`\
`#>      focus_status duration_days.foci duration_days.median duration_days.max`\
`#> 1     Foco activo                  3                   14                26`\
`#> 2   Foco inactivo                 77                   19                93`\
`#> 3 Foco recurrente                  9                  138               203`

## Map

The map shows only the foci, their links and their cases, coloured by
the status of the focus. The cases outside foci are not drawn, so the
map stays light with many cases. The image shows the map as it opens. In
R the map is interactive: each layer can be turned on and off, its
legend goes with it, and each case and focus has a popup.

\
`res``$``map`

![plot of chunk map](figures/graph-map-1.png)

plot of chunk map

## Reading the result

1.  **Foco activo (red).** Every case started in the last 28 days. It is
    a new focus: control here has the most to gain.
2.  **Foco recurrente (orange).** It still has cases in the window but
    started earlier. Transmission has continued for weeks; check what
    control was done and why it did not stop it.
3.  **Foco inactivo (grey).** No case in the last 28 days. It is
    history: useful to see where transmission was, not to plan today’s
    control.

A single large recurrent focus covering most of the city means that the
year’s chains have joined. In that case run
[`mp_active_foci()`](https://fdzul.github.io/densnv/reference/mp_active_foci.md)
to separate the foci of the last 28 days.

## Other map engines

\
`res_leaflet`` ``<-`` `[`mp_graph_foci`](https://fdzul.github.io/densnv/reference/mp_graph_foci.md)`(``x``, cve_edo ``=`` ``NULL``, map_engine ``=`` ``"leaflet"``)`\
`res_mapview`` ``<-`` `[`mp_graph_foci`](https://fdzul.github.io/densnv/reference/mp_graph_foci.md)`(``x``, cve_edo ``=`` ``NULL``, map_engine ``=`` ``"mapview"``)`
