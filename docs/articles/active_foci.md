# Active transmission foci and epidemiological scenarios

[Versión en
español](https://fdzul.github.io/densnv/articles/focos_activos.md)

## Introduction

An **active transmission focus** is a group of dengue cases close in
space and time, which shows that the virus is circulating now in a
bounded area. Identifying it directs vector control to the blocks where
transmission is happening, instead of the whole city.

The
[`mp_active_foci()`](https://fdzul.github.io/densnv/reference/mp_active_foci.md)
function of **densnv**:

1.  Identifies the active foci with space-time DBSCAN.
2.  Delimits the transmission and control zones, and selects the blocks
    to treat.
3.  Tests whether the cases are more clustered in space and time than
    expected by chance (Knox test).
4.  Estimates the effective reproductive number (Rt) of the locality
    with
    [`rt_dengue()`](https://fdzul.github.io/densnv/reference/rt_dengue.md).
5.  Diagnoses the epidemiological scenario and proposes the operational
    strategy.
6.  Returns an interactive map with the foci, zones, blocks and cases.

The outputs (scenarios, actions and map labels) are in Spanish, the
language of the users of the Mexican vector-borne disease program.

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`densnv`](https://github.com/fdzul/densnv)`)`

## Data

The function uses the SINAVE dengue dataset with **geocoded** cases. The
required columns are:

| column | use |
|:---|:---|
| long, lat | Coordinates of the address (EPSG:4326) |
| ESTATUS_CASO | Case status: 1 probable, 2 confirmed |
| FEC_INI_SIGNOS_SINT | Date of onset of symptoms |
| CVE_EDO_REP, CVE_MPO_REP, CVE_LOC_REP | Locality of report, for Rt (place = “REP”) |

\
[`load`](https://rdrr.io/r/base/load.html)`(``"dengue_mx_2026.RData"``)`

## Parameters and rationale

| argument | default | rationale |
|:---|:---|:---|
| spatial_scale | 400 | Flight range of Aedes aegypti (metres) |
| temporal_scale | 21 | Maximum time between the onsets of two linked cases: intrinsic + extrinsic incubation period (days) |
| active_transmission_days | 28 | Window of active transmission (days): 21 days of incubation plus one week, so that the window covers the whole last epidemiological week |
| min_cases | 3 | Minimum cases in the space-time neighbourhood to form a focus |
| buffer_m | 200 | Buffer around the transmission zone for control (100 m is about one block) |
| method | “window” | “window”: only the cases of the window; “st-dbscan”: transmission chains, new and persistent foci |
| perm_days | 365 | Days of cases for the Knox test, Rt and ST-DBSCAN |
| n_sim | 999 | Permutations of the Knox test |

Distances are computed in metres with the **Mexico ITRF2008 / LCC
(EPSG:6372)** projection, with a scale error below 1% over the whole
country.

## How it works

1.  **Locality:** the locality polygon is extracted with
    [`rgeomex::extract_locality()`](https://fdzul.github.io/rgeomex/reference/extract_locality.html)
    and the cases are clipped to it.
2.  **Window of active transmission:** the window is the
    `active_transmission_days` days up to `ref_date` (by default, the
    latest onset).
3.  **DBSCAN** ([dbscan](https://doi.org/10.18637/jss.v091.i01)
    package): a case is a *core* case if there are at least `min_cases`
    cases (itself included) within `spatial_scale` metres and, with
    ST-DBSCAN, within `temporal_scale` days. Neighbouring core cases
    form the same focus. A focus is **active** if it has at least one
    case in the window.
4.  **Zones:** the transmission zone is the union of circles of
    `spatial_scale` metres around the recent cases of the focus; the
    control zone adds `buffer_m` metres. The blocks (INE 2020) that
    touch the control zone are selected.
5.  **Knox test, Rt and diagnosis** (next sections).
6.  **Interactive map** (mapgl, leaflet or mapview, argument
    `map_engine`), with basemaps and layers in a collapsible control,
    one legend per layer and a button to return to the locality.

## Example: Mérida

\
`res`` ``<-`` `[`mp_active_foci`](https://fdzul.github.io/densnv/reference/mp_active_foci.md)`(``geocoded_dataset ``=`` ``z``,`\
`                      cve_edo ``=`` ``"31"``,`\
`                      locality ``=`` ``"Merida"``,`\
`                      case_status ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``1``, ``2``)``,`\
`                      spatial_scale ``=`` ``400``,`\
`                      temporal_scale ``=`` ``21``,`\
`                      active_transmission_days ``=`` ``28``,`\
`                      min_cases ``=`` ``3``,`\
`                      buffer_m ``=`` ``0``,`\
`                      ref_date ``=`` ``NULL``,`\
`                      method ``=`` ``"st-dbscan"``,`\
`                      n_sim ``=`` ``999``,`\
`                      perm_days ``=`` ``365``,`\
`                      alpha ``=`` ``0.05``,`\
`                      seed ``=`` ``123``,`\
`                      place ``=`` ``"REP"``,`\
`                      mean_si ``=`` ``21``,`\
`                      std_si ``=`` ``6.1``,`\
`                      capacity_cases ``=`` ``NULL``,`\
`                      coverage_min ``=`` ``NULL``,`\
`                      foci_min ``=`` ``0.9``,`\
`                      print_map ``=`` ``FALSE``,`\
`                      save ``=`` ``FALSE``,`\
`                      dir ``=`` ``"./"``)`

The function returns a list with the interactive map (`res$map`), the
foci (`res$foci`), the transmission zones (`res$transmission`), the
blocks to treat (`res$blocks`), the cases (`res$cases`), the Knox test
(`res$knox`) and the diagnosis (`res$diagnostico`).

Summary of the active foci:

\
`sf``::`[`st_drop_geometry`](https://r-spatial.github.io/sf/reference/st_geometry.html)`(``res``$``foci``)``[``, `[`c`](https://rdrr.io/r/base/c.html)`(``"foco"``, ``"tipo"``, ``"casos"``, ``"casos_recientes"``,`\
`                                   ``"duracion_dias"``, ``"area_transmision_km2"``,`\
`                                   ``"manzanas"``)``]`\
`#> # A tibble: 7 × 7`\
`#>    foco tipo   casos casos_recientes duracion_dias area_transmision_km2 manzanas`\
`#>   <int> <chr>  <int>           <int>         <dbl>                <dbl>    <int>`\
`#> 1     1 Persi…    17               3            88                 0.89      135`\
`#> 2     2 Persi…     5               2            23                 0.78      102`\
`#> 3     3 Persi…     6               1            36                 0.5        73`\
`#> 4     4 Persi…     4               2            33                 0.55       61`\
`#> 5     5 Persi…     4               3            20                 0.79       86`\
`#> 6     6 Persi…     5               3            32                 0.63       91`\
`#> 7     7 Persi…     3               2            27                 0.78       70`

Transmission zones and blocks to treat (for confidentiality, the figure
does not show the cases):

![plot of chunk map_zones](figures/foci-map_zones-1.png)

plot of chunk map_zones

## Knox test

Are the foci real, or could they appear by chance? The **Knox test**
counts the **pairs of cases** that are close in space (≤
`spatial_scale`) and in time (≤ `temporal_scale`), the same distances
that link the cases with ST-DBSCAN. To know how many pairs to expect by
chance, the **dates of onset are permuted** among the cases of the
period: locations stay fixed (the distribution of the population is
respected) and the epidemic curve is kept.

1.  **RR** = observed pairs / expected pairs. RR = 1.13 means 13% more
    close pairs than expected.
2.  **p-value** = (1 + permutations with as many pairs or more) /
    (`n_sim` + 1).
3.  **Global Knox test:** all the pairs of the locality. It is the
    formal test.
4.  **Knox test by focus:** only the pairs inside the transmission zone
    of each focus, with Holm adjustment. The foci were selected because
    their cases are close in space and time, so these p-values are
    optimistic: use them to **prioritise** foci, not as a formal test.

On the map, the transmission zone is coloured by the test by focus:
**red**, significant (Holm p-value \< `alpha`); **yellow**,
non-significant excess (RR \> 1); **grey**, no excess (RR ≤ 1).

\
`res``$``knox``[`[`c`](https://rdrr.io/r/base/c.html)`(``"n_casos"``, ``"pares_espacio"``, ``"knox"``, ``"esperados"``, ``"rr"``, ``"p_value"``)``]`\
`#> $n_casos`\
`#> [1] 1087`\
`#> `\
`#> $pares_espacio`\
`#> [1] 2957`\
`#> `\
`#> $knox`\
`#> [1] 426`\
`#> `\
`#> $esperados`\
`#> [1] 386.1481`\
`#> `\
`#> $rr`\
`#> [1] 1.103204`\
`#> `\
`#> $p_value`\
`#> [1] 0.026`\
`sf``::`[`st_drop_geometry`](https://r-spatial.github.io/sf/reference/st_geometry.html)`(``res``$``foci``)``[``, `[`c`](https://rdrr.io/r/base/c.html)`(``"foco"``, ``"knox_pares"``, ``"knox_esperados"``,`\
`                                   ``"knox_rr"``, ``"p_value"``, ``"p_holm"``, ``"significativo"``)``]`\
`#> # A tibble: 7 × 7`\
`#>    foco knox_pares knox_esperados knox_rr p_value p_holm significativo`\
`#>   <int>      <dbl>          <dbl>   <dbl>   <dbl>  <dbl> <lgl>        `\
`#> 1     1         30          31.2     0.96   0.574  1     FALSE        `\
`#> 2     2          7           5.78    1.21   0.355  1     FALSE        `\
`#> 3     3          8           3.49    2.29   0.025  0.15  FALSE        `\
`#> 4     4          2           0.86    2.33   0.167  0.835 FALSE        `\
`#> 5     5          6           1.71    3.51   0.015  0.105 FALSE        `\
`#> 6     6         14          11.5     1.22   0.255  1     FALSE        `\
`#> 7     7          4           4.63    0.86   0.68   1     FALSE`

Null distribution of the pairs (permuted dates) and observed value (red
line):

\
[`hist`](https://rdrr.io/r/graphics/hist.html)`(``res``$``knox``$``sim``, breaks ``=`` ``30``, main ``=`` ``""``, col ``=`` ``"gray85"``, border ``=`` ``"white"``,`\
`     xlab ``=`` ``"Pairs close in space and time (permutations)"``,`\
`     xlim ``=`` `[`range`](https://rdrr.io/r/base/range.html)`(`[`c`](https://rdrr.io/r/base/c.html)`(``res``$``knox``$``sim``, ``res``$``knox``$``knox``)``)``)`\
[`abline`](https://rdrr.io/r/graphics/abline.html)`(``v ``=`` ``res``$``knox``$``knox``, col ``=`` ``"red"``, lwd ``=`` ``2``)`

![plot of chunk knox_hist](figures/foci-knox_hist-1.png)

plot of chunk knox_hist

With many cases even a small excess is significant, so the **RR**
(effect size) should be read together with the p-value.

## Effective reproductive number (Rt)

The Rt of the locality is estimated with
[`rt_dengue()`](https://fdzul.github.io/densnv/reference/rt_dengue.md)
([EpiEstim](https://CRAN.R-project.org/package=EpiEstim) package, gamma
serial interval with mean `mean_si` = 21 days and standard deviation
`std_si` = 6.1). **All the cases reported in the locality** are used
(`place = "REP"`), geocoded or not. In non-endemic localities the cases
are reported in the place of exposure, so the place of report is used
instead of the place of residence.

The **phase of the outbreak** is given by the 95% credible interval of
the Rt of the window:

1.  **En ascenso** (increasing): lower limit \> 1.
2.  **Estable** (stable): the interval includes 1.
3.  **En descenso** (decreasing): upper limit \< 1.

\
`res``$``diagnostico``$``rt_plot`

![plot of chunk rt](figures/foci-rt-1.png)

plot of chunk rt

The curve uses weekly sliding windows with at least 10 cases and starts
`mean_si` + 2 `std_si` days after the beginning of the dataset: before
that there is no history of cases and Rt is overestimated. Why a window?
Daily counts are very noisy; the window pools the cases of several days
and assumes Rt constant within it. A short window detects changes sooner
but is noisy; a long one is more precise but slower to show a change of
phase.

## Diagnosis of the epidemiological scenario

According to dengue outbreak experts, transmission becomes
**generalised** with:

1.  **A sustained and significant increase:** the cases of the window
    are significantly above the mean of the earlier windows of the
    period, excluding the current and the previous one (Poisson test),
    the previous window is also above it, and the Rt of the window is
    above 1.
2.  **Cases that exceed the operational capacity:** the cases per week
    are more than `capacity_cases` (cases that the brigades can work per
    week: the house of the case and the houses around it). It is local
    information given by the program; with `NULL` it is not evaluated.
3.  **Cases dispersed over the locality:** the circles of
    `spatial_scale` metres around the recent cases cover `coverage_min`
    or more of the locality (by default 40% with an active window of 21
    days and 50% with 28 days), or `foci_min` (90%) or more of the
    recent cases are in foci.

Transmission is generalised with criterion 1 and, in addition, 2 or 3.

| scenario | criterion | action |
|:---|:---|:---|
| Transmisión generalizada (generalised) | Increase and (dispersion or capacity exceeded) | Barrido (whole locality); operativo integral (megaoperativo) if the operational capacity is exceeded |
| Transmisión focalizada (focalised) | 50% or more of the recent cases in foci | Focalised strategy, prioritising the significant foci |
| Transmisión focalizada con casos dispersos (focalised with dispersed cases) | Less than 50% of the recent cases in foci | Focalised strategy and control around the isolated cases |
| Casos dispersos (scattered cases) | No active focus | Entomological surveillance and control around the cases |
| Casos insuficientes (insufficient cases) | Fewer than 50 cases in the period | Surveillance |

With a significant increase and Rt **in ascent**, but without
generalised transmission, the action starts with an **early warning**
(*alerta temprana*).

\
`res``$``diagnostico``$``escenario`\
`#> [1] "Transmisión focalizada con casos dispersos"`\
`res``$``diagnostico``$``detalle`\
`#> [1] "Incremento: 99 casos en la ventana actual y 132 en la previa; media de las 11 ventanas anteriores de 28 días (sin contar la actual ni la previa): 77.8 (razón 1.27, p = 0.012); Rt de la ventana actual: 0.82 (IC95% 0.66 a 0.99), en descenso. No."`\
`#> [2] "Capacidad operativa: 24.8 casos por semana a trabajar (capacidad no indicada)."                                                                                                                                                                     `\
`#> [3] "Dispersión: los casos recientes (a 400 m) cubren 16% de la localidad (umbral 50%); casos recientes en focos: 16% (umbral 90%). No dispersos en toda la localidad."                                                                                  `\
`#> [4] "Interacción espacio-temporal (Knox): Sí (RR = 1.1, p = 0.026)."`\
`res``$``diagnostico``$``accion`\
`#> [1] "Estrategia focalizada en las zonas de control: nebulización con máquina pesada (3 a 4 aplicaciones, una por semana), control larvario (cobertura > 85%, ICP < 3%) y termonebulización (casos de las últimas 2 semanas). Además, control alrededor de los casos aislados."`

## Contrasting scenarios

The same function, in three localities and several dates:

\
`runs`` ``<-`` `[`data.frame`](https://rdrr.io/r/base/data.frame.html)`(``cve_edo  ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"31"``, ``"31"``, ``"30"``, ``"30"``, ``"30"``)``,`\
`                   locality ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"Merida"``, ``"Ticul"``, ``"Coatzacoalcos"``,`\
`                                ``"Coatzacoalcos"``, ``"Coatzacoalcos"``)``,`\
`                   ref_date ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``NA``, ``"2026-10-15"``, ``"2026-08-15"``,`\
`                                ``"2026-09-15"``, ``"2026-10-15"``)``)`\
`rows`` ``<-`` `[`list`](https://rdrr.io/r/base/list.html)`(``)`\
`for``(``k`` ``in`` `[`seq_len`](https://rdrr.io/r/base/seq.html)`(`[`nrow`](https://rdrr.io/r/base/nrow.html)`(``runs``)``)``)``{`\
`  ``r`` ``<-`` `[`tryCatch`](https://rdrr.io/r/base/conditions.html)`(`[`suppressMessages`](https://rdrr.io/r/base/message.html)`(`\
`    `[`mp_active_foci`](https://fdzul.github.io/densnv/reference/mp_active_foci.md)`(``geocoded_dataset ``=`` ``z``,`\
`                   cve_edo ``=`` ``runs``$``cve_edo``[``k``]``,`\
`                   locality ``=`` ``runs``$``locality``[``k``]``,`\
`                   case_status ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``1``, ``2``)``,`\
`                   spatial_scale ``=`` ``400``,`\
`                   temporal_scale ``=`` ``21``,`\
`                   active_transmission_days ``=`` ``28``,`\
`                   min_cases ``=`` ``3``,`\
`                   buffer_m ``=`` ``0``,`\
`                   ref_date ``=`` ``if``(`[`is.na`](https://rdrr.io/r/base/NA.html)`(``runs``$``ref_date``[``k``]``)``)`` ``NULL`` ``else`` ``runs``$``ref_date``[``k``]``,`\
`                   method ``=`` ``"st-dbscan"``,`\
`                   n_sim ``=`` ``999``,`\
`                   perm_days ``=`` ``365``,`\
`                   alpha ``=`` ``0.05``,`\
`                   seed ``=`` ``123``,`\
`                   place ``=`` ``"REP"``,`\
`                   mean_si ``=`` ``21``,`\
`                   std_si ``=`` ``6.1``,`\
`                   capacity_cases ``=`` ``NULL``,`\
`                   coverage_min ``=`` ``NULL``,`\
`                   foci_min ``=`` ``0.9``,`\
`                   print_map ``=`` ``FALSE``,`\
`                   save ``=`` ``FALSE``,`\
`                   dir ``=`` ``"./"``)``)``,`\
`    error ``=`` ``function``(``e``)`` ``NULL``)`\
`  ``if``(``!`[`is.null`](https://rdrr.io/r/base/NULL.html)`(``r``)``)`` ``rows``[[`[`length`](https://rdrr.io/r/base/length.html)`(``rows``)`` ``+`` ``1``]``]`` ``<-`` ``r``$``diagnostico``$``tabla`\
`}`\
`table_runs`` ``<-`` `[`do.call`](https://rdrr.io/r/base/do.call.html)`(``rbind``, ``rows``)`\
`table_runs``[``, `[`c`](https://rdrr.io/r/base/c.html)`(``"localidad"``, ``"ref_date"``, ``"rt"``, ``"fase"``, ``"cobertura_casos"``,`\
`               ``"pct_casos_en_focos"``, ``"knox_rr"``, ``"escenario"``, ``"alerta_temprana"``)``]`\
`#>       localidad   ref_date   rt        fase cobertura_casos pct_casos_en_focos`\
`#> 1        Merida 2026-12-16 0.82 En descenso            16.4                 16`\
`#> 2         Ticul 2026-10-15 3.04  En ascenso            77.0                 86`\
`#> 3 Coatzacoalcos 2026-08-15 1.38  En ascenso            33.6                 59`\
`#> 4 Coatzacoalcos 2026-09-15 1.29  En ascenso            40.6                 73`\
`#> 5 Coatzacoalcos 2026-10-15 1.37  En ascenso            63.9                 73`\
`#>   knox_rr                                  escenario alerta_temprana`\
`#> 1    1.10 Transmisión focalizada con casos dispersos           FALSE`\
`#> 2    1.09                   Transmisión generalizada           FALSE`\
`#> 3    1.22                     Transmisión focalizada            TRUE`\
`#> 4    1.18                     Transmisión focalizada            TRUE`\
`#> 5    1.11                   Transmisión generalizada           FALSE`

1.  **Mérida:** focalised transmission with dispersed cases; the Knox
    test shows local transmission chains.
2.  **Ticul:** explosive outbreak concentrated in a few weeks; the cases
    cover most of the locality. A *barrido* of the whole locality is
    indicated.
3.  **Coatzacoalcos:** the early warning appears in August and
    September, before transmission becomes generalised in October.

## Limitations

1.  The thresholds of the diagnosis (50 cases, 40-50% coverage, 90% of
    cases in foci, 50% for focalised) are rules of thumb calibrated with
    71 localities in 2026; they should be reviewed with more years and
    regions.
2.  The increase is compared with the mean of the last year, not with
    the endemic channel (historical mean), because the historical
    dataset is not available.
3.  The last days of the dataset are incomplete because of the delay of
    report, which lowers the Rt of the window.
4.  The Knox test by focus is optimistic (see above); the formal test is
    the global one.
5.  The operational capacity is local information that the program must
    provide.

## References

1.  Hahsler M, Piekenbrock M, Doran D (2019). dbscan: Fast Density-Based
    Clustering with R. *Journal of Statistical Software*, 91(1), 1-30.
    <https://doi.org/10.18637/jss.v091.i01>
2.  Knox EG (1964). The detection of space-time interactions. *Journal
    of the Royal Statistical Society, Series C*, 13(1), 25-30.
3.  Kulldorff M, Hjalmars U (1999). The Knox method and other tests for
    space-time interaction. *Biometrics*, 55(2), 544-552.
4.  Cori A, Ferguson NM, Fraser C, Cauchemez S (2013). A new framework
    and software to estimate time-varying reproduction numbers during
    epidemics. *American Journal of Epidemiology*, 178(9), 1505-1512.
