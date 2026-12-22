# mp_animated_mpo

Animated map of confirmed dengue cases by municipality and
epidemiological week, for the whole country or for one state.

## Usage

``` r
mp_animated_mpo(
  data,
  year,
  name,
  dir,
  country,
  breaks = NULL,
  save,
  cve_edo = NULL,
  text_size,
  dot = NULL,
  pal = NULL
)
```

## Arguments

- data:

  SINAVE dengue dataset (e.g. read with
  \`data.table::fread("DENGUE2\_.txt", quote = "", fill = TRUE)\`).

- year:

  year to map (ANO column).

- name:

  name of the gif file (without extension); \`"\_dot_animated_map.gif"\`
  or \`"\_areal_animated_map.gif"\` is added.

- dir:

  directory where the animation is saved (with "/" at the end).

- country:

  logical. TRUE = all the municipalities of Mexico; FALSE = the
  municipalities of the state given in \`cve_edo\`.

- breaks:

  numeric, step between the breaks of the legend (e.g. 5 gives 1, 6, 11,
  ...). If NULL, about 5 breaks are computed.

- save:

  logical. If TRUE the gif is saved in \`dir\`; if FALSE it is only
  shown.

- cve_edo:

  INEGI state code ("20" or 20). Required if \`country = FALSE\`. See
  [INEGI](https://www.inegi.org.mx/).

- text_size:

  size of the number of cases in each municipality.

- dot:

  logical. TRUE = proportional bubbles; FALSE = areal (choropleth) map.

- pal:

  palette function for the areal map (e.g. \`viridis::viridis\`).

## Value

a gif file of animation.

## Details

Confirmed cases (\`ESTATUS_CASO\` 2) with final diagnosis DNG, DCSA or
DG are counted by municipality of residence and epidemiological week.
The animation is built with \[tmap::tm_animate()\] and saved with
\[tmap::tmap_animation()\] (needs the gifski package).

## See also

\[tmap::tmap_animation()\], \[mp_animated_loc()\]

## Author

Felipe Antonio Dzul Manzanilla <felipe.dzul.m@gmail.com>

## Examples

``` r
if (FALSE) { # \dontrun{
dataset <- data.table::fread("DENGUE2_.txt", quote = "", fill = TRUE)

# Oaxaca, bubbles
mp_animated_mpo(data = dataset,
                year = 2026,
                name = "Oaxaca",
                dir = "6.Maps/",
                country = FALSE,
                breaks = 1,
                save = FALSE,
                cve_edo = "20",
                text_size = 0.3,
                dot = TRUE,
                pal = viridis::viridis)
} # }
```
