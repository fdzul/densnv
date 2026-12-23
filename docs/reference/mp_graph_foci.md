# Map of the transmission foci of a space-time link graph

Links every pair of cases that are at most \`spatial_scale\` metres and
at most \`temporal_scale\` days apart, builds an undirected graph with
the cases as vertices and the links as edges, and takes each connected
component of the graph as a transmission chain. Chains with at least
\`min_cases\` cases are transmission foci. With the window of active
transmission (the \`active_transmission_days\` days up to \`ref_date\`),
a focus is "Foco activo" when all its cases are in the window, "Foco
persistente" when it has cases in the window but started before it, and
"Foco inactivo" when it has no cases in the window. The foci, their
control areas, links and cases are drawn on an interactive map.

## Usage

``` r
mp_graph_foci(
  geocoded_dataset,
  cve_edo = NULL,
  locality = NULL,
  case_status = c(1, 2),
  spatial_scale = 400,
  temporal_scale = 21,
  active_transmission_days = 28,
  min_cases = 3,
  buffer_m = 200,
  area_method = c("hull", "circles"),
  ref_date = NULL,
  map_engine = c("mapgl", "leaflet", "mapview"),
  print_map = TRUE,
  status_col = "ESTATUS_CASO",
  lon = "long",
  lat = "lat",
  onset = "FEC_INI_SIGNOS_SINT",
  crs = 6372,
  ...
)
```

## Arguments

- geocoded_dataset:

  a data frame with the geocoded cases (the state or national geocoded
  dataset), with the coordinates in longitude and latitude (EPSG:4326)
  and the date of onset of symptoms.

- cve_edo:

  INEGI key of the state ("01" to "32"). The cases are kept only if they
  fall inside the state or, with \`locality\`, inside the locality.
  \`NULL\` keeps all the cases (for example, a dataset already
  restricted to one area).

- locality:

  name(s) of the locality or localities of the state, as in
  \[rgeomex::extract_locality()\]; several names give a metropolitan
  area, for example \`c("Guadalajara", "Zapopan", "Tlaquepaque",
  "Tonala")\`. \`NULL\` uses the whole state.

- case_status:

  case status (column \`ESTATUS_CASO\` of SINAVE) of the cases to link,
  as codes or names, in any combination: 1 or "probable", 2 or
  "confirmed" ("confirmado"), 3 or "discarded" ("descartado"). Default
  \`c(1, 2)\`, probable and confirmed. \`NULL\` uses all the cases.

- spatial_scale:

  spatial scale in metres: maximum distance between two linked cases,
  the flight range of \*Aedes aegypti\* (default 400). Its abbreviation
  \`ds\` is also accepted.

- temporal_scale:

  temporal scale in days: maximum time between the onsets of two linked
  cases, the intrinsic + extrinsic incubation periods (default 21). Its
  abbreviation \`dt\` is also accepted.

- active_transmission_days:

  window of active transmission, in days up to \`ref_date\` (default 28:
  21 days of incubation plus one week, so that the window covers the
  whole last epidemiological week). A focus with cases in this window is
  active.

- min_cases:

  minimum number of cases of a chain to be a focus (default 3).

- buffer_m:

  width in metres of the control area around the cases of each focus
  (default 200).

- area_method:

  method that draws the control area of each focus from all its cases:
  \`"hull"\` (default), the convex hull of the cases plus
  \`spatial_scale\` metres; \`"circles"\`, the union of circles of
  \`spatial_scale\` metres around the cases. In both, \`spatial_scale\`
  is the flight range of the mosquito and \`buffer_m\` is added. The
  same methods are used by \[mp_active_foci()\].

- ref_date:

  reference date (\`Date\` or \`"YYYY-MM-DD"\`). The cases with onset
  after it are not used. Default \`NULL\`, the last date of onset of the
  cases of the area.

- map_engine:

  package used to draw the map: \`"mapgl"\` (default, MapLibre),
  \`"leaflet"\` or \`"mapview"\`, with the style of
  \[mp_active_foci()\]: five basemaps that can be turned on and off
  (Esri Dark Gray, Esri Light Gray, OpenStreetMap, World Imagery,
  OpenTopoMap), the layers in a collapsible control, one legend per
  layer (shown and hidden with its layer), popups and a button to return
  to the area. None of them needs an API key. The map shows only the
  foci, their links and their cases, so that it stays light with many
  cases.

- print_map:

  logical. If \`TRUE\` (default) the map is printed.

- status_col:

  name of the column with the case status. Default \`"ESTATUS_CASO"\`.

- lon, lat, onset:

  names of the columns with the longitude, the latitude and the date of
  onset of symptoms. Default \`"long"\`, \`"lat"\` and
  \`"FEC_INI_SIGNOS_SINT"\`.

- crs:

  projected coordinate reference system in metres used to measure
  distances. Default EPSG:6372 (Mexico ITRF2008 / LCC).

- ...:

  the abbreviations \`ds\` (\`spatial_scale\`) and \`dt\`
  (\`temporal_scale\`).

## Value

a list (invisibly) with:

- map:

  interactive map (mapgl, leaflet or mapview, by \`map_engine\`).

- cases:

  sf (EPSG:4326) with the cases, their chain (\`chain\`), their focus
  (\`focus\`, NA when the chain has fewer than \`min_cases\` cases) and
  the status of the focus (\`focus_status\`).

- links:

  sf (EPSG:4326, LINESTRING) with one line per link and its distance (m)
  and time (days).

- foci:

  sf (EPSG:4326, POLYGON) with one row per focus: the columns of
  \`foci_table\` and the control area (convex hull of its cases or
  circles around them, by \`area_method\`, plus \`spatial_scale\` and
  \`buffer_m\`).

- foci_table:

  data frame with one row per focus: focus, number of cases
  (\`n_cases\`), first and last date of onset (\`first_onset\`,
  \`last_onset\`), duration in calendar days, first and last day
  included (\`duration_days\`), whether it has cases in the window of
  active transmission (\`cases_in_window\`) and whether it started in it
  (\`started_in_window\`), and its status (\`focus_status\`: "Foco
  activo", "Foco persistente", "Foco inactivo").

- summary:

  data frame with the number of cases, links, chains and foci, and the
  foci by status (\`active\`, \`persistent\`, \`inactive\`).

- area:

  sf (EPSG:4326) with the state or locality polygon(s) used to select
  the cases (NULL when \`cve_edo = NULL\`).

## Details

mp_graph_foci

Two cases are linked when their distance is \`\<= spatial_scale\` and
the difference of their dates of onset is \`\<= temporal_scale\`, the
same rule as the Knox test (\`denhotspots::knox_test()\`). Linking is
transitive: a chain can be longer than \`spatial_scale\` in space and
\`temporal_scale\` in time when its cases are linked one after another.
This is single-linkage clustering in space-time, that is, ST-DBSCAN with
a minimum of one neighbour; \`min_cases\` is applied to the chains
afterwards. With a whole year of cases in an endemic locality, the
chains can join into one large focus; \[mp_active_foci()\] (DBSCAN on
the window of active transmission) separates the foci of the moment.
Only the pairs close in space are searched (spatial index of sf), so the
method scales to tens of thousands of cases.

Unlike \`denhotspots::transmission_chains_map()\`, which draws the links
and tests the space-time interaction of the whole area, this function
groups the linked cases into foci and classifies them.

## See also

\[mp_active_foci()\], \`denhotspots::transmission_chains_map()\`,
\`denhotspots::knox_test()\`

## Author

Felipe Antonio Dzul Manzanilla <felipe.dzul.m@gmail.com>

## Examples

``` r
if (FALSE) { # \dontrun{
x <- subset(denhotspots::sim_dengue, ANO == 2024)
res <- mp_graph_foci(geocoded_dataset = x,
                     cve_edo = "14",
                     locality = c("Guadalajara", "Zapopan",
                                  "Tlaquepaque", "Tonala"),
                     case_status = c(1, 2),
                     spatial_scale = 400,
                     temporal_scale = 21,
                     active_transmission_days = 28,
                     min_cases = 3,
                     buffer_m = 200,
                     map_engine = "mapgl")
res$summary
table(res$foci$focus_status)
} # }
```
