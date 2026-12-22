# read_sinave_dengue

Read the dengue dataset of \[SINAVE\](https://www.sinave.gob.mx/)
(annual txt files from 2016 onwards) and return it in a common format,
whatever the year of the file.

## Usage

``` r
read_sinave_dengue(
  path,
  spatial_resolution = c("country", "state", "municipality"),
  case_status,
  state_code = NULL,
  municipality_code = NULL
)
```

## Arguments

- path:

  is the path of dengue dataset.

- spatial_resolution:

  is the spatial resolution or the administrative level. The values are
  country, state and municipality.

- case_status:

  case status: 1 probable, 2 confirmed and 3 discarded. Use \`2\` for
  confirmed cases and \`c(1, 2)\` for probable plus confirmed cases.

- state_code:

  code of the reporting state (column CVE_EDO_REP), e.g. 19 or "19".

- municipality_code:

  code of the reporting municipality (column CVE_MPO_REP), e.g. 39 or
  "039".

## Value

a data.table object.

## Details

The columns of the SINAVE files change between years. The function reads
only the columns present in the file and adds the missing ones as
\`NA\`. The serotype is harmonised in the column \`SEROTYPE\` (1 to 4 =
DENV1 to DENV4): first value from 1 to 4 in \`RESULTADO_PCR\`
(2016-2017), then \`DENGUE_SER_TRIPLEX\` (2017 onwards), then
\`DENGUE_SER_NS1\` (2020 onwards); other codes are \`NA\`.
\`SEROTYPE_CONFLICT\` is \`TRUE\` when two of these columns give
different serotypes. \`FEC_INI_SIGNOS_SINT\` is returned as a date.

## Author

Felipe Antonio Dzul Manzanilla <felipe.dzul.m@gmail.com>

## Examples

``` r
if (FALSE) { # \dontrun{
# probable plus confirmed cases reported in Nuevo Leon (state 19)
read_sinave_dengue(path = "DENGUE2_.txt",
                    spatial_resolution = "state",
                    state_code = 19,
                    case_status = c(1, 2))
} # }
```
