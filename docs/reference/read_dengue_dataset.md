# read_dengue_dataset

Read the dengue dataset of \[SINAVE\](https://www.sinave.gob.mx/)

## Usage

``` r
read_dengue_dataset(
  path,
  spatial_resolution,
  case_status,
  des_edo_res = NULL,
  des_mpo_res = NULL,
  ...
)
```

## Arguments

- path:

  is the path of dengue dataset.

- spatial_resolution:

  is the spatial resolution or the administrative level. The values are
  country, state and municipality.

- case_status:

  case status (SINAVE \`ESTATUS_CASO\`): 1 probable, 2 confirmado, 3
  descartado.

- des_edo_res:

  is a string for define the state in uppercase.

- des_mpo_res:

  is a string for define the municipality in uppercase.

- ...:

  deprecated argument names, still accepted: \`status_caso\` (now
  \`case_status\`).

## Value

a data.table object.

## Author

Felipe Antonio Dzul Manzanilla <felipe.dzul.m@gmail.com>

## Examples

``` r
if (FALSE) { # \dontrun{
read_dengue_dataset(path = "DENGUE2_.txt",
                    spatial_resolution = "state",
                    des_edo_res = "NUEVO LEON",
                    case_status = c(1, 2))
} # }
```
