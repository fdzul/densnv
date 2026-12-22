# The mp_heatmap_edo function generates a heatmap by state.

The mp_heatmap_edo function generates a heatmap by state.

## Usage

``` r
mp_heatmap_edo(cve_edo, geocoded_dataset, week, kernel, alpha, palette)
```

## Arguments

- cve_edo:

  is a string of the state id.

- geocoded_dataset:

  is geocoded dataset.

- week:

  It is epidemiological week.

- kernel:

  It is kernel density for select the blocks.

- alpha:

  is a numerical parameter that controls the transparency of the
  heatmap. Values range from 0 to 1, where 0 is completely transparent
  and 1 does not make the heat map transparent.

- palette:

  is the palette for kde. example palette = viridis::turbo.

## Value

ggplot object

## Author

Felipe Antonio Dzul Manzanilla <felipe.dzul.m@gmail.com>

## Examples

``` r
1+1
#> [1] 2
```
