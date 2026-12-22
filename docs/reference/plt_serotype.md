# Plot the dengue cases by state/mpo and serotype

Plot the dengue cases by state/mpo and serotype

## Usage

``` r
plt_serotype(
  data,
  year,
  scale_serotype,
  x_serotype,
  y_serotype,
  cve_edo = NULL
)
```

## Arguments

- data:

  is the dataset of
  [http://vectores.sinave.gob.mx/](https://fdzul.github.io/densnv/reference/**SINAVE**).

- year:

  is the year of dataset.

- scale_serotype:

  is the scale of the dengue serotype plot.

- x_serotype:

  The x location of the dengue serotype plot. Sea also
  cowplot::draw_plot?.

- y_serotype:

  The y location of the dengue serotype plot. Sea also
  cowplot::draw_plot?.

- cve_edo:

  The id of state, values from 01 to 32.

## Value

a plot of class ggplot.

## See also

[draw_plot](https://wilkelab.org/cowplot/reference/draw_plot.html) and
[ggdraw](https://wilkelab.org/cowplot/reference/ggdraw.html).

## Author

Felipe Antonio Dzul Manzanilla <felipe.dzul.m@gmail.com>

## Examples

``` r
1+1
#> [1] 2
```
