# A diagram as a grid object

For placing a diagram inside another figure, for example with patchwork,
cowplot or grid viewports. It scales to fit wherever it is drawn.

## Usage

``` r
diagram_grob(d, max_scale = 1.6)
```

## Arguments

- d:

  A `bayes_diagram`.

- max_scale:

  Largest enlargement allowed.

## Value

A grid grob.

## Examples

``` r
d <- bayes_diagram(y[i] ~ poisson(lambda), lambda ~ gamma(S, R))
grid::grid.newpage()
grid::grid.draw(diagram_grob(d))
```
