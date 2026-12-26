# Describe a diagram in words

Describe a diagram in words

## Usage

``` r
alt_text(d)
```

## Arguments

- d:

  A `bayes_diagram`.

## Value

One string, for use as alternative text for screen readers.

## Examples

``` r
alt_text(bayes_diagram(y[i] ~ poisson(lambda), lambda ~ gamma(S, R)))
#> [1] "Diagram of a Bayesian model. For each i, y i has a Poisson distribution with rate lambda. lambda has a gamma distribution with shape S and rate R."
```
