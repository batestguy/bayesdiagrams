# Add a distribution of your own

Add a distribution of your own

## Usage

``` r
register_distribution(
  name,
  density,
  range,
  parameters,
  label = name,
  discrete = FALSE
)
```

## Arguments

- name:

  Name to type in a model line. Built-in names cannot be replaced.

- density:

  Function giving the height of the curve. For a discrete distribution,
  its probabilities at the whole numbers in `range`.

- range:

  Two numbers: where the picture starts and stops.

- parameters:

  Named character vector: each parameter, and where its symbol goes:
  `"top"`, `"left"` or `"right"`.

- label:

  Text under the picture.

- discrete:

  Draw bars instead of a curve?

## Value

The name, invisibly. The addition lasts for the session.

## Examples

``` r
register_distribution("gumbel", function(x) exp(-x - exp(-x)), c(-2, 6),
                      c(mean = "top", sd = "right"), label = "Gumbel")
bayes_diagram(y[i] ~ gumbel(mu, s), mu ~ normal(0, 10), s ~ exponential(1))
```
