# Change the look of a diagram

Change the look of a diagram

## Usage

``` r
theme_diagram(
  d,
  name = c("textbook", "modern", "mono", "dark"),
  arrows = c("straight", "curved"),
  ...
)
```

## Arguments

- d:

  A `bayes_diagram`.

- name:

  `"textbook"`, `"modern"`, `"mono"` (black and white, for journals) or
  `"dark"`.

- arrows:

  `"straight"` or `"curved"`.

- ...:

  Individual settings to override, such as `fill`, `stroke`, `ink`,
  `arrow`, `background` (colours) or `size` (symbol size in points).

## Value

The changed diagram.

## Examples

``` r
d <- bayes_diagram(y[i] ~ poisson(lambda), lambda ~ gamma(S, R))
theme_diagram(d, "mono", arrows = "curved")
```
