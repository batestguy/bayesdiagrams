# Draw a Bayesian model from typed formulas

Write each line of the model as you would on paper: `~` for "is
distributed as" and `<-` for "equals". Layout, arrows and labels are
worked out for you.

## Usage

``` r
bayes_diagram(..., index = NULL, quiet = FALSE)
```

## Arguments

- ...:

  Model lines, such as `y[i] ~ normal(mu[i], sigma)` or
  `mu[i] <- beta[0] + beta[1] * x[i]`. The left-hand side may be
  transformed, as in `kappa - 2 ~ gamma(S, R)`. Give `lower` or `upper`
  to truncate, as in `normal(0, S, lower = 0)`. See
  [`distributions()`](https://batestguy.github.io/bayesdiagrams/reference/distributions.md)
  for the names available.

- index:

  Names of the subscripts that repeat, such as `c("i", "s")`. By default
  every single lower-case letter used as a subscript.

- quiet:

  If `TRUE`, do not report automatic changes.

## Value

A `bayes_diagram`. Printing or plotting it draws the picture.

## See also

[`as_bayes_diagram()`](https://batestguy.github.io/bayesdiagrams/reference/as_bayes_diagram.md)
for existing models,
[`save_diagram()`](https://batestguy.github.io/bayesdiagrams/reference/save_diagram.md),
[`move_node()`](https://batestguy.github.io/bayesdiagrams/reference/move_node.md),
[`theme_diagram()`](https://batestguy.github.io/bayesdiagrams/reference/theme_diagram.md),
[`alt_text()`](https://batestguy.github.io/bayesdiagrams/reference/alt_text.md).

## Examples

``` r
d <- bayes_diagram(
  y[i]    ~ normal(mu[i], sigma),
  mu[i]  <- beta[0] + beta[1] * x[i],
  beta[0] ~ normal(M[0], S[0]),
  beta[1] ~ normal(M[1], S[1]),
  sigma   ~ uniform(L, H)
)
plot(d)
```
