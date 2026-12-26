# JAGS model code

Marks text, or the contents of a file, as a JAGS model so that
[`as_bayes_diagram()`](https://batestguy.github.io/bayesdiagrams/reference/as_bayes_diagram.md)
can draw it. JAGS itself is not needed.

## Usage

``` r
jags_model(x)
```

## Arguments

- x:

  A file name, or the model code as text.

## Value

An object to pass to
[`as_bayes_diagram()`](https://batestguy.github.io/bayesdiagrams/reference/as_bayes_diagram.md).

## Examples

``` r
m <- jags_model("model {
  for (i in 1:N) { y[i] ~ dnorm(mu, 1 / sigma^2) }
  mu ~ dnorm(0, 1 / 100^2)
  sigma ~ dunif(0, 100)
}")
as_bayes_diagram(m)
#> * JAGS gives normal and t distributions a precision; the diagram shows the standard deviation or scale instead.
```
