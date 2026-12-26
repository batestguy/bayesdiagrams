# From JAGS code

Pass a file, or the code itself, to
[`jags_model()`](https://batestguy.github.io/bayesdiagrams/reference/jags_model.md).
JAGS does not need to be installed.

``` r

file <- system.file("examples", "two-coins.txt", package = "bayesdiagrams")
cat(readLines(file), sep = "\n")
#> # Several coins from one mint: each coin's bias comes from a shared distribution.
#> model {
#>   for (c in 1:Ncoins) {
#>     heads[c] ~ dbin(theta[c], flips[c])
#>     theta[c] ~ dbeta(omega * (kappa - 2) + 1, (1 - omega) * (kappa - 2) + 1)
#>   }
#>   omega ~ dbeta(2, 2)
#>   kappa <- kappaMinusTwo + 2
#>   kappaMinusTwo ~ dgamma(0.01, 0.01)
#> }
as_bayes_diagram(jags_model(file))
#> * The beta distribution of `theta[c]` is shown by its mode and concentration.
#> * `kappaMinusTwo` is written as `kappa - 2 ~ ...`.
```

![Coins from one mint, read from JAGS code: the beta distribution is
shown by its mode omega and concentration
kappa.](from-jags_files/figure-html/coins-1.png)

Models made with rjags, runjags or R2jags can be passed straight to
[`as_bayes_diagram()`](https://batestguy.github.io/bayesdiagrams/reference/as_bayes_diagram.md).

## What is tidied up

JAGS code contains details that a reader does not need. The messages
above say what was changed. The rules are:

| Rule | What it does |
|----|----|
| `"precision"` | JAGS describes a normal by its precision, 1/sd². The diagram shows the standard deviation. |
| `"shape"` | Shows a beta or gamma by its mode or mean, but only when the code’s algebra matches exactly. |
| `"shift"` | Folds `kappa <- kappaMinusTwo + 2` into its prior: `kappa - 2 ~ gamma(...)`. |
| `"derived"` | Hides quantities that only report results. |
| `"constants"` | Writes fixed values in place of their names, where possible. |
| `"ordinal"` | Draws an ordinal outcome as a normal distribution cut at thresholds. |
| `"sums"` | Writes `sum(b[1:J] * x[i, 1:J])` as a sum over j. |
| `"names"` | Shortens subscripts such as `sIdx` to `s`. |

They are meant to leave the model itself unchanged, and the package
stops if a rule leaves a random quantity with nothing to act on. That
check cannot catch every mistake, so compare the picture with your code
before you publish it. Turn them all off with `simplify = FALSE`, or
name the ones you want:

``` r

as_bayes_diagram(jags_model(file), simplify = c("precision", "derived"))
```

Two things happen even with `simplify = FALSE`: a formula used as a
parameter gets a name and a line of its own, and `dinterval()` lines,
which only record censoring, are left out. Both are reported.

## Good to know

- The code is only read. Nothing in it is run.
- Every loop is taken to run at least once.
- Numbers that had to be worked out, such as a standard deviation from a
  precision, are rounded to four significant digits.
- If two loops each set part of the same quantity, as in a change-point
  model, give the loops different letters. With the same letter the
  package stops and says so.
- In a series, the arrow from a value to the next one is not drawn. A
  message says so.
- `dinterval()` with limits that are themselves estimated stops with a
  message.
