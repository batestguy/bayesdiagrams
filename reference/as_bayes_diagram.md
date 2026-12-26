# Draw an existing model

Turns a model you already have into a diagram: JAGS code, or a model
from rjags, runjags, R2jags, brms or rstanarm.

## Usage

``` r
# S3 method for class 'brmsformula'
as_bayes_diagram(
  x,
  data,
  family = stats::gaussian(),
  prior = NULL,
  quiet = FALSE,
  ...
)

as_bayes_diagram(x, ...)

# S3 method for class 'jags_model'
as_bayes_diagram(x, simplify = TRUE, quiet = FALSE, ...)
```

## Arguments

- x:

  The model. JAGS code goes through
  [`jags_model()`](https://batestguy.github.io/bayesdiagrams/reference/jags_model.md)
  first. For brms, either a fitted model or a formula together with
  `data`.

- data, family, prior:

  For a brms formula: the same arguments you would give to
  [`brms::brm()`](https://paulbuerkner.com/brms/reference/brm.html).
  Nothing is fitted.

- quiet:

  If `TRUE`, do not report what was changed or left out.

- ...:

  Passed to methods.

- simplify:

  For JAGS: rewrite computational details the way a person would write
  them. `TRUE` for all, `FALSE` for none, or any of `"precision"` (show
  standard deviations, not precisions), `"shape"` (show beta and gamma
  by mode or mean when the code computes their parameters from one),
  `"shift"` (fold `kappa <- kappaMinusTwo + 2` into its prior),
  `"sums"`, `"ordinal"`, `"constants"`, `"derived"` (hide quantities
  that only report results) and `"names"` (`sIdx` becomes `s`).

## Value

A `bayes_diagram`. The changes and omissions it reports are also kept in
its `notes`.

## Details

The aim is that anything that cannot be drawn faithfully stops with a
message naming it, and anything changed or left out is reported. The
model code is only read, never run, and every loop is taken to run at
least once. Numbers that had to be worked out, such as a standard
deviation from a precision, are rounded to four significant digits. Two
JAGS changes happen even with `simplify = FALSE`: a formula used as a
parameter gets a name and a line of its own, and `dinterval()` lines are
left out. Check the diagram against the model before publishing it.

## Examples

``` r
f <- system.file("examples", "robust-regression.txt", package = "bayesdiagrams")
as_bayes_diagram(jags_model(f))
#> * JAGS gives normal and t distributions a precision; the diagram shows the standard deviation or scale instead.
```
