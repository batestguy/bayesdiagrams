# From brms and rstanarm

## brms

Pass a fitted model. Or, before fitting anything, pass a formula, the
data and your priors; this shows the default priors you have not set.

``` r

library(brms)
#> Loading required package: Rcpp
#> Loading 'brms' package (version 2.24.1). Useful instructions
#> can be found by typing help('brms'). A more detailed introduction
#> to the package is available through vignette('brms_overview').
#> 
#> Attaching package: 'brms'
#> The following object is masked from 'package:stats':
#> 
#>     ar
as_bayes_diagram(
  bf(Reaction ~ Days + (1 | Subject)),
  data = lme4::sleepstudy,
  prior = prior(normal(0, 50), class = b)
)
#> * brms sets the intercept's prior for predictors that have been centred at their means.
```

![A brms model of sleep reaction times with intercepts and slopes that
vary by subject.](from-brms-rstanarm_files/figure-html/brms-1.png)

A distribution labelled “flat” is brms’s improper default: every value
is equally likely beforehand. It is often a sign that a prior is still
missing.

## rstanarm

rstanarm rescales its default priors to fit the data. The diagram shows
the scales that were really used.

``` r

fit <- rstanarm::stan_glm(mpg ~ wt, data = mtcars, chains = 1, iter = 200, refresh = 0)
as_bayes_diagram(fit)
```

![An rstanarm straight-line regression with its adjusted prior
scales.](from-brms-rstanarm_files/figure-html/rstanarm-1.png)

## What is not supported

These stop with a message rather than draw something misleading.

- **brms:** smooth terms, Gaussian processes, monotonic and
  measurement-error terms, autocorrelation, non-linear formulas, several
  outcomes, mixtures, zero-inflated and hurdle families, equidistant or
  sum-to-zero thresholds, `decomp = "QR"`,
  [`constant()`](https://paulbuerkner.com/brms/reference/constant.html)
  priors, and special priors such as the horseshoe.
- **rstanarm:** anything other than `stan_glm()`, `stan_glmer()` and
  their close relatives, and special priors such as `hs()` or `R2()`.
- **Raw Stan code** is not read at all.

These are drawn with something left out, and a message says so:
observation weights, censoring, and offsets in rstanarm.

If a column of your data has the same name as a parameter, such as
`sigma`, the parameter is written `sigma_par`.
