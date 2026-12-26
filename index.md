# bayesdiagrams

Diagrams of Bayesian models in the style of John Kruschke’s *Doing
Bayesian Data Analysis*. Every prior and likelihood is a small picture
of its distribution, and every arrow points at the parameter it informs.

``` r

library(bayesdiagrams)

bayes_diagram(
  y[i]    ~ student_t(nu, mu[i], sigma),
  mu[i]  <- beta[0] + beta[1] * x[i],
  beta[0] ~ normal(M[0], S[0]),
  beta[1] ~ normal(M[1], S[1]),
  sigma   ~ uniform(L, H),
  nu      ~ exponential(K)
)
```

![Robust regression: priors for nu, beta 0, beta 1 and sigma at the top;
arrows run down to the formula for the mean and to the t distribution of
the data y.](reference/figures/README-regression-1.png)

## Installation

``` r

# install.packages("pak")
pak::pak("batestguy/bayesdiagrams")
```

## From a model you already have

``` r

as_bayes_diagram(jags_model("model.txt"))                    # JAGS code
as_bayes_diagram(fit)                                        # brms, rstanarm, rjags, runjags
as_bayes_diagram(brms::bf(y ~ x + (1 | g)), data = d)        # brms, before fitting
```

``` r

as_bayes_diagram(jags_model(system.file("examples", "two-coins.txt", package = "bayesdiagrams")))
```

![Coins from one mint, read from JAGS
code.](reference/figures/README-jags-1.png)

Computational details are tidied the way a person would, such as showing
standard deviations instead of precisions. Changes are reported in a
message, and most can be switched off.

## Four looks, two kinds of arrow

![One model in four themes: textbook blue, modern orange with curved
arrows, black and white, and
dark.](reference/figures/README-themes-1.png)

``` r

d |> move_node("sigma", dx = 1) |> relabel("mu", "eta") |> theme_diagram("mono")
save_diagram(d, "figure.pdf")   # also svg and png
alt_text(d)                     # the diagram in words, for screen readers
```

## What it does not do

- **Curves show the family, not your prior.** `normal(0, 1)` and
  `normal(0, 100)` have the same picture.
- **Raw Stan code is not read.** For brms, smooths, Gaussian processes,
  mixtures and several other features stop with a message naming the
  term.
- **Very crowded models** may need a nudge with
  [`move_node()`](https://batestguy.github.io/bayesdiagrams/reference/move_node.md).
- **Text in saved files is drawn as shapes.** Files look the same
  everywhere, but their text cannot be selected or searched. Use
  [`alt_text()`](https://batestguy.github.io/bayesdiagrams/reference/alt_text.md)
  for a readable description.
- **A diagram is not a check of the model.** It shows what the code
  says, right or wrong. The package aims to draw a model faithfully or
  stop, but it is new: compare the diagram with your model before you
  publish it.

## Credit

The diagrams follow the style of Kruschke, J. K. (2015), *Doing Bayesian
Data Analysis* (2nd ed.). This package is independent of the book and
its author, and contains none of its files. Symbols are set in [STIX
Two](https://www.stixfonts.org), under the SIL Open Font License.
