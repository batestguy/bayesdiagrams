# Drawing a model by hand

Write each line of the model as you would on paper. Use `~` for “is
distributed as” and `<-` for “equals”.

``` r

d <- bayes_diagram(
  y[i]    ~ student_t(nu, mu[i], sigma),
  mu[i]  <- beta[0] + beta[1] * x[i],
  beta[0] ~ normal(M[0], S[0]),
  beta[1] ~ normal(M[1], S[1]),
  sigma   ~ uniform(L, H),
  nu      ~ exponential(K)
)
d
```

![Robust regression drawn as a diagram: four priors at the top feed the
straight-line formula and the t distribution of the
data.](by-hand_files/figure-html/regression-1.png)

## How to read it

- Each picture is a distribution. Its parameters sit where they act: the
  mean over the centre, the spread beside the curve.
- Each arrow lands on the symbol it informs. `~` beside an arrow means
  “is distributed as”; `=` means “equals”.
- `… i` means the arrow is repeated for every `i`.
- The curve shows the *family*. `normal(0, 1)` and `normal(0, 100)` have
  the same picture; the numbers tell them apart.

## Subscripts

A single lower-case letter, such as the `i` in `y[i]`, is taken to
repeat. Anything else, such as `omega` in `A[omega]`, is just a label.
If a letter is a label, say which subscripts repeat:

``` r

bayes_diagram(
  y[i]     ~ normal(mu[i], sigma),
  mu[i]   <- a[s[i]] + b[s[i]] * x[i],
  a[s]     ~ normal(mu[a], sigma[a]),
  b[s]     ~ normal(mu[b], sigma[b]),
  mu[a]    ~ normal(0, 10),
  sigma[a] ~ half_cauchy(5),
  mu[b]    ~ normal(0, 10),
  sigma[b] ~ half_cauchy(5),
  sigma    ~ half_t(3, 10),
  index = c("i", "s")
)
```

![A model whose intercepts and slopes vary by subject, with a prior on
each group mean and spread.](by-hand_files/figure-html/varying-1.png)

## Shapes, shifts and limits

A beta distribution can be given by its mode and concentration, a prior
can be placed on a shifted quantity, and `lower` or `upper` cuts a
distribution off.

``` r

bayes_diagram(
  y[i | s]  ~ bernoulli(theta[s]),
  theta[s]  ~ beta(mode = omega, concentration = kappa),
  omega     ~ beta(A[omega], B[omega]),
  kappa - 2 ~ gamma(S[kappa], R[kappa])
)
```

![Coins from one mint: a beta distribution with mode omega and
concentration kappa gives each coin its
bias.](by-hand_files/figure-html/coins-1.png)

[`distributions()`](https://batestguy.github.io/bayesdiagrams/reference/distributions.md)
lists every distribution available, and
[`register_distribution()`](https://batestguy.github.io/bayesdiagrams/reference/register_distribution.md)
adds your own.

## Adjusting and saving

``` r

d |>
  move_node("sigma", dx = 0.4) |>
  theme_diagram("mono")
```

![The regression diagram in black and white with the uniform prior moved
to the right.](by-hand_files/figure-html/adjust-1.png)

``` r

save_diagram(d, "model.pdf")            # or .svg, .png
save_diagram(d, "model.png", width = 6) # 6 inches wide
```

[`alt_text()`](https://batestguy.github.io/bayesdiagrams/reference/alt_text.md)
describes the diagram in words, for screen readers:

``` r

alt_text(d)
#> [1] "Diagram of a Bayesian model. For each i, y i has a t distribution with degrees of freedom nu, mean mu i and scale sigma. For each i, mu i equals beta 0 plus beta 1 times x i. beta 0 has a normal distribution with mean M 0 and scale S 0. beta 1 has a normal distribution with mean M 1 and scale S 1. sigma has a uniform distribution with lower limit L and upper limit H. nu has an exponential distribution with rate K."
```
