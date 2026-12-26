skip_if_not_installed("rstanarm")
skip_on_cran()

d <- local({ set.seed(1); data.frame(y = rnorm(40), x = rnorm(40, 5, 3), g = gl(8, 5), b = rep(0:1, 20)) })
fit <- function(e) suppressWarnings(suppressMessages(e)) # a few draws are enough: only the priors are read

test_that("rstanarm priors use the adjusted scales", {
  m <- fit(rstanarm::stan_glm(y ~ x, data = d, chains = 1, iter = 40, refresh = 0))
  s <- as_bayes_diagram(m, quiet = TRUE)
  p <- rstanarm::prior_summary(m)
  expect_equal(s$nodes[["beta[x]"]]$params$sd, signif(as.numeric(p$prior$adjusted_scale), 4))
  expect_equal(s$nodes$sigma$params$rate, signif(1 / p$prior_aux$adjusted_scale, 4))
  h <- bayes_diagram(y[i] ~ normal(mu[i], sigma), mu[i] <- beta[0] + beta[x] * x[i], beta[0] ~ normal(0, 1),
                     beta[x] ~ normal(0, 1), sigma ~ exponential(1))
  expect_identical(arrows(s), arrows(h))
})

test_that("group effects are scaled by sigma, as in rstanarm's own code", {
  m <- fit(rstanarm::stan_glmer(y ~ x + (1 | g), data = d, chains = 1, iter = 40, refresh = 0))
  s <- as_bayes_diagram(m, quiet = TRUE)
  expect_true(all(c("sigma -> u[0, g]:sd:sigma", "tau[0] -> u[0, g]:sd:tau[0]") %in% arrows(s)))
  expect_identical(problems(s), character())
})

test_that("unsupported rstanarm models stop", {
  m <- fit(rstanarm::stan_glm(y ~ x, data = d, prior = rstanarm::hs(), chains = 1, iter = 40, refresh = 0))
  expect_error(as_bayes_diagram(m), "`hs`")
})

test_that("weights, proportions and transformed outcomes are not passed over", {
  d$w <- rep(2:3, 20); d$n <- 10; d$p <- rep(c(0.2, 0.7), 20); d$yy <- exp(d$y); d$sigma <- d$x
  g <- function(...) {
    e <- substitute(rstanarm::stan_glm(..., chains = 1, iter = 40, refresh = 0)) # rstanarm looks the arguments up by name
    as_bayes_diagram(fit(eval(e, parent.frame())), quiet = TRUE)
  }
  expect_match(g(y ~ x, data = d, weights = w)$notes, "weights are not drawn", all = FALSE)
  b <- g(b ~ x, data = d, weights = w, family = binomial())
  expect_identical(b$nodes[["b[i]"]]$dist, "bernoulli")
  expect_match(b$notes, "weights are not drawn", all = FALSE)
  b <- g(p ~ x, data = d, weights = n, family = binomial())
  expect_identical(b$nodes[["p[i]"]]$shown, quote(n[i] * p[i])) # the count is binomial, not the proportion
  expect_identical(b$nodes[["p[i]"]]$params$size, quote(n[i]))
  expect_identical(g(log(yy) ~ x, data = d)$nodes[["yy[i]"]]$shown, quote(log(yy[i])))
  b <- g(y ~ sigma, data = d)
  expect_identical(grep("^sigma", arrows(b), value = TRUE), "sigma_par -> y[i]:sd:sigma_par")
})

test_that("other objects are refused", expect_error(as_bayes_diagram(lm(y ~ x, d)), "Cannot draw"))
