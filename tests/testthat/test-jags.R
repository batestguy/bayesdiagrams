test_that("JAGS regression matches the same model typed by hand", {
  j <- as_bayes_diagram(jags_model(system.file("examples", "robust-regression.txt", package = "bayesdiagrams")), quiet = TRUE)
  h <- bayes_diagram(y[i] ~ student_t(nu, mu[i], sigma), mu[i] <- beta0 + beta1 * x[i],
                     beta0 ~ normal(0, 100), beta1 ~ normal(0, 10), sigma ~ uniform(0, 50), nu ~ exponential(1 / 30))
  expect_identical(arrows(j), arrows(h))
  expect_identical(dists(j)[sort(names(dists(j)))], dists(h)[sort(names(dists(h)))])
  expect_equal(j$nodes$beta0$params, list(mean = 0, sd = 100))
})

test_that("precision becomes a standard deviation, checked by number", {
  for (e in expression(1 / s^2, 1 / (s * s), s^-2, pow(s, -2), 1 / pow(s, 2), 1 / v, t, 1 / (w * s)^2, 4 / s^2)) {
    env <- list(s = 1.7, v = 2.3, t = 0.4, w = 0.6, pow = function(a, b) a^b)
    expect_equal(eval(width_from_precision(e), env), 1 / sqrt(eval(e, env)), info = deparse(e))
  }
  expect_identical(width_from_precision(quote(1 / s^2)), quote(s))
  expect_equal(width_from_precision(1e-6), 1000)
})

test_that("a precision defined on its own line is followed", {
  d <- jags("model { for (i in 1:N) { y[i] ~ dnorm(mu, tau) } mu ~ dnorm(0, 0.01) tau <- pow(sigma, -2) sigma ~ dunif(0, 10) }")
  expect_true("sigma -> y[i]:sd:sigma" %in% arrows(d))
  expect_false("tau" %in% names(d$nodes))
  d <- jags("model { for (i in 1:N) { y[i] ~ dnorm(mu, tau) } mu ~ dnorm(0, 0.01) tau ~ dgamma(1, 1) sigma <- 1 / sqrt(tau) }")
  expect_true("tau -> y[i]:sd:tau" %in% arrows(d))
  expect_identical(d$nodes[["y[i]"]]$params$sd, quote(1 / sqrt(tau)))
})

test_that("beta and gamma are shown by mode only when the algebra agrees", {
  code <- function(b) sprintf("model { for (s in 1:N) { z[s] ~ dbin(theta[s], n[s])
    theta[s] ~ dbeta(omega * (kappa - 2) + 1, %s) } omega ~ dbeta(1, 1) kappa <- k2 + 2 k2 ~ dgamma(0.01, 0.01) }", b)
  d <- jags(code("(1 - omega) * (kappa - 2) + 1"))
  expect_identical(d$nodes[["theta[s]"]]$dist, "beta_mode")
  expect_identical(d$nodes$kappa$shown, quote(kappa - 2))
  expect_identical(jags(code("(1 - omega) * (kappa - 2) + 2"))$nodes[["theta[s]"]]$dist, "beta")
  g <- jags("model { y ~ dgamma(m^2 / s^2, m / s^2) m ~ dunif(0, 9) s ~ dunif(0, 9) }")
  expect_identical(g$nodes$y$dist, "gamma_mean")
})

test_that("truncation is read", {
  d <- jags("model { a ~ dnorm(0, 1 / 4) T(0, ) b ~ dnorm(m, 1)T(0, 5) m ~ dt(0, 1, 1) I(0,) }")
  expect_identical(unname(dists(d)[c("a", "b", "m")]), c("half_normal", "normal", "half_cauchy"))
  expect_equal(d$nodes$b$bounds, list(lower = 0, upper = 5))
})

test_that("ordinal models become one normal cut at thresholds", {
  d <- jags("model { for (i in 1:N) { y[i] ~ dcat(pr[i, 1:K])
    pr[i, 1] <- pnorm(th[1], mu, 1 / s^2)
    for (k in 2:(K - 1)) { pr[i, k] <- pnorm(th[k], mu, 1 / s^2) - pnorm(th[k - 1], mu, 1 / s^2) }
    pr[i, K] <- 1 - pnorm(th[K - 1], mu, 1 / s^2) }
    mu ~ dnorm(0, 1) s ~ dunif(0, 9) for (k in 2:(K - 2)) { th[k] ~ dnorm(k + 0.5, 1) } }")
  expect_identical(d$nodes[["y[i]"]]$dist, "ordinal")
  expect_true(all(c("mu -> y[i]:mean:mu", "s -> y[i]:sd:s", "th[k] -> y[i]:cutpoints:th") %in% arrows(d)))
})

test_that("an outcome never loses its link when slices are tidied", {
  d <- jags("model { for (i in 1:N) { y[i] ~ dcat(mu[1:3, i])
    mu[1, i] <- p[1, i]
    mu[2, i] <- p[2, i] * (1 - p[1, i])
    mu[3, i] <- (1 - p[2, i]) * (1 - p[1, i])
    for (r in 1:2) { p[r, i] <- ilogit(b0[r] + sum(b[r, 1:J] * x[i, 1:J])) } }
    for (r in 1:2) { b0[r] ~ dnorm(0, 1) for (j in 1:J) { b[r, j] ~ dnorm(0, 1) } } }")
  expect_identical(sum(vapply(d$edges, function(e) e$to == "y[i]", TRUE)), 3L)
  expect_identical(sum(vapply(d$nodes, function(n) n$type == "var", TRUE)), 1L)
  expect_identical(problems(d), character())
})

test_that("what is left out is reported", {
  code <- "data { zx <- x } model { for (i in 1:N) { y[i] ~ dnorm(m, 1) c[i] ~ dinterval(y[i], t[i, ]) } m ~ dnorm(0, 1) out <- m * 2 }"
  d <- jags(code)
  expect_match(d$notes, "data block", all = FALSE)
  expect_match(d$notes, "Censoring", all = FALSE)
  expect_match(d$notes, "`out`", all = FALSE)
  expect_message(as_bayes_diagram(jags_model(code)), "`out`")
  expect_true("out" %in% names(jags(code, simplify = "precision")$nodes))
})

test_that("a selector gets one arrow to each picture it affects", {
  d <- jags("model { y ~ dbern(theta) theta ~ dbeta(a[m], b[m]) m ~ dcat(p[]) a[1] <- 1 a[2] <- 5 b[1] <- 1 b[2] <- 9 p[1] <- .5 p[2] <- .5 }")
  expect_identical(grep("^m", arrows(d), value = TRUE), "m -> theta:a:a[m]")
  expect_match(d$notes, "chooses", all = FALSE)
})

test_that("unsupported JAGS code stops and names the culprit", {
  expect_error(jags("model { y ~ dhyper(a, b, c, d) }"), "dhyper")
  expect_error(jags("model { y ~ dnorm(0) }"), "needs 2")
  expect_error(jags("y ~ dnorm(0, 1)\n"), "No `model")
  expect_error(jags("model { y ~ dnorm(0, 1) "), "closing brace")
  expect_error(jags("model { y ~ dnorm(0, 1) }", simplify = "magic"), "Unknown simplification")
  expect_error(jags_model("no-such-file.txt"), "no file")
})

test_that("models from rjags and runjags are read", {
  skip_on_cran()
  code <- "model { for (i in 1:N) { y[i] ~ dnorm(mu, 1 / s^2) } mu ~ dnorm(0, 0.01) s ~ dunif(0, 10) }"
  want <- arrows(jags(code))
  data <- list(y = c(1.1, 0.4, 2.2), N = 3)
  skip_if_not_installed("rjags")
  m <- rjags::jags.model(textConnection(code), data = data, quiet = TRUE)
  expect_identical(arrows(as_bayes_diagram(m, quiet = TRUE)), want)
  skip_if_not_installed("runjags")
  r <- suppressWarnings(suppressMessages(runjags::run.jags(code, data = data, monitor = "mu", n.chains = 2, burnin = 100, sample = 100,
                                                           adapt = 100, silent.jags = TRUE, summarise = FALSE)))
  expect_identical(arrows(as_bayes_diagram(r, quiet = TRUE)), want)
})

test_that("Stan code is named as such", {
  expect_error(as_bayes_diagram(jags_model("data { real y; } parameters { real mu; } model { y ~ normal(mu, 1); }")), "Stan code")
  # the word in a comment is not
  expect_length(jags("model { /* the parameters {a, b} */ y ~ dnorm(mu, 1) # parameters {\n mu ~ dnorm(0, 1) }")$nodes, 3)
})
