skip_if_not_installed("brms")
skip_on_cran()

d <- local({ set.seed(1); data.frame(y = rnorm(40), x = rnorm(40), z = rnorm(40), g = gl(8, 5), f = gl(2, 20, labels = c("ctl", "trt")),
                                     n = rpois(40, 3), k = 10L, o = ordered(rep(1:4, 10)), a1 = rnorm(40), a2 = rnorm(40), a3 = rnorm(40), a4 = rnorm(40)) })
br <- function(f, ...) suppressMessages(as_bayes_diagram(f, data = d, quiet = TRUE, ...))

test_that("brms robust regression matches the typed model", {
  p <- c(brms::prior_string("normal(0, 10)", class = "b"), brms::prior_string("normal(0, 100)", class = "Intercept"),
         brms::prior_string("uniform(0, 50)", class = "sigma", lb = 0, ub = 50), brms::prior_string("exponential(0.0333)", class = "nu"))
  b <- br(brms::bf(y ~ x), family = brms::student(), prior = p)
  h <- bayes_diagram(y[i] ~ student_t(nu, mu[i], sigma), mu[i] <- beta[0] + beta[x] * x[i], beta[0] ~ normal(0, 100),
                     beta[x] ~ normal(0, 10), sigma ~ uniform(0, 50), nu ~ exponential(0.0333))
  expect_identical(arrows(b), arrows(h))
  expect_identical(dists(b)[sort(names(dists(b)))], dists(h)[sort(names(dists(h)))])
  expect_equal(b$nodes$sigma$params, list(low = 0, high = 50))
  expect_equal(b$nodes$nu$bounds, list(lower = 1)) # brms's own limit
  expect_identical(problems(b), character())
})

test_that("a prior for one coefficient beats the prior for its class", {
  p <- c(brms::prior_string("normal(0, 5)", class = "b"), brms::prior_string("normal(1, 2)", class = "b", coef = "x"))
  b <- br(brms::bf(y ~ x + z), prior = p)
  expect_equal(b$nodes[["beta[x]"]]$params, list(mean = 1, sd = 2))
  expect_equal(b$nodes[["beta[z]"]]$params, list(mean = 0, sd = 5))
  expect_identical(br(brms::bf(y ~ x))$nodes[["beta[x]"]]$dist, "flat")
})

test_that("group effects, and formulas for sigma, are drawn", {
  b <- br(brms::bf(y ~ x + (1 + x | g)))
  expect_true(all(c("R -> Sigma:rhs:R", "tau[k] -> Sigma:rhs:tau", "Sigma -> u[.all, g]:cov:Sigma") %in% arrows(b)))
  expect_identical(problems(b), character())
  b <- br(brms::bf(y ~ x + (1 | g)))
  expect_true("tau[0] -> u[0, g]:sd:tau[0]" %in% arrows(b))
  b <- br(brms::bf(y ~ f, sigma ~ f))
  expect_true("sigma[i] -> y[i]:sd:sigma[i]" %in% arrows(b))
  expect_identical(unname(dists(br(brms::bf(o ~ x), family = brms::cumulative("probit")))["o[i]"]), "ordinal")
})

test_that("many alike coefficients are drawn once, and named in a note", {
  b <- br(brms::bf(y ~ a1 + a2 + a3 + a4))
  expect_true("beta[k]" %in% names(b$nodes))
  expect_match(b$notes, "`a1`, `a2`, `a3`, `a4`", all = FALSE)
})

test_that("unsupported brms models stop and name the culprit", {
  expect_error(br(brms::bf(y ~ s(x))), "smooth")
  expect_error(br(brms::bf(y ~ gp(x))), "Gaussian process")
  expect_error(br(brms::bf(y ~ mo(o))), "monotonic")
  expect_error(br(brms::bf(n ~ x), family = brms::zero_inflated_poisson()), "zero_inflated_poisson")
  expect_error(br(brms::bf(y ~ x), prior = brms::prior_string("horseshoe(1)", class = "b")), "horseshoe")
  expect_error(br(brms::bf(y ~ a * exp(x), a ~ 1, nl = TRUE), prior = brms::prior_string("normal(0, 1)", nlpar = "a")), "Non-linear")
  expect_error(br(brms::bf(y ~ x + (1 | gr(g, by = f)))), "`by`")
})

test_that("a column named like a parameter is kept apart from it", {
  dd <- transform(d, sigma = x, tau = z, R = a1)
  bb <- function(f) suppressMessages(as_bayes_diagram(f, data = dd, quiet = TRUE))
  b <- bb(brms::bf(y ~ sigma))
  expect_identical(grep("^sigma", arrows(b), value = TRUE), "sigma_par -> y[i]:sd:sigma_par")
  expect_true("beta[sigma] -> mu[i]:rhs:beta[sigma]" %in% arrows(b))
  expect_match(b$notes, "column called `sigma`", all = FALSE)
  expect_match(expr_key(b$nodes[["mu[i]"]]$rhs), "* sigma[i]", fixed = TRUE)
  expect_identical(grep("^tau", arrows(bb(brms::bf(y ~ tau + (1 | g)))), value = TRUE), "tau_par[0] -> u[0, g]:sd:tau_par[0]")
  expect_identical(grep("^R", arrows(bb(brms::bf(y ~ R + (1 + x | g)))), value = TRUE), "R_par -> Sigma:rhs:R_par")
})

test_that("brms settings that change the model are drawn or refused", {
  pr <- function(...) brms::prior_string(...)
  b <- br(brms::bf(log(k) ~ x))
  expect_identical(b$nodes[["k[i]"]]$shown, quote(log(k[i])))
  expect_error(br(brms::bf(y ~ x, decomp = "QR")), "QR")
  expect_error(br(brms::bf(o ~ x), family = brms::cumulative(threshold = "equidistant")), "equidistant")
  expect_error(br(brms::bf(o ~ x), family = brms::cumulative(threshold = "sum_to_zero")), "sum_to_zero")
  expect_equal(br(brms::bf(o ~ x, disc = 2), family = brms::cumulative())$nodes[["o[i]"]]$params$sd, 0.5)
  expect_equal(br(brms::bf(y ~ x), prior = pr("pareto(1, 2)", class = "sigma", lb = 1))$nodes$sigma$params, list(shape = 2, low = 1))
  expect_error(br(brms::bf(y ~ x), prior = pr("target += normal_lpdf(b[1] | 0, 1)", check = FALSE)), "not supported")
  expect_error(br(brms::bf(y ~ x), nonsense = 1), "Unknown argument")
  expect_equal(br(brms::bf(y ~ x), prior = pr("normal(12345.6, 1)", class = "Intercept"))$nodes[["beta[0]"]]$params$mean, 12345.6)
})

test_that("uncorrelated effects each feed their own term, and columns i and k are safe", {
  dat <- data.frame(y = c(1, 3, 2, 5), x = c(0, 1, 0, 2), i = c(2, 1, 4, 3), g = c("a", "b", "a", "b"))
  b <- as_bayes_diagram(brms::bf(y ~ x + (x || g)), data = dat, quiet = TRUE)
  expect_identical(grep("^u", arrows(b), value = TRUE), c("u[0, g] -> mu[i]:rhs:u[0, g[i]]", "u[x, g] -> mu[i]:rhs:u[x, g[i]]"))
  b <- as_bayes_diagram(brms::bf(y ~ i), data = dat, quiet = TRUE)
  expect_identical(expr_key(b$nodes[["mu[n]"]]$rhs), "beta[0] + beta[i] * i[n]")
  expect_match(b$notes, "column called `i`", all = FALSE)
})
