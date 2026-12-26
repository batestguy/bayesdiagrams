test_that("robust regression has the arrows drawn by hand on paper", {
  expect_identical(arrows(regression()), sort(c(
    "beta[0] -> mu[i]:rhs:beta[0]", "beta[1] -> mu[i]:rhs:beta[1]", "mu[i] -> y[i]:mean:mu[i]",
    "nu -> y[i]:df:nu", "sigma -> y[i]:sd:sigma", "y[i] -> leaf:y[i]:var:y[i]")))
})

test_that("a label that shares a parameter's name is not a link", {
  a <- arrows(two_level())
  expect_identical(a, sort(c("omega -> theta[s]:mode:omega", "kappa -> theta[s]:concentration:kappa",
                             "theta[s] -> y[i | s]:prob:theta[s]", "y[i | s] -> leaf:y[i | s]:var:y[i | s]")))
  a <- arrows(varying())
  expect_true("mu[a] -> a[s]:mean:mu[a]" %in% a)
  expect_false(any(grepl("^mu\\[i\\] -> [ab]\\[s\\]", a)))
})

test_that("arguments are matched by position, name and alias", {
  p <- function(e) resolve_dist(e)
  expect_identical(p(quote(normal(a, b)))$params, list(mean = quote(a), sd = quote(b)))
  expect_identical(p(quote(normal(sigma = b, mu = a)))$params, list(mean = quote(a), sd = quote(b)))
  expect_identical(p(quote(gamma(alpha = a, beta = b)))$params, list(shape = quote(a), rate = quote(b)))
  expect_identical(p(quote(beta(omega = a, kappa = b)))$dist, "beta_mode")
  expect_identical(p(quote(poisson(lambda)))$params, list(rate = quote(lambda)))
  expect_identical(p(quote(normal(0, s, lower = 0)))$dist, "half_normal")
  expect_identical(p(quote(normal(1, s, lower = 0)))$bounds, list(lower = 0))
  expect_error(p(quote(normal(a, b, c))), "takes 2")
  expect_error(p(quote(normal(a, wrong = b))), "no parameter")
  expect_error(p(quote(nonesuch(a))), "No picture")
})

test_that("bad input is refused with a reason", {
  expect_error(bayes_diagram(y + 1), "must look like")
  expect_error(bayes_diagram(a ~ normal(b, 1), b ~ normal(a, 1)), "circle")
  expect_error(bayes_diagram(a ~ normal(0, 1), a ~ normal(1, 1)), "defined twice")
  expect_error(bayes_diagram(), "nothing to draw")
})

test_that("a formula used as a parameter is given its own line, and says so", {
  expect_message(d <- bayes_diagram(y[i] ~ poisson(exp(a + b * x[i])), a ~ normal(0, 1), b ~ normal(0, 1)), "lambda\\[i\\]")
  expect_true("a -> lambda[i]:rhs:a" %in% arrows(d))
})

test_that("editing moves, renames and removes", {
  d <- regression()
  a <- diagram_scene(d)$boxes; b <- diagram_scene(move_node(d, "sigma", dx = 1, dy = 0.5))$boxes
  expect_equal(b$sigma - a$sigma, c(94, 94, 26, 26))
  expect_equal(b$nu, a$nu)
  expect_error(move_node(d, "zeta"), "No node")
  expect_error(move_node(d, "beta"), "More than one")
  expect_match(alt_text(relabel(d, "mu", "average")), "average i equals")
  expect_error(relabel(d, "zeta", "a"), "Nothing is called")
  expect_identical(problems(relabel(d, "mu", "average")), character())
  expect_false("nu" %in% names(drop_node(d, "nu")$nodes))
  expect_error(theme_diagram(d, colour = "red"), "Unknown theme")
})

test_that("your own distribution can be added", {
  register_distribution("gumbel", function(x) exp(-x - exp(-x)), c(-2, 6), c(mean = "top", sd = "right"), "Gumbel")
  on.exit(rm("gumbel", envir = .dists))
  d <- bayes_diagram(y[i] ~ gumbel(m, s), m ~ normal(0, 1), s ~ exponential(1))
  expect_identical(problems(d), character())
  expect_error(register_distribution("bad", function(x) -x, c(0, 1), c(a = "top")), "non-negative")
})
