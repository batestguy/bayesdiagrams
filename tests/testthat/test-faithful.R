# Models that once drew a wrong picture without a word. Each must be drawn
# right or refused.

nodes_of <- function(d) capture.output(summary(d))

# What the picture says, written out with every multiplication sign put back but
# with only the brackets that are really drawn.
as_read <- function(e) {
  if (!is.call(e)) return(paste0(if (is.numeric(e)) format(e, digits = 15) else as.character(e)))
  a <- vapply(as.list(e)[-1], as_read, ""); op <- as.character(e[[1]])
  if (op == "(") paste0("(", a, ")") else if (length(a) == 1 && op %in% c("+", "-")) paste0(op, a)
  else if (length(a) == 1) paste0(op, "(", a, ")") else if (op == "/") paste0(a[1], "/", a[2]) else paste(a[1], op, a[2])
}

test_that("a formula as drawn means the same as the formula in the model", {
  set.seed(4)
  leaf <- function() if (runif(1) < 0.3) sample(c(-3, -1.5, 2, 5), 1) else as.name(sample(c("a", "b", "s"), 1))
  grow <- function(n) {
    if (n == 0) return(leaf())
    op <- sample(c("+", "-", "*", "/", "neg", "sqrt"), 1)
    if (op == "neg") call("-", grow(n - 1)) else if (op == "sqrt") call("sqrt", call("exp", grow(n - 1))) else call(op, grow(n - 1), grow(sample(0:(n - 1), 1)))
  }
  env <- list(a = 1.37, b = 0.61, s = 2.93)
  bad <- character()
  for (k in 1:1500) {
    e <- grow(sample(1:4, 1)); want <- eval(e, env); txt <- as_read(add_parens(e))
    got <- eval(str2lang(txt), env)
    # a/b c must never be written: a reader may take c as being underneath
    if (!isTRUE(all.equal(got, want)) || grepl("/[^ ()]+ \\*", txt) || grepl("[-+*/] ?-", txt)) bad <- c(bad, paste(deparse(e), "->", txt))
  }
  expect_identical(bad, character())
  drawn <- function(e) as_read(add_parens(e))
  expect_identical(drawn(call("/", quote(a + b), 2)), "(a + b)/2")
  expect_identical(drawn(call("*", quote(i - 1), quote(s))), "(i - 1) * s")
  expect_identical(drawn(call("^", quote(v * P), -1)), "(v * P) ^ -1")
  expect_identical(add_parens(quote(sum_over(j, b[j]) * a)), quote((sum_over(j, b[j])) * a))
  expect_identical(typeset(quote((a + b) / 2))$width, typeset(call("/", quote(a + b), 2))$width) # the drawing uses it
})

test_that("a sum gets a letter of its own for each range", {
  f <- function(rhs, prior) grep("^mu", nodes_of(jags(sprintf("model { for (i in 1:N) { y[i] ~ dnorm(mu[i], 1) mu[i] <- %s } %s }", rhs, prior))), value = TRUE)
  w <- "for (i in 1:J) { w[i] ~ dnorm(0, 1) }"
  expect_match(f("sum(w[1:J] * x[i, 1:J])", w), "sum_over(j, w[j] * x[i, j])", fixed = TRUE)
  expect_match(f("inprod(w, x[i, ])", w), "sum_over(j, w[j] * x[i, j])", fixed = TRUE)
  B <- "for (j in 1:J) { for (k in 1:K) { B[j, k] ~ dnorm(0, 1) } }"
  expect_match(f("sum(B[1:J, 1:K] * X[i, 1:J, 1:K])", B), "sum_over(j, sum_over(k, B[j, k] * X[i, j, k]))", fixed = TRUE)
  b <- "for (j in 1:J) { b[j] ~ dnorm(0, 1) }"
  expect_match(f("sum(b[2:J] * x[i, 2:J])", b), "sum_over(j, b[j] * x[i, j], 2, J)", fixed = TRUE)
  expect_match(f("sum(b[2:J] * x[i, 1:(J - 1)])", b), "sum(b[2:J] * x[i, 1:(J - 1)])", fixed = TRUE) # different numbers paired
  d <- jags("model { for (k in 1:K) { y[k] ~ dnorm(a * sum(x[k, 1:J]), 1) } a ~ dnorm(0, 1) }")
  expect_match(nodes_of(d), "x[k, j]", fixed = TRUE, all = FALSE)
})

ordinal <- function(first, mid, last, more = "") jags(sprintf("model { for (i in 1:N) { y[i] ~ dcat(pr[i, 1:K]) pr[i, 1] <- %s
  for (k in 2:(K - 1)) { pr[i, k] <- %s } pr[i, K] <- %s } g ~ dbeta(1, 9) mu ~ dnorm(0, 1) tau ~ dgamma(1, 1)
  for (k in 1:(K - 1)) { th[k] ~ dnorm(k, 1) } %s }", first, mid, last, more))

test_that("only exact cut normals are drawn as cut normals", {
  type <- function(d) d$nodes[["y[i]"]]$dist
  p <- function(k) sprintf("pnorm(th[%s], mu, tau)", k)
  mid <- paste(p("k"), "-", p("k - 1"))
  expect_identical(type(ordinal(p("1"), mid, paste("1 -", p("K - 1")))), "ordinal")
  expect_identical(type(ordinal(p("1"), sprintf("max(0, %s)", mid), paste("1 -", p("K - 1")))), "ordinal")
  mix <- ordinal(paste("g / K + (1 - g) *", p("1")), sprintf("g / K + (1 - g) * (%s)", mid), sprintf("g / K + (1 - g) * (1 - %s)", p("K - 1")))
  expect_identical(type(mix), "categorical")
  expect_identical(sum(vapply(mix$edges, function(e) e$to == "y[i]", TRUE)), 3L) # first, middle and last category
  expect_identical(sum(vapply(mix$edges, function(e) e$from == "g", TRUE)), 3L)
  expect_identical(type(ordinal(p("1"), paste(p("k - 1"), "-", p("k")), paste("1 -", p("K - 1")))), "categorical")
  expect_identical(type(ordinal(p("1"), mid, paste("1 -", p("K")))), "categorical")
})

test_that("a precision is followed only if one line sets it", {
  d <- jags("model { for (i in 1:N) { y[i] ~ dnorm(mu, tau[g[i]]) } tau[1] <- 1 / pow(s1, 2) tau[2] ~ dgamma(1, 1) s1 ~ dunif(0, 10) mu ~ dnorm(0, 1) }")
  expect_identical(d$nodes[["y[i]"]]$params$sd, quote(1 / sqrt(tau[g[i]])))
  expect_true(all(c("tau[1] -> y[i]:sd:tau[g[i]]", "tau[2] -> y[i]:sd:tau[g[i]]") %in% arrows(d)))
  d <- jags("model { z ~ dnorm(mu, tau[1]) tau[1] ~ dgamma(2, 2) for (j in 2:J) { tau[j] <- tau[1] * r } r ~ dunif(0, 9) mu ~ dnorm(0, 1) y ~ dnorm(mu, tau[2]) }")
  expect_identical(d$nodes$z$params$sd, quote(1 / sqrt(tau[1])))
})

test_that("model code is never run", {
  f <- tempfile(fileext = ".txt")
  expect_no_error(jags(sprintf("model { y ~ dnorm(0, file.create('%s')) }", gsub("\\\\", "/", f))))
  expect_false(file.exists(f))
  expect_null(constant_value(quote(system("echo"))))
  expect_equal(constant_value(quote(1 / pow(10, 2))), 0.01)
})

test_that("elements set on lines of their own keep their arrows", {
  d <- jags("model { for (i in 1:N) { y[i] ~ dnorm(m + a[g[i]], 1) } m ~ dnorm(0, 1) for (k in 1:(K - 1)) { a[k] ~ dnorm(0, 1) } a[K] <- -sum(a[1:(K - 1)]) }")
  expect_true(all(c("a[k] -> a[K]:rhs:a[k]", "a[K] -> y[i]:mean:a[g[i]]", "a[k] -> y[i]:mean:a[g[i]]") %in% arrows(d)))
  expect_match(nodes_of(d), "sum_over(k, a[k], 1, K - 1)", fixed = TRUE, all = FALSE)
  e <- Filter(function(e) e$from == "a[K]", d$edges)[[1]]
  expect_identical(e$lhs, quote(a[K])) # the arrow says which element this is
  # a[1] is outside the range used for y
  d <- jags("model { for (k in 2:K) { y[k] ~ dnorm(a[k], 1) } a[1] ~ dnorm(9, 1) z ~ dnorm(a[1], 1) for (j in 2:K) { a[j] ~ dnorm(0, 1) } }")
  expect_identical(grep("^a", arrows(d), value = TRUE), sort(c("a[1] -> z:mean:a[1]", "a[j] -> y[k]:mean:a[k]")))
  d <- jags("model { th[1] ~ dnorm(0, 1) for (t in 2:T) { th[t] ~ dnorm(th[t - 1], 1) } y ~ dnorm(th[T], 1) }")
  expect_false("th[1] -> y:mean:th[T]" %in% arrows(d))
  d <- jags("model { y ~ dnorm(th[1] - th[2], 1) for (j in 1:2) { th[j] ~ dnorm(0, 1) } }")
  expect_identical(grep("^th", arrows(d), value = TRUE), c("th[j] -> y:mean:th[1]", "th[j] -> y:mean:th[2]"))
  expect_error(jags("model { y ~ dinterval(z, th) z ~ dnorm(mu, 1) mu ~ dnorm(0, 1) th ~ dnorm(0, 1) }"), "dinterval")
})

test_that("a series that depends on its past is drawn, and says what is missing", {
  d <- jags("model { for (t in 2:T) { y[t] ~ dnorm(a + rho * y[t - 1], tau) } a ~ dnorm(0, 1) rho ~ dunif(-1, 1) tau ~ dgamma(1, 1) }")
  expect_match(d$notes, "earlier values", all = FALSE)
  expect_true("rho -> mu[t]:rhs:rho" %in% arrows(d))
  expect_error(jags("model { a ~ dnorm(b, 1) b ~ dnorm(a, 1) }"), "circle")
})

test_that("shared draws are not repeated, and Wishart takes a rate matrix", {
  d <- jags("model { for (i in 1:N) { y[i] ~ dpois(k[i]) k[i] <- k0 + 1 } k0 ~ dgamma(1, 1) }")
  expect_true("k0" %in% names(d$nodes))
  d <- jags("model { y[1:2] ~ dmnorm(m[], Om[,]) Om[1:2, 1:2] ~ dwish(R[,], 3) }")
  expect_match(alt_text(d), "Wishart distribution with rate matrix R")
  expect_no_match(alt_text(jags("model { for (i in 1:N) { y[i, 1:2] ~ dmnorm(m[], O[,]) } }")), ".all", fixed = TRUE)
})

test_that("typed lines need every parameter, and mean means mean", {
  expect_identical(resolve_dist(quote(exponential(mean = 5)))$dist, "exponential_mean")
  expect_error(resolve_dist(quote(normal(mu))), "missing `sd`")
  expect_error(resolve_dist(quote(student_t(mu, sigma))), "missing `sd`")
  expect_error(resolve_dist(quote(gamma(mean = m))), "missing `sd`")
  expect_error(register_distribution("normal", dnorm, c(-3, 3), c(mean = "top")), "built-in")
  expect_error(as_bayes_diagram(jags_model("model { y ~ dnorm(0, 1) }"), simplfy = FALSE), "Unknown argument")
})

test_that("a constant set in one loop leaves the elements of another loop alone", {
  d <- jags("model { for (j in 1:J) { b[j] ~ dnorm(0, 1) } for (j in (J + 1):K) { b[j] <- 0 } for (j in 1:J) { y[j] ~ dnorm(b[j], 1) } }")
  expect_true("b[j] -> y[j]:mean:b[j]" %in% arrows(d))
  expect_match(d$notes, "`b[j] = 0` for `j` in `(J + 1):K`", fixed = TRUE, all = FALSE)
  d <- jags("model { for (i in 1:M) { s[i] <- 1 } for (i in (M + 1):N) { s[i] ~ dexp(1) } for (i in (M + 1):N) { y[i] ~ dnorm(0, s[i]) } }")
  expect_true("s[i] -> y[i]:sd:s[i]" %in% arrows(d))
  d <- jags("model { for (g in 1:G) { for (i in 1:n[g]) { a[g, i] ~ dnorm(0, 1) y[g, i] ~ dnorm(a[g, i], 1) } for (i in (n[g] + 1):M) { a[g, i] <- 0 } } }")
  expect_true("a[g, i] -> y[g, i]:mean:a[g, i]" %in% arrows(d))
  # where the constant does apply it is still written in
  d <- jags("model { b[1] <- 0 for (j in 2:J) { b[j] ~ dnorm(0, 1) } y ~ dnorm(b[1], 1) for (j in 2:J) { z[j] ~ dnorm(b[j], 1) } }")
  expect_identical(d$nodes$y$params$mean, 0)
})

test_that("a formula that sets only some elements is not used for all of them", {
  d <- jags("model { for (i in 1:5) { p[i] <- 1 / pow(s, 2) } for (i in 1:N) { y[i] ~ dnorm(0, p[i]) } s ~ dunif(0, 1) }")
  expect_identical(d$nodes[["y[i]"]]$params$sd, quote(1 / sqrt(p[i])))
  d <- jags("model { tau[1] <- 1 for (j in 2:J) { tau[j] <- 1 / pow(s[j], 2) s[j] ~ dunif(0, 9) } for (i in 1:N) { y[i] ~ dnorm(0, tau[g[i]]) } }")
  expect_identical(d$nodes[["y[i]"]]$params$sd, quote(1 / sqrt(tau[g[i]])))
  d <- jags("model { for (j in 1:K) { tau[j] <- 1 / pow(s[j], 2) s[j] ~ dunif(0, 9) } for (j in 2:K) { y[j] ~ dnorm(0, tau[j]) } }")
  expect_identical(d$nodes[["y[j]"]]$params$sd, quote(s[j]))
})

test_that("the diagonal and the rest of a matrix are told apart", {
  d <- jags("model { for (s in 1:S) { p[s, s] ~ dbeta(9, 1) for (r in 1:(s - 1)) { p[s, r] ~ dbeta(1, 9) } } for (s in 1:S) { for (r in 1:S) { n[s, r] ~ dbin(p[s, r], N[s, r]) } } }")
  expect_true(all(c("p[s, s] -> n[s, r]:prob:p[s, r]", "p[s, r] -> n[s, r]:prob:p[s, r]") %in% arrows(d)))
  expect_identical(Filter(function(e) e$from == "p[s, s]", d$edges)[[1]]$lhs, quote(p[s, s])) # and the arrow says so
  d <- jags("model { for (i in 2:K) { for (j in 1:(i - 1)) { L[i, j] ~ dnorm(0, 1) } } for (j in 1:K) { L[j, j] ~ dexp(1) } y ~ dnorm(L[K, 1], 1) z ~ dnorm(L[2, 2], 1) w ~ dnorm(L[m, n], 1) }")
  expect_identical(grep("^L", arrows(d), value = TRUE), sort(c("L[i, j] -> w:mean:L[m, n]", "L[i, j] -> y:mean:L[K, 1]",
                                                                "L[j, j] -> w:mean:L[m, n]", "L[j, j] -> z:mean:L[2, 2]")))
})

test_that("subscript reasoning agrees with counting the elements", {
  # small matrices: list what each loop sets and what each use reads
  sets <- list(
    list(quote(A[i, i]), list(i = quote(1:4))), list(quote(A[i, j]), list(i = quote(2:4), j = quote(1:(i - 1)))),
    list(quote(A[j, i]), list(i = quote(2:4), j = quote(1:(i - 1)))), list(quote(A[i, j]), list(i = quote(1:4), j = quote(1:4))),
    list(quote(A[1, j]), list(j = quote(1:4))), list(quote(A[i + 1, 2]), list(i = quote(1:3))), list(quote(A[i, j]), list(i = quote(1:3), j = quote((i + 1):4))),
    list(quote(A[4, 4]), list()), list(quote(A[2, 1]), list()), list(quote(A[j, j - 1]), list(j = quote(2:4))),
    list(quote(A[i + 1, i]), list(i = quote(1:3))), list(quote(A[j - 1, j]), list(j = quote(2:4))), list(quote(A[5 - i, i]), list(i = quote(1:4))),
    list(quote(A[i, 1:4]), list(i = quote(2:3))), list(quote(A[1:4, 1:4]), list()), list(quote(A[i, 5 - i]), list(i = quote(1:4))),
    list(quote(A[i, j + 1]), list(i = quote(2:3), j = quote(1:i))), list(quote(A[i + 1, j]), list(i = quote(1:3), j = quote(1:i))))
  cells <- function(x) {
    out <- list(list())
    for (v in names(x[[2]])) out <- unlist(lapply(out, function(e) { r <- eval(x[[2]][[v]], e); lapply(r, function(k) c(e, stats::setNames(list(k), v))) }), recursive = FALSE)
    unique(unlist(lapply(out, function(e) outer(eval(x[[1]][[3]], e), eval(x[[1]][[4]], e), paste))))
  }
  for (a in sets) for (b in sets) {
    info <- paste(expr_key(a[[1]]), "set,", expr_key(b[[1]]), "used")
    if (length(intersect(cells(a), cells(b)))) expect_true(could_set(a[[1]], b[[1]], a[[2]], b[[2]]), info = info)
    if (covers(a[[1]], b[[1]], a[[2]], b[[2]])) expect_true(all(cells(b) %in% cells(a)), info = info)
  }
})

test_that("sums over part of the data show their limits", {
  mu <- function(rhs) expr_key(jags(sprintf("model { for (i in 1:N) { y[i] ~ dnorm(mu[i], 1) mu[i] <- a + %s } a ~ dnorm(0, 1) for (j in 1:J) { b[j] ~ dnorm(0, 1) } }", rhs))$nodes[["mu[i]"]]$rhs)
  expect_identical(mu("sum(x[i, 1:3])"), "a + sum_over(j, x[i, j], 1, 3)")
  expect_identical(mu("sum(x[1:i, 1])"), "a + sum_over(j, x[j, 1], 1, i)")
  expect_identical(mu("sum(x[i, ])"), "a + sum_over(j, x[i, j])")
  expect_identical(mu("sum(b[1:J] * x[i, 1:J])"), "a + sum_over(j, b[j] * x[i, j])")
})

test_that("limits that build on each other do not hang dinterval()", {
  d <- jags("model { c[1] <- 1 for (i in 2:N) { c[i] <- c[i - 1] + 1 } for (i in 1:N) { y[i] ~ dinterval(z[i], c[i]) z[i] ~ dexp(r) } r ~ dexp(1) }")
  expect_true("r -> z[i]:rate:r" %in% arrows(d))
  expect_error(jags("model { y ~ dinterval(z, thr[]) z ~ dnorm(0, 1) thr[1] ~ dnorm(0, 1) for (k in 2:K) { thr[k] <- thr[k - 1] + d[k] d[k] ~ dexp(1) } }"), "d[k]", fixed = TRUE)
  # one letter for two regimes is refused; two letters work
  two <- "model { for (t in 1:T) { y[t] ~ dpois(l[t]) } for (t in 1:M) { l[t] <- a } for (%1$s in (M + 1):T) { l[%1$s] <- b } a ~ dexp(1) b ~ dexp(1) }"
  expect_error(jags(sprintf(two, "t")), "different letters")
  expect_true(all(c("l[r] -> y[t]:rate:l[t]", "l[t] -> y[t]:rate:l[t]") %in% arrows(jags(sprintf(two, "r")))))
})

test_that("a subscript that switches between elements keeps every arrow", {
  d <- jags("model { mu[1] <- a mu[2] <- a + b a ~ dnorm(0, 1) b ~ dnorm(0, 1) for (i in 1:N) { y[i] ~ dnorm(mu[1 + step(x[i] - 10)], 1) } }")
  expect_true(all(c("mu[1]", "mu[2]", "b") %in% names(d$nodes)))
  expect_identical(sum(grepl("^mu.* -> y", arrows(d))), 2L)
  for (sub in c("1 + step(x[i] - 1890)", "1 + equals(x[i], 2)", "2 - step(x[i] - 65)", "1 + (x[i] > 3)", "1 + abs(x[i])", "round(x[i])", "ifelse(x[i], 1, 2)")) {
    d <- jags(sprintf("model { for (i in 1:N) { y[i] ~ dpois(l[%s]) } l[1] ~ dexp(1) l[2] ~ dexp(1) }", sub))
    expect_identical(sum(grepl("^l.* -> y", arrows(d))), 2L, info = sub)
  }
  d <- jags("model { m[1] <- 0 m[2] ~ dnorm(0, 1) for (i in 1:N) { y[i] ~ dnorm(m[1 + step(x[i] - 10)], 1) } }")
  expect_identical(sum(grepl("^m.2. -> y", arrows(d))), 1L)
  # the same trap for formulas: abs(m) is not m
  expect_false(same_value(quote(abs(m)), quote(m)))
  expect_false(same_value(quote(a + step(x - 10)), quote(a)))
})

test_that("the letter chosen for a loop does not decide which arrows are drawn", {
  for (l in c("s", "t")) {
    d <- eval(bquote(bayes_diagram(y[s] ~ bernoulli(p[s, k[s]]), p[1, c] ~ beta(9, 1), p[.(as.name(l)), c] ~ beta(1, 9), quiet = TRUE)))
    expect_identical(sum(grepl("^p.* -> y", arrows(d))), 2L, info = l)
  }
})

test_that("constants that finish off a vector are not forgotten", {
  d <- jags("model { for (j in 1:(J - 1)) { a[j] ~ dnorm(0, 1) } a[J] <- 5 y ~ dnorm(mu, 1) mu <- m + sum(a[1:(J - 1)]) m ~ dnorm(0, 1) }")
  expect_identical(expr_key(d$nodes$mu$rhs), "m + sum_over(j, a[j], 1, J - 1)")
  d <- jags("model { for (i in 1:M) { y[i] ~ dnorm(mu, 1) } for (i in (M + 1):N) { y[i] <- 0 } mu ~ dnorm(0, 1) }")
  expect_match(d$notes, "Held fixed", all = FALSE)
  d <- jags("model { a <- 1 b <- a c <- b d <- c e <- d y ~ dnorm(e, 1) }")
  expect_identical(d$nodes$y$params$mean, 1)
  d <- jags("model { for (t in 1:T) { y[t] ~ dpois(l[t]) } for (t in 1:tau) { l[t] <- a } for (r in (tau + 1):T) { l[r] <- b } a ~ dexp(1) b ~ dexp(1) tau ~ dcat(p[]) }")
  expect_match(d$notes, "`tau` sets how far a loop runs", all = FALSE)
})

test_that("an estimated quantity that chooses an element gets its arrow", {
  d <- jags("model { for (i in 1:N) { y[i] ~ dpois(l[1 + step(i - tau)]) } l[1] ~ dexp(1) l[2] ~ dexp(2) tau ~ dunif(1, N) }")
  expect_identical(sum(grepl("^tau -> y", arrows(d))), 1L)
  expect_identical(sum(grepl("^l.* -> y", arrows(d))), 2L)
  expect_match(d$notes, "chooses which", all = FALSE)
  d <- jags("model { y ~ dpois(l[k]) k <- 1 + step(tau) tau ~ dnorm(0, 1) for (j in 1:2) { l[j] ~ dexp(1) } }")
  expect_true(all(c("tau -> k:rhs:tau", "k -> y:rate:l[k]") %in% arrows(d)))
})

test_that("a prior that nothing reads is drawn and reported, and circles end", {
  d <- jags("model { mu[1] ~ dnorm(0, 1) for (t in 2:T) { mu[t] ~ dnorm(0, 1) } y ~ dnorm(mu[T], 1) }")
  expect_match(d$notes, "Nothing in the model uses `mu[1]`", fixed = TRUE, all = FALSE)
  d <- jags("model { for (j in 1:J) { b[j] ~ dnorm(0, 1) } for (h in (J + 1):K) { b[h] ~ dnorm(5, 1) } y ~ dnorm(b[K], 1) }")
  expect_true("b[h] -> y:mean:b[K]" %in% arrows(d))
  expect_false("b[j] -> y:mean:b[K]" %in% arrows(d))
  expect_error(jags("model { a <- b b <- c c <- a y ~ dnorm(a, 1) }"), "circle")
})

test_that("a loop counter is not mistaken for a quantity of the same name", {
  d <- jags("model { k <- 3 for (k in 1:K) { w[k] <- k y[k] ~ dnorm(w[k], 1) } }")
  expect_identical(d$nodes[["y[k]"]]$params$mean, quote(k))
  d <- jags("model { k ~ dexp(1) z ~ dpois(k) for (k in 1:K) { y[k] ~ dnorm(mu[k], 1) } }")
  expect_false(any(grepl("^k -> y", arrows(d))))
  expect_true("k -> z:rate:k" %in% arrows(d))
})
