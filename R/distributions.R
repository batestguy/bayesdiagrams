# Distribution icons. Curves come from the real density (or mass) function at
# parameter values chosen to give the family its characteristic look; they show
# the family, not the particular prior.
#
# A slot says where a parameter symbol sits on the icon:
#   top    above the curve at `x`, with a dashed guide down to the axis
#   left / right   beside the curve at height `h`; `spread = TRUE` adds the
#                  double-headed line from the centre to the curve
#   point  centred above the point (x, h)
# x and h are fractions of the icon's width and height. Slot order is also the
# order in which unnamed arguments are read.

slot_at <- function(at, x = 0.5, h = 0.6, spread = FALSE) list(at = at, x = x, h = h, spread = spread)

density_curve <- function(f, lo, hi, n = 241, top = 1) {
  x <- seq(lo, hi, length.out = n)
  y <- f(x)
  list(x = (x - lo) / (hi - lo), y = y / max(y) * top)
}

mass_bars <- function(p, width = 0.6) {
  k <- length(p)
  list(x = (seq_len(k) - 0.5) / k, y = p / max(p), bar = width / k)
}

ellipses <- function() {
  t <- seq(0, 2 * pi, length.out = 90)[-1]
  one <- function(s) list(x = 0.5 + s * (0.40 * cos(t) - 0.09 * sin(t)), y = 0.5 + s * (0.26 * cos(t) + 0.40 * sin(t)))
  r <- lapply(c(1, 0.66, 0.32), one)
  list(x = unlist(lapply(r, `[[`, "x")), y = unlist(lapply(r, `[[`, "y")), loop = rep(1:3, each = length(t)))
}

truncate_curve <- function(cv, sides) {
  if (is.null(sides) || !is.null(cv$bar) || !is.null(cv$loop)) return(cv)
  if (anyDuplicated(cv$x)) return(cv) # a box already shows its limits
  x <- seq(if ("lower" %in% sides) 0.3 else min(cv$x), if ("upper" %in% sides) 0.75 else max(cv$x), length.out = 200)
  y <- stats::approx(cv$x, cv$y, x)$y
  list(x = x, y = y / max(y))
}

.dists <- new.env(parent = emptyenv())

add_dist <- function(name, label, curve, slots, aliases = character()) {
  .dists[[name]] <- list(name = name, label = label, curve = curve, slots = slots, aliases = aliases)
}

d_t <- function(x) stats::dt(x, 1.6)
d_ig <- function(x) ifelse(x <= 0, 0, exp(-3.2 * log(pmax(x, 1e-9)) - 2.2 / pmax(x, 1e-9)))
SPREAD <- exp(-0.5)
two_shoulders <- function(a, b, h = 0.62) stats::setNames(list(slot_at("left", h = h), slot_at("right", h = h)), c(a, b))
centre_spread <- function(h = SPREAD) list(mean = slot_at("top"), sd = slot_at("right", h = h, spread = TRUE))

add_dist("normal", "normal", function() density_curve(stats::dnorm, -3.1, 3.1), centre_spread(), c("gaussian", "norm"))
add_dist("half_normal", "half-normal", function() density_curve(stats::dnorm, 0, 3.1),
         list(sd = slot_at("right", x = 0, h = SPREAD, spread = TRUE)), "halfnormal")
add_dist("student_t", "t", function() density_curve(d_t, -4.6, 4.6),
         c(list(df = slot_at("left", h = 0.56)), centre_spread(0.56)), c("t", "student"))
add_dist("half_t", "half-t", function() density_curve(d_t, 0, 4.6),
         list(df = slot_at("point", x = 0, h = 1), sd = slot_at("right", x = 0, h = 0.5, spread = TRUE)), "half_student_t")
add_dist("cauchy", "Cauchy", function() density_curve(stats::dcauchy, -5.5, 5.5), centre_spread(0.5))
add_dist("half_cauchy", "half-Cauchy", function() density_curve(stats::dcauchy, 0, 5.5),
         list(sd = slot_at("right", x = 0, h = 0.5, spread = TRUE)), "halfcauchy")
add_dist("laplace", "Laplace", function() density_curve(function(x) exp(-abs(x)), -4, 4), centre_spread(0.45), "double_exponential")
add_dist("logistic", "logistic", function() density_curve(stats::dlogis, -6, 6), centre_spread(0.6))
add_dist("skew_normal", "skew normal", function() density_curve(function(x) stats::dnorm(x) * stats::pnorm(4 * x), -1, 3.2),
         list(mean = slot_at("top", x = 0.35), sd = slot_at("right", x = 0.35, h = SPREAD, spread = TRUE), skew = slot_at("left", h = 0.55)))
add_dist("uniform", "uniform", function() list(x = c(0.1, 0.1, 0.9, 0.9), y = c(0, 0.72, 0.72, 0)),
         list(low = slot_at("point", x = 0.1, h = 0.72), high = slot_at("point", x = 0.9, h = 0.72)), "unif")
add_dist("flat", "flat", function() list(x = c(0, 1), y = c(0.45, 0.45)), list(), "improper")
add_dist("lognormal", "log-normal", function() density_curve(function(x) stats::dlnorm(x, 0, 0.6), 0, 4.6),
         list(mean = slot_at("left", h = 0.7), sd = slot_at("right", h = 0.6)), "lnorm")
add_dist("exponential", "exponential", function() density_curve(stats::dexp, 0, 4.2),
         list(rate = slot_at("right", h = 0.5)), "exp")
add_dist("gamma", "gamma", function() density_curve(function(x) stats::dgamma(x, 2.2, 1), 0, 7.5), two_shoulders("shape", "rate", 0.66))
add_dist("gamma_mode", "gamma", function() density_curve(function(x) stats::dgamma(x, 3, 1), 0, 8.5),
         list(mode = slot_at("top", x = 2 / 8.5), sd = slot_at("right", x = 2 / 8.5, h = 0.6, spread = TRUE)))
add_dist("gamma_mean", "gamma", function() density_curve(function(x) stats::dgamma(x, 3, 1), 0, 8.5),
         list(mean = slot_at("top", x = 3 / 8.5), sd = slot_at("right", x = 3 / 8.5, h = 0.6, spread = TRUE)))
add_dist("gamma_mean_shape", "gamma", function() density_curve(function(x) stats::dgamma(x, 3, 1), 0, 8.5),
         list(mean = slot_at("top", x = 3 / 8.5), shape = slot_at("right", h = 0.6)))
add_dist("exponential_mean", "exponential", function() density_curve(stats::dexp, 0, 4.2), list(mean = slot_at("top", x = 1 / 4.2)))
add_dist("weibull_mean", "Weibull", function() density_curve(function(x) stats::dweibull(x, 1.9, 1), 0, 2.8),
         list(mean = slot_at("top", x = 0.887 / 2.8), shape = slot_at("right", h = 0.6)))
add_dist("geometric_mean", "geometric", function() mass_bars(stats::dgeom(0:7, 0.35)), list(mean = slot_at("point", x = 0.25, h = 0.75)))
add_dist("decov", "decov", ellipses, list(regularization = slot_at("left", h = 0.72), concentration = slot_at("left", h = 0.3),
         shape = slot_at("right", h = 0.72), scale = slot_at("right", h = 0.3)))
add_dist("inverse_gamma", "inverse gamma", function() density_curve(d_ig, 0, 4), two_shoulders("shape", "scale", 0.66), "inv_gamma")
add_dist("chi_squared", "chi-squared", function() density_curve(function(x) stats::dchisq(x, 4), 0, 14), list(df = slot_at("right", h = 0.6)), c("chisq", "chi_square"))
add_dist("weibull", "Weibull", function() density_curve(function(x) stats::dweibull(x, 1.9, 1), 0, 2.8), two_shoulders("shape", "scale"))
add_dist("weibull_rate", "Weibull", function() density_curve(function(x) stats::dweibull(x, 1.9, 1), 0, 2.8), two_shoulders("shape", "rate"))
add_dist("pareto", "Pareto", function() { cv <- density_curve(function(x) (1 / x)^3, 1, 4.5); cv$x <- 0.12 + 0.88 * cv$x; cv },
         list(shape = slot_at("right", h = 0.5), low = slot_at("point", x = 0.12, h = 1)))
add_dist("beta", "beta", function() density_curve(function(x) stats::dbeta(x, 3.2, 3.2), 0, 1), two_shoulders("a", "b"))
add_dist("beta_mode", "beta", function() density_curve(function(x) stats::dbeta(x, 4.4, 3), 0, 1),
         list(mode = slot_at("top", x = 3.4 / 5.4), concentration = slot_at("right", h = 0.55)))
add_dist("beta_mean", "beta", function() density_curve(function(x) stats::dbeta(x, 4.4, 3), 0, 1),
         list(mean = slot_at("top", x = 4.4 / 7.4), concentration = slot_at("right", h = 0.55)))
add_dist("bernoulli", "Bernoulli", function() mass_bars(c(0.55, 1), 0.42), list(prob = slot_at("point", x = 0.75, h = 1)), "bern")
add_dist("binomial", "binomial", function() mass_bars(stats::dbinom(0:8, 8, 0.5)),
         list(size = slot_at("left", h = 0.6), prob = slot_at("right", h = 0.6)), "binom")
add_dist("poisson", "Poisson", function() mass_bars(stats::dpois(0:8, 2.5)), list(rate = slot_at("point", x = 2.5 / 9, h = 1)), "pois")
add_dist("negative_binomial", "negative binomial", function() mass_bars(stats::dnbinom(0:9, 2.5, mu = 2.6)),
         list(mean = slot_at("point", x = 0.16, h = 1), size = slot_at("right", h = 0.6)), c("neg_binomial", "negbinomial", "nbinom"))
add_dist("negative_binomial_prob", "negative binomial", function() mass_bars(stats::dnbinom(0:9, 2.5, mu = 2.6)),
         list(prob = slot_at("point", x = 0.16, h = 1), size = slot_at("right", h = 0.6)))
add_dist("geometric", "geometric", function() mass_bars(stats::dgeom(0:7, 0.35)), list(prob = slot_at("right", h = 0.6)), "geom")
add_dist("categorical", "categorical", function() mass_bars(c(0.5, 0.85, 1, 0.4), 0.55), list(prob = slot_at("point", x = 0.625, h = 1)), "cat")
add_dist("multinomial", "multinomial", function() mass_bars(c(0.5, 0.85, 1, 0.4), 0.55),
         list(size = slot_at("left", h = 0.55), prob = slot_at("point", x = 0.625, h = 1)))
cut_curve <- function(f, r) c(density_curve(f, -r, r), list(cuts = c(0.2, 0.36, 0.64, 0.8)))
ordered_slots <- list(mean = slot_at("top"), sd = slot_at("right", h = SPREAD, spread = TRUE), cutpoints = slot_at("left", h = 0.5))
add_dist("ordinal", "thresholded normal", function() cut_curve(stats::dnorm, 3.1), ordered_slots, "ordered")
add_dist("ordinal_logit", "thresholded logistic", function() cut_curve(stats::dlogis, 6), ordered_slots, "ordered_logistic")
add_dist("dirichlet", "Dirichlet", function() mass_bars(c(0.8, 1, 0.8), 0.62), list(a = slot_at("point", x = 0.5, h = 1)), "dirch")
add_dist("mv_normal", "multivariate normal", ellipses, list(mean = slot_at("point", h = 0.98), cov = slot_at("right", h = 0.5)), c("mvnorm", "multi_normal"))
add_dist("wishart", "Wishart", function() density_curve(function(x) stats::dchisq(x, 5), 0, 16), two_shoulders("scale", "df", 0.64), "wish")
add_dist("wishart_rate", "Wishart", function() density_curve(function(x) stats::dchisq(x, 5), 0, 16), two_shoulders("rate", "df", 0.64))
add_dist("lkj", "LKJ", function() density_curve(function(x) stats::dbeta(x, 2.5, 2.5), 0, 1), list(eta = slot_at("right", h = 0.62)), "lkj_corr")
add_dist("von_mises", "von Mises", function() density_curve(function(x) exp(2 * cos(x)), -pi, pi),
         list(mean = slot_at("top"), concentration = slot_at("right", h = 0.55)))

PARAM_ALIASES <- c(
  mu = "mean", location = "mean", loc = "mean", sigma = "sd", scale = "sd", sdlog = "sd", meanlog = "mean",
  nu = "df", k = "df", lambda = "rate", p = "prob", theta = "prob", n = "size", N = "size", min = "low", max = "high",
  alpha = "shape", beta = "rate", omega = "mode", kappa = "concentration", phi = "concentration",
  shape1 = "a", shape2 = "b", Sigma = "cov", x_m = "low", thresholds = "cutpoints", mean = "rate"
)

PARAM_WORDS <- c(
  mean = "mean", sd = "scale", df = "degrees of freedom", rate = "rate", low = "lower limit", high = "upper limit",
  shape = "shape", scale = "scale", a = "first shape", b = "second shape", mode = "mode", concentration = "concentration",
  prob = "probability", size = "size", cov = "covariance", eta = "shape", skew = "skewness", cutpoints = "cut points"
)

all_dists <- function() lapply(sort(ls(.dists)), function(n) .dists[[n]])

find_dist <- function(name) {
  if (!is.null(.dists[[name]])) return(name)
  hit <- Filter(function(d) tolower(name) %in% tolower(c(d$name, d$aliases)), all_dists())
  if (length(hit)) hit[[1]]$name else NULL
}

get_dist <- function(name) {
  id <- find_dist(name)
  if (is.null(id)) stop("No picture for the distribution `", name, "`. See distributions() for those available, ",
                        "or add one with register_distribution().", call. = FALSE)
  .dists[[id]]
}

# normal(mu, sigma, lower = 0)  ->  list(dist, params, bounds)
resolve_dist <- function(e) {
  if (is.symbol(e)) e <- as.call(list(e))
  if (!is.call(e) || !is.symbol(e[[1]])) stop("`", expr_key(e), "` is not a distribution.", call. = FALSE)
  spec <- get_dist(as.character(e[[1]]))
  args <- as.list(e)[-1]
  nm <- names(args); if (is.null(nm)) nm <- rep("", length(args))
  bounds <- args[nm %in% c("lower", "upper")]
  args <- args[!nm %in% c("lower", "upper")]; nm <- nm[!nm %in% c("lower", "upper")]
  if (spec$name %in% c("beta", "gamma")) {
    alt <- vapply(nm, function(n) if (n %in% c("mean", "mode", "omega", "mu")) c(omega = "mode", mu = "mean", mean = "mean", mode = "mode")[[n]] else "", "")
    if (any(nzchar(alt))) spec <- get_dist(paste0(spec$name, "_", alt[nzchar(alt)][1]))
  }
  if (spec$name == "exponential" && "mean" %in% nm) spec <- get_dist("exponential_mean")
  want <- names(spec$slots)
  full <- vapply(nm, function(n) {
    if (!nzchar(n) || n %in% want) return(n)
    a <- PARAM_ALIASES[names(PARAM_ALIASES) == n]
    a <- a[a %in% want]
    if (!length(a)) stop("`", spec$name, "` has no parameter called `", n, "`. It takes: ", paste(want, collapse = ", "), call. = FALSE)
    a[[1]]
  }, "")
  if (length(args) > length(want)) stop("`", spec$name, "` takes ", length(want), " parameter(s): ", paste(want, collapse = ", "), call. = FALSE)
  if (anyDuplicated(full[nzchar(full)])) stop("A parameter of `", spec$name, "` is given twice.", call. = FALSE)
  full[!nzchar(full)] <- setdiff(want, full)[seq_len(sum(!nzchar(full)))]
  names(args) <- full
  if (length(none <- setdiff(want, full))) stop("`", expr_key(e), "` is missing ", paste0("`", none, "`", collapse = " and "), ". `", spec$name,
                                               "` takes: ", paste(want, collapse = ", "), ".", call. = FALSE)
  half_form(spec$name, args[want[want %in% full]], bounds)
}

is_zero <- function(e) is.numeric(e) && e == 0

# A distribution centred at 0 and cut at 0 has its own name and picture.
half_form <- function(dist, params, bounds = NULL) {
  half <- c(normal = "half_normal", student_t = "half_t", cauchy = "half_cauchy")
  zero_ok <- c("exponential", "gamma", "gamma_mode", "gamma_mean", "lognormal", "inverse_gamma", "chi_squared", "weibull", "half_normal", "half_t", "half_cauchy")
  same <- function(a, b) is.numeric(a) && is.numeric(b) && a == b
  # limits that only repeat what the distribution already says
  if (dist == "uniform") bounds <- bounds[!mapply(same, bounds, params[c(lower = "low", upper = "high")[names(bounds)]])]
  if (dist %in% c("beta", "beta_mode", "beta_mean")) bounds <- bounds[!mapply(same, bounds, c(lower = 0, upper = 1)[names(bounds)])]
  if (identical(names(bounds), "lower") && is_zero(bounds$lower)) {
    if (dist %in% names(half) && (is.null(params$mean) || is_zero(params$mean))) {
      params$mean <- NULL
      return(list(dist = half[[dist]], params = params, bounds = NULL))
    }
    if (dist %in% zero_ok) bounds <- NULL # already positive
  }
  list(dist = dist, params = params, bounds = if (length(bounds)) bounds)
}

#' Distributions that can be drawn
#'
#' @return A data frame: the name to type, other names accepted, and the
#'   parameters in the order they are read when unnamed.
#' @examples
#' distributions()
#' @export
distributions <- function() {
  d <- all_dists()
  data.frame(name = vapply(d, `[[`, "", "name"),
             also = vapply(d, function(x) paste(x$aliases, collapse = ", "), ""),
             parameters = vapply(d, function(x) paste(names(x$slots), collapse = ", "), ""))
}

#' Add a distribution of your own
#'
#' @param name Name to type in a model line. Built-in names cannot be replaced.
#' @param density Function giving the height of the curve. For a discrete
#'   distribution, its probabilities at the whole numbers in `range`.
#' @param range Two numbers: where the picture starts and stops.
#' @param parameters Named character vector: each parameter, and where its
#'   symbol goes: `"top"`, `"left"` or `"right"`.
#' @param label Text under the picture.
#' @param discrete Draw bars instead of a curve?
#' @return The name, invisibly. The addition lasts for the session.
#' @examples
#' register_distribution("gumbel", function(x) exp(-x - exp(-x)), c(-2, 6),
#'                       c(mean = "top", sd = "right"), label = "Gumbel")
#' bayes_diagram(y[i] ~ gumbel(mu, s), mu ~ normal(0, 10), s ~ exponential(1))
#' @export
register_distribution <- function(name, density, range, parameters, label = name, discrete = FALSE) {
  stopifnot(is.character(name), length(name) == 1, is.function(density), is.numeric(range), length(range) == 2, range[1] < range[2])
  if (is.null(names(parameters)) || !all(parameters %in% c("top", "left", "right"))) {
    stop("`parameters` must be named, with each value \"top\", \"left\" or \"right\".", call. = FALSE)
  }
  old <- find_dist(name)
  if (!is.null(old) && !isTRUE(.dists[[old]]$yours)) stop("`", name, "` is already a built-in distribution. Choose another name.", call. = FALSE)
  at <- if (discrete) seq(range[1], range[2]) else seq(range[1], range[2], length.out = 241)
  h <- density(at)
  if (length(h) != length(at) || any(!is.finite(h)) || any(h < 0) || max(h) == 0) {
    stop("`density` must give one finite, non-negative height for each value.", call. = FALSE)
  }
  curve <- if (discrete) mass_bars(h) else density_curve(density, range[1], range[2])
  peak <- curve$x[which.max(curve$y)]
  slots <- lapply(parameters, function(p) if (p == "top") slot_at(if (discrete) "point" else "top", x = peak, h = 1) else slot_at(p))
  add_dist(name, label, function() curve, as.list(slots))
  .dists[[name]]$yours <- TRUE
  invisible(name)
}
