# brms -> statements, using the model's own description of its terms and
# priors rather than the Stan code it generates.

BRMS_FAMILIES <- list(
  gaussian = list("normal", c(mean = "mu", sd = "sigma")),
  student = list("student_t", c(df = "nu", mean = "mu", sd = "sigma")),
  skew_normal = list("skew_normal", c(mean = "mu", sd = "sigma", skew = "alpha")),
  lognormal = list("lognormal", c(mean = "mu", sd = "sigma")),
  bernoulli = list("bernoulli", c(prob = "mu")),
  binomial = list("binomial", c(size = "trials", prob = "mu")),
  poisson = list("poisson", c(rate = "mu")),
  negbinomial = list("negative_binomial", c(mean = "mu", size = "shape")),
  geometric = list("geometric_mean", c(mean = "mu")),
  gamma = list("gamma_mean_shape", c(mean = "mu", shape = "shape")),
  weibull = list("weibull_mean", c(mean = "mu", shape = "shape")),
  exponential = list("exponential_mean", c(mean = "mu")),
  beta = list("beta_mean", c(mean = "mu", concentration = "phi")),
  von_mises = list("von_mises", c(mean = "mu", concentration = "kappa")),
  cumulative = list(NULL, c(mean = "mu", cutpoints = "Intercept"))
)

BRMS_TERMS <- c(sm = "smooth terms such as s()", gp = "Gaussian processes, gp()", sp = "monotonic, measurement-error or missing-value terms, such as mo()",
                cs = "category-specific effects, cs()", ac = "autocorrelation terms, such as ar()", mm = "multi-membership terms, mm()")

# Stan's names for priors, and the order in which Stan reads their numbers.
STAN_PRIORS <- list(
  normal = list("normal", c("mean", "sd")), student_t = list("student_t", c("df", "mean", "sd")), cauchy = list("cauchy", c("mean", "sd")),
  double_exponential = list("laplace", c("mean", "sd")), logistic = list("logistic", c("mean", "sd")), lognormal = list("lognormal", c("mean", "sd")),
  skew_normal = list("skew_normal", c("mean", "sd", "skew")), uniform = list("uniform", c("low", "high")), exponential = list("exponential", "rate"),
  gamma = list("gamma", c("shape", "rate")), inv_gamma = list("inverse_gamma", c("shape", "scale")), chi_square = list("chi_squared", "df"),
  weibull = list("weibull", c("shape", "scale")), pareto = list("pareto", c("low", "shape")), beta = list("beta", c("a", "b")),
  von_mises = list("von_mises", c("mean", "concentration")), lkj = list("lkj", "eta"), lkj_corr_cholesky = list("lkj", "eta")
)

need_brms <- function() {
  if (!requireNamespace("brms", quietly = TRUE)) stop("Install the brms package to draw brms models.", call. = FALSE)
}

#' @rdname as_bayes_diagram
#' @param data,family,prior For a brms formula: the same arguments you would
#'   give to `brms::brm()`. Nothing is fitted.
#' @export
as_bayes_diagram.brmsformula <- function(x, data, family = stats::gaussian(), prior = NULL, quiet = FALSE, ...) {
  need_brms()
  if (missing(data)) stop("Give `data` as well, so brms can work out the default priors.", call. = FALSE)
  no_extras(...)
  if (!is.null(x$family)) family <- x$family
  as_bayes_diagram(brms::brm(x, data = data, family = family, prior = prior, empty = TRUE), quiet = quiet)
}

#' @export
as_bayes_diagram.mvbrmsformula <- function(x, ...) stop("brms models with several outcomes are not supported yet.", call. = FALSE)

#' @export
as_bayes_diagram.brmsfit <- function(x, quiet = FALSE, ...) {
  no_extras(...)
  need_brms()
  notes <- note_keeper()
  st <- read_brms(x, notes$add)
  finish(build_diagram(st, notes$add), notes, quiet)
}

read_brms <- function(x, note) {
  b <- brms::brmsterms(x$formula)
  if (inherits(b, "mvbrmsterms")) stop("brms models with several outcomes are not supported yet.", call. = FALSE)
  if (length(b$nlpars)) stop("Non-linear brms formulas are not supported yet.", call. = FALSE)
  fam <- tolower(x$family$family)
  spec <- BRMS_FAMILIES[[fam]]
  if (is.null(spec)) stop("The brms family `", x$family$family, "` is not supported yet. Supported: ",
                          paste(names(BRMS_FAMILIES), collapse = ", "), ".", call. = FALSE)
  if (length(x$stanvars)) note("Extra Stan code given through `stanvars` is not drawn.")
  extra <- setdiff(names(b$adforms), c("trials", "weights", "cens"))
  if (length(extra)) stop("Response terms not supported yet: ", paste0(extra, "()", collapse = ", "), call. = FALSE)
  if ("weights" %in% names(b$adforms)) note("Observation weights are not drawn.")
  if ("cens" %in% names(b$adforms)) note("Censoring is not drawn.")

  if (identical(attr(x$formula$formula, "decomp"), "QR") || any(vapply(b$dpars, function(d) identical(d$decomp, "QR"), TRUE)))
    stop("Models with `decomp = \"QR\"` put their priors on transformed predictors, which cannot be drawn faithfully.", call. = FALSE)
  if (fam == "cumulative" && !identical(as.character(x$family$threshold), "flexible"))
    stop("Cumulative models with `threshold = \"", x$family$threshold, "\"` are not supported yet.", call. = FALSE)

  pr <- as.data.frame(x$prior)
  drawn <- c("b", "Intercept", "sd", "cor", "L", spec[[2]])
  dpar_of <- function(p) if (p == "mu") "" else p
  st <- list(); params <- list(); k_group <- 0
  for (slot in names(spec[[2]])) {
    p <- spec[[2]][[slot]]
    if (p == "trials") {
      t <- if (is.null(b$adforms$trials)) 1 else b$adforms$trials[[2]][[2]]
      params[[slot]] <- if (is.symbol(t)) column(as.character(t)) else if (is.numeric(t)) t else map_expr(t, function(v) if (is.symbol(v)) column(as.character(v)) else v)
      next
    }
    if (slot == "cutpoints") {
      rows <- pr[pr$class == "Intercept" & pr$dpar == "", ]
      priors <- lapply(rows$coef[nzchar(rows$coef)], function(cf) brms_prior(pr, "Intercept", cf))
      if (length(unique(priors)) == 1) st <- c(st, list(put_prior(quote(alpha[k]), priors[[1]], "k")))
      else st <- c(st, lapply(seq_along(priors), function(k) put_prior(make_var("alpha", list(k)), priors[[k]])))
      params[[slot]] <- quote(alpha)
      if (any(pr$class == "b" & pr$dpar == "" & nzchar(pr$coef))) note("brms sets the thresholds' prior for predictors that have been centred at their means.")
      next
    }
    d <- b$dpars[[p]]
    if (is.null(d)) {
      # not modelled: fixed, or one value with a prior
      fixed <- b$fdpars[[p]]$value
      if (!is.null(fixed)) { params[[slot]] <- as.numeric(fixed); next }
      params[[slot]] <- as.name(p)
      st <- c(st, list(put_prior(as.name(p), brms_prior(pr, p))))
      next
    }
    bad <- intersect(names(BRMS_TERMS), names(d))
    if (length(bad)) stop("Not supported yet in the formula for `", p, "`: ", paste(BRMS_TERMS[bad], collapse = "; "), ".", call. = FALSE)
    f <- brms_formula(d, p, pr, k_group, note)
    k_group <- f$k_group
    rhs <- unlink_with(d$family$link, add_up(f$terms))
    if (fam == "cumulative") rhs <- add_up(f$terms)
    st <- c(st, list(determ(make_var(p, list(row_i)), rhs, "i")), f$statements)
    params[[slot]] <- make_var(p, list(row_i))
  }
  # checked last, so that an unsupported term is named before its prior
  odd <- pr[nzchar(pr$prior) & !pr$class %in% drawn, ]
  if (nrow(odd)) stop("This prior is not supported yet: `", odd$prior[1], "`", if (nzchar(odd$class[1])) paste0(" (class ", odd$class[1], ")"), ".", call. = FALSE)
  dist <- spec[[1]]
  if (fam == "cumulative") {
    dist <- switch(x$family$link, logit = "ordinal_logit", probit = "ordinal", probit_approx = "ordinal",
                   stop("Cumulative models are supported with the logit and probit links only.", call. = FALSE))
    if ("disc" %in% names(b$dpars)) stop("A formula for `disc` is not supported yet.", call. = FALSE)
    disc <- b$fdpars$disc$value
    params$sd <- if (is.null(disc)) 1 else tidy_number(1 / as.numeric(disc))
    params <- params[c("mean", "sd", "cutpoints")]
  }
  known <- c(unname(spec[[2]]), "mu", if (fam == "cumulative") "disc")
  left <- setdiff(names(b$dpars), known)
  if (length(left)) stop("Formulas for these are not supported yet: ", paste(left, collapse = ", "), call. = FALSE)
  settle_names(c(list(outcome(b$respform[[2]], dist, params)), st), note)
}

brms_formula <- function(d, p, pr, k_group, note) {
  dp <- if (p == "mu") "" else p
  rows <- pr[pr$dpar == dp & pr$group == "", ]
  coefs <- rows$coef[rows$class == "b" & nzchar(rows$coef)]
  has_int <- any(rows$class == "Intercept" & !nzchar(rows$coef)) && !identical(d$family$family, "cumulative")
  priors <- stats::setNames(lapply(coefs, function(cf) brms_prior(pr, "b", cf, dp)), coefs)
  if (has_int) {
    priors$Intercept <- brms_prior(pr, "Intercept", "", dp)
    if (length(coefs)) note("brms sets the intercept's prior for predictors that have been centred at their means.")
  }
  base <- if (p == "mu") "beta" else paste0("beta_", p)
  out <- coef_statements(base, c(if (has_int) "Intercept", coefs), priors, note)
  terms <- out$terms; st <- out$statements
  if (!is.null(d[["offset"]])) {
    e <- d[["offset"]][[2]]
    offs <- find_calls(e, "offset")
    terms <- c(terms, lapply(offs, function(o) map_expr(o[[2]], function(v) if (is.symbol(v)) column(as.character(v)) else v)))
  }
  if (!is.null(d[["re"]])) for (r in seq_len(nrow(d[["re"]]))) {
    re <- d[["re"]][r, ]
    if (nzchar(re$type)) stop("Group effects on ", re$type, " terms are not supported yet.", call. = FALSE)
    if (!identical(as.character(re$gtype), "")) stop("Multi-membership terms, mm(), are not supported yet.", call. = FALSE)
    if (!is.na(re$id)) stop("Group effects shared between formulas, such as (1 | id | group), are not supported yet.", call. = FALSE)
    gc <- re$gcall[[1]]
    if (!is.null(gc$by) && !identical(gc$by, "")) stop("Group effects with `by` are not supported yet.", call. = FALSE)
    if (!is.null(gc$dist) && !identical(gc$dist, "gaussian")) stop("Group effects that are not normal are not supported yet.", call. = FALSE)
    if (!is.null(gc$cov) && !is.na(gc$cov) && nzchar(gc$cov)) stop("Group effects with a known covariance are not supported yet.", call. = FALSE)
    if (sum(d[["re"]]$group == re$group) > 1) stop("Several separate terms for the group `", re$group, "` are not supported yet.", call. = FALSE)
    g <- pr$coef[pr$class == "sd" & pr$group == re$group & pr$dpar == dp & nzchar(pr$coef)]
    sds <- stats::setNames(lapply(g, function(cf) brms_prior(pr, "sd", cf, dp, re$group)), g)
    corr <- if (isTRUE(re$cor) && length(g) > 1) brms_prior(pr, if ("L" %in% pr$class) "L" else "cor", "", "", re$group)
    k_group <- k_group + 1
    out <- group_statements(k_group, re$group, sds, corr)
    terms <- c(terms, out$terms); st <- c(st, out$statements)
  }
  if (!length(terms)) terms <- list(0)
  list(terms = terms, statements = st, k_group = k_group)
}

# The prior in force: the most specific row that has one.
brms_prior <- function(pr, class, coef = "", dpar = "", group = "") {
  rows <- pr[pr$class == class & pr$dpar == dpar, ]
  pick <- function(g, cf) { v <- rows[rows$group == g & rows$coef == cf, ]; if (nrow(v)) v[1, ] else NULL }
  tries <- list(pick(group, coef), pick(group, ""), pick("", coef), pick("", ""))
  txt <- ""
  for (t in tries) if (!is.null(t) && nzchar(t$prior) && t$prior != "(flat)") { txt <- t$prior; break }
  limit <- function(what) for (t in tries) if (!is.null(t) && !is.na(t[[what]]) && nzchar(t[[what]])) return(str2lang(t[[what]]))
  bounds <- list(); bounds$lower <- limit("lb"); bounds$upper <- limit("ub")
  if (!nzchar(txt)) return(list(dist = "flat", params = list(), bounds = if (length(bounds)) bounds))
  e <- str2lang(txt)
  spec <- if (is.call(e) && is.symbol(e[[1]])) STAN_PRIORS[[as.character(e[[1]])]]
  args <- lapply(as.list(e)[-1], map_expr, f = function(x) if (is.numeric(x)) tidy_long(x) else x)
  if (is.null(spec) || length(args) != length(spec[[2]]) || !is.null(names(args))) {
    stop("The prior `", txt, "` (class ", class, ") is not supported yet.", call. = FALSE)
  }
  half_form(spec[[1]], stats::setNames(args, spec[[2]])[names(get_dist(spec[[1]])$slots)], bounds)
}
