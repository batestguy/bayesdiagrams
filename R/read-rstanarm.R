# rstanarm -> statements, from prior_summary() with the adjusted scales that
# were really used.

RSTANARM_FAMILIES <- list(
  gaussian = list("normal", "mean", "sd"), binomial = list("bernoulli", "prob", NULL), poisson = list("poisson", "rate", NULL),
  neg_binomial_2 = list("negative_binomial", "mean", "size"), Gamma = list("gamma_mean_shape", "mean", "shape")
)
AUX_NAMES <- c(sigma = "sigma", shape = "alpha", reciprocal_dispersion = "phi")

#' @export
as_bayes_diagram.stanreg <- function(x, quiet = FALSE, ...) {
  no_extras(...)
  if (!requireNamespace("rstanarm", quietly = TRUE)) stop("Install the rstanarm package to draw rstanarm models.", call. = FALSE)
  notes <- note_keeper()
  st <- read_rstanarm(x, notes$add)
  finish(build_diagram(st, notes$add), notes, quiet)
}

read_rstanarm <- function(x, note) {
  ok <- c("stan_glm", "stan_glm.nb", "stan_glmer", "stan_lmer", "stan_glmer.nb")
  if (!isTRUE(x$stan_function %in% ok)) stop("rstanarm models made with `", x$stan_function, "` are not supported yet. Supported: ",
                                             paste(ok, collapse = ", "), ".", call. = FALSE)
  fam <- RSTANARM_FAMILIES[[x$family$family]]
  if (is.null(fam)) stop("The family `", x$family$family, "` is not supported yet for rstanarm.", call. = FALSE)
  ps <- rstanarm::prior_summary(x)
  if (isTRUE(attr(ps, "QR"))) stop("Models fitted with `QR = TRUE` put their priors on transformed predictors, which cannot be drawn faithfully.", call. = FALSE)
  if (!is.null(x$offset) && any(x$offset != 0)) note("The model's offset is not drawn.")

  groups <- if (inherits(x, "lmerMod")) x$glmod$reTrms$cnms else list()
  coefs <- if (length(groups)) names(rstanarm::fixef(x)) else names(stats::coef(x))
  names(coefs) <- coefs
  coefs[coefs == "(Intercept)"] <- "Intercept"
  slopes <- setdiff(coefs, "Intercept")
  priors <- stats::setNames(lapply(seq_along(slopes), function(i) rstanarm_prior(ps$prior, i)), slopes)
  if ("Intercept" %in% coefs) {
    priors$Intercept <- rstanarm_prior(ps$prior_intercept, 1)
    if (length(slopes)) note("rstanarm sets the intercept's prior for predictors that have been centred at their means.")
  }
  out <- coef_statements("beta", unname(coefs), priors, note)
  terms <- out$terms; st <- out$statements

  aux <- NULL
  params <- stats::setNames(list(quote(mu[i])), fam[[2]])
  if (!is.null(fam[[3]])) {
    aux <- as.name(AUX_NAMES[[ps$prior_aux$aux_name]])
    params[[fam[[3]]]] <- aux
    a <- rstanarm_prior(ps$prior_aux, 1)
    a <- half_form(a$dist, a$params, list(lower = 0))
    st <- c(st, list(put_prior(aux, a)))
  }
  if (length(groups)) {
    cv <- ps$prior_covariance
    if (!identical(cv$dist, "decov")) stop("Only rstanarm's default type of covariance prior, decov(), is supported.", call. = FALSE)
    if (anyDuplicated(names(groups))) stop("Several separate terms for one group are not supported yet.", call. = FALSE)
    get <- function(what, k) tidy_number(rep_len(unlist(cv[[what]]), length(groups))[k])
    scaled <- x$family$family %in% c("gaussian", "Gamma", "neg_binomial_2")
    for (k in seq_along(groups)) {
      cf <- sub("^\\(Intercept\\)$", "Intercept", groups[[k]])
      spread <- list(dist = "gamma", params = list(shape = get("shape", k), rate = tidy_number(1 / get("scale", k))))
      if (length(cf) == 1) {
        g <- group_statements(k, names(groups)[k], stats::setNames(list(spread), cf),
                              sd_expr = if (scaled) function(tau) call("*", aux, tau))
        if (scaled) note(sprintf("rstanarm sets the spread of group effects relative to `%s`, so it is drawn as their product.", as.character(aux)))
      } else {
        g <- group_statements(k, names(groups)[k], stats::setNames(rep(list(spread), length(cf)), cf), cov = function(S) {
          list(stoch(S, "decov", list(regularization = get("regularization", k), concentration = get("concentration", k),
                                      shape = get("shape", k), scale = get("scale", k))))
        })
        note(paste0("`", names(groups)[k], "`: the covariance of its effects has rstanarm's decov prior, shown as decov(regularization, concentration, shape, scale)",
                    if (scaled) sprintf("; its scale is also multiplied by `%s`, which has no arrow", as.character(aux)), "."))
      }
      terms <- c(terms, g$terms); st <- c(st, g$statements)
    }
  }

  dist <- fam[[1]]
  resp <- stats::formula(x)[[2]]
  w <- stats::weights(x)
  y <- rstanarm::get_y(x)
  trials <- dist == "bernoulli" && (NCOL(y) == 2 || (is.numeric(y) && any(y > 0 & y < 1)))
  if (trials) {
    dist <- "binomial"
    if (is_call_to(resp, "cbind")) {
      size <- column("n"); resp <- resp[[2]]
    } else if (is.symbol(resp) && is.matrix(x$data[[as.character(resp)]])) {
      stop("The outcome `", expr_key(resp), "` is not supported. Write it as cbind(successes, failures).", call. = FALSE)
    } else {
      # a proportion, with the numbers of trials as weights: the count is binomial
      n <- x$call$weights
      if (!is.symbol(n) || startsWith(as.character(n), "..")) n <- quote(n)
      size <- column(as.character(n))
      resp <- call("*", n, if (is.symbol(resp)) resp else call("(", resp))
    }
    params <- list(size = size, prob = quote(mu[i]))
    note(sprintf("`%s[i]` is the number of trials in row i.", substring(var_name(size), nchar(MARK) + 1)))
  } else if (length(w) && any(w != 1)) note("Observation weights are not drawn.")
  first <- outcome(resp, dist, params)
  if (trials && is_call_to(resp, "*")) first$lhs <- expr_vars(first$shown[[3]])[[1]]
  settle_names(c(list(first, determ(quote(mu[i]), unlink_with(x$family$link, add_up(terms)), "i")), st), note)
}

rstanarm_prior <- function(p, i) {
  if (is.null(p) || is.null(p$dist) || is.na(p$dist)) return(list(dist = "flat", params = list()))
  at <- function(v) { v <- as.numeric(v); if (!length(v)) NULL else tidy_long(v[min(i, length(v))]) }
  sd <- if (!is.null(p$adjusted_scale)) tidy_number(at(p$adjusted_scale)) else at(p$scale)
  mean <- if (is.null(p$location)) 0 else at(p$location)
  switch(p$dist,
    normal = list(dist = "normal", params = list(mean = mean, sd = sd)),
    student_t = list(dist = "student_t", params = list(df = at(p$df), mean = mean, sd = sd)),
    cauchy = list(dist = "cauchy", params = list(mean = mean, sd = sd)),
    laplace = list(dist = "laplace", params = list(mean = mean, sd = sd)),
    exponential = list(dist = "exponential", params = list(rate = if (is.null(sd)) at(p$rate) else tidy_number(1 / sd))),
    stop("The rstanarm prior `", p$dist, "` is not supported yet.", call. = FALSE))
}
