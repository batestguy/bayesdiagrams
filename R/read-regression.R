# Pieces shared by the brms and rstanarm readers. Both fit regressions, so both
# reduce to: an outcome distribution, one formula per modelled parameter,
# coefficients with priors, and group effects.

INVERSE_LINK <- list(
  identity = function(e) e, log = function(e) call("exp", e), logit = function(e) call("ilogit", e),
  probit = function(e) call("phi", e), probit_approx = function(e) call("phi", e),
  inverse = function(e) call("/", 1, call("(", e)), sqrt = function(e) call("^", call("(", e), 2),
  cloglog = function(e) bquote(1 - exp(-exp(.(e))))
)

unlink_with <- function(link, e) {
  f <- INVERSE_LINK[[link]]
  if (is.null(f)) stop("The link function `", link, "` is not supported yet.", call. = FALSE)
  f(e)
}

add_up <- function(terms) Reduce(function(a, b) call("+", a, b), terms)

row_i <- quote(i)

# Columns of the data are marked while the statements are built, because a
# column may have the same name as one of the model's own parameters.
MARK <- ".data."
column <- function(name, index = list(row_i)) make_var(paste0(MARK, name), index)
column_name <- function(name) as.name(paste0(MARK, name))

# Take the marks off, renaming any parameter that a column shares its name with.
settle_names <- function(st, note) {
  every <- unique(unlist(lapply(st, function(s) c(names_in(s$lhs), if (!is.null(s$shown)) names_in(s$shown), unlist(lapply(exprs_of(s), names_in)), s$loops))))
  marked <- startsWith(every, MARK)
  data <- substring(every[marked], nchar(MARK) + 1)
  ren <- stats::setNames(data, every[marked])
  # the letters that count rows and coefficients give way to a column
  for (l in intersect(c("i", "k"), data)) {
    new <- setdiff(c("n", "m", "l", "q", "s", "t", paste0(l, l)), c(every, data, unlist(ren)))[1]
    ren[[l]] <- new
    note(sprintf("The data has a column called `%s`, so %s are numbered by `%s`.", l, c(i = "rows", k = "coefficients")[[l]], new))
  }
  own <- setdiff(every[!marked], c("i", "k", ".all"))
  for (p in intersect(own, data)) {
    new <- paste0(p, "_par")
    while (new %in% c(every, data)) new <- paste0(new, "_")
    ren[[p]] <- new
    note(sprintf("The data has a column called `%s`, so the model's own `%s` is written `%s`.", p, p, new))
  }
  swap <- function(e) if (is.symbol(e) && as.character(e) %in% names(ren)) as.name(ren[[as.character(e)]]) else e
  lapply(st, function(s) {
    s <- map_statement(s, swap)
    s$loops <- unname(vapply(s$loops, function(l) if (l %in% names(ren)) ren[[l]] else l, ""))
    s
  })
}

# The outcome: y, or a transformed one such as log(y), which keeps its form.
outcome <- function(e, dist, params) {
  if (is.symbol(e)) return(stoch(column(as.character(e)), dist, params, "i"))
  if (length(find_calls(e, c("$", "[", "[[", "@")))) stop("The outcome `", expr_key(e), "` is not supported. Use a plain column name.", call. = FALSE)
  vars <- expr_vars(e)
  if (!length(vars)) stop("The outcome `", expr_key(e), "` uses no column of the data.", call. = FALSE)
  shown <- map_expr(e, function(x) if (is.symbol(x)) column(as.character(x)) else x)
  stoch(column(as.character(vars[[1]])), dist, params, "i", shown = shown)
}

# Coefficients of one formula. `priors` is a named list: coefficient -> a
# function making its "~" statement; "Intercept" comes first when present.
coef_statements <- function(name, coefs, priors, note) {
  terms <- list(); st <- list()
  if ("Intercept" %in% coefs) {
    b0 <- make_var(name, list(0))
    st <- list(put_prior(b0, priors$Intercept)); terms <- list(b0)
  }
  slopes <- setdiff(coefs, "Intercept")
  if (length(slopes) > 3 && length(unique(priors[slopes])) == 1) {
    k <- make_var(name, list(quote(k)))
    st <- c(st, list(put_prior(k, priors[[slopes[1]]], "k")))
    terms <- c(terms, list(call("sum_over", quote(k), call("*", k, column("x", list(row_i, quote(k)))))))
    note(paste0("These share one prior and are drawn as one, numbered by k: ", quote_names(slopes, 12), "."))
  } else for (s in slopes) {
    b <- make_var(name, list(column_name(s)))
    st <- c(st, list(put_prior(b, priors[[s]])))
    terms <- c(terms, list(call("*", b, column(s))))
  }
  list(terms = terms, statements = st)
}

put_prior <- function(lhs, prior, loops = character()) stoch(lhs, prior$dist, prior$params, loops, prior$bounds)

EFFECTS <- c("u", "v", "w", "r", "h")

# Group effects for one grouping factor.
#   sds: named list, coefficient -> prior statement pieces for its spread
#   correlated: joint distribution with covariance built from spreads and R
group_statements <- function(k, group, sds, corr = NULL, sd_expr = NULL, cov = NULL) {
  if (k > length(EFFECTS)) stop("Models with more than ", length(EFFECTS), " grouping terms are not supported.", call. = FALSE)
  u <- EFFECTS[k]
  tau <- if (k == 1) "tau" else paste0("tau_", u)
  g <- column_name(group)
  loop <- as.character(g)
  coefs <- names(sds)
  slot <- function(s) if (s == "Intercept") 0 else column_name(s)
  terms <- lapply(coefs, function(s) {
    v <- make_var(u, list(slot(s), column(group)))
    if (s == "Intercept") v else call("*", v, column(s))
  })
  st <- list()
  if (!is.null(corr) || !is.null(cov)) {
    S <- if (k == 1) "Sigma" else paste0("Sigma_", u)
    R <- if (k == 1) "R" else paste0("R_", u)
    st <- list(stoch(make_var(u, list(quote(.all), g)), "mv_normal", list(mean = 0, cov = as.name(S)), loop))
    if (!is.null(cov)) return(list(terms = terms, statements = c(st, cov(as.name(S)))))
    st <- c(st, list(determ(as.name(S), bquote(diag(.(as.name(tau))) * .(as.name(R)) * diag(.(as.name(tau))))),
                     put_prior(as.name(R), corr)))
  } else {
    for (s in coefs) {
      sd <- make_var(tau, list(slot(s)))
      st <- c(st, list(stoch(make_var(u, list(slot(s), g)), "normal",
                             list(mean = 0, sd = if (is.null(sd_expr)) sd else sd_expr(sd)), loop)))
    }
  }
  same <- length(coefs) > 1 && length(unique(sds)) == 1 && !is.null(corr)
  st <- c(st, if (same) list(put_prior(make_var(tau, list(quote(k))), sds[[1]], "k")) else
    lapply(coefs, function(s) put_prior(make_var(tau, list(slot(s))), sds[[s]])))
  list(terms = terms, statements = st)
}

# A number typed by a person is kept; a long one was worked out by a program.
tidy_long <- function(x) if (isTRUE(all.equal(x, signif(x, 7), tolerance = 1e-12))) x else tidy_number(x)

# Worked-out numbers get four significant digits, but never lose whole units.
tidy_number <- function(x) { x <- as.numeric(x); if (!is.finite(x) || x == 0) x else signif(x, max(4, ceiling(log10(abs(x))))) }
