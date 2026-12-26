# JAGS code -> statements. The body of a JAGS model is nearly valid R, so once
# truncation is rewritten R's own parser does the work.

#' JAGS model code
#'
#' Marks text, or the contents of a file, as a JAGS model so that
#' [as_bayes_diagram()] can draw it. JAGS itself is not needed.
#'
#' @param x A file name, or the model code as text.
#' @return An object to pass to [as_bayes_diagram()].
#' @examples
#' m <- jags_model("model {
#'   for (i in 1:N) { y[i] ~ dnorm(mu, 1 / sigma^2) }
#'   mu ~ dnorm(0, 1 / 100^2)
#'   sigma ~ dunif(0, 100)
#' }")
#' as_bayes_diagram(m)
#' @export
jags_model <- function(x) {
  if (!is.character(x) || !length(x)) stop("`x` must be a file name or model code.", call. = FALSE)
  if (length(x) == 1 && !grepl("[{\n]", x)) {
    if (!file.exists(x)) stop("There is no file called `", x, "`.", call. = FALSE)
    x <- readLines(x, warn = FALSE)
  }
  structure(list(code = paste(x, collapse = "\n")), class = "jags_model")
}

# The text between the braces of a named block, or NULL.
jags_block <- function(code, block) {
  m <- regexpr(paste0("(^|[^[:alnum:]_.])", block, "\\s*\\{"), code, perl = TRUE)
  if (m < 0) return(NULL)
  start <- m + attr(m, "match.length")
  ch <- strsplit(substring(code, start), "")[[1]]
  end <- which(1 + cumsum((ch == "{") - (ch == "}")) == 0)[1]
  if (is.na(end)) stop("The ", block, " block is missing a closing brace.", call. = FALSE)
  substr(code, start, start + end - 2)
}

# JAGS lets statements follow one another with nothing between them; R needs a
# line break. Outside brackets, a word straight after a finished term starts one.
split_statements <- function(body) {
  ch <- strsplit(body, "")[[1]]
  depth <- cumsum((ch %in% c("(", "[")) - (ch %in% c(")", "]")))
  space <- grepl("[[:space:]]", ch)
  last <- "" # last character that is not a space
  for (i in seq_along(ch)) {
    if (space[i]) next
    if (i > 1 && space[i - 1] && depth[i] == 0 && grepl("[[:alpha:].]", ch[i]) && grepl("[[:alnum:]_.)}\\]]", last, perl = TRUE)) ch[i - 1] <- "\n"
    last <- ch[i]
  }
  paste(ch, collapse = "")
}

parse_jags <- function(code) {
  code <- gsub("/\\*.*?\\*/", " ", gsub("#[^\n]*", "", code), perl = TRUE)
  body <- jags_block(code, "model")
  if (is.null(body)) stop("No `model { ... }` block found in the JAGS code.", call. = FALSE)
  # dnorm(0, 1) T(0, )  ->  dnorm(0, 1) %T% .bounds(0, )
  body <- gsub("\\)\\s*[TI]\\s*\\(", ") %T% .bounds(", body)
  body <- gsub("\\s*\n\\s*([-+*/^])", " \\1", body, perl = TRUE) # an operator at the start of a line carries on the last one
  body <- split_statements(body)
  ex <- tryCatch(parse(text = body, keep.source = FALSE),
                 error = function(e) stop("The JAGS code could not be read: ", conditionMessage(e), call. = FALSE))
  list(body = lapply(as.list(ex), fill_missing), data = !is.null(jags_block(code, "data")))
}

LINKS <- c(logit = "ilogit", log = "exp", probit = "phi", cloglog = "icloglog")

jags_statements <- function(body, loops = character(), ranges = list()) {
  out <- list()
  for (e in body) {
    if (is_call_to(e, "{")) out <- c(out, jags_statements(as.list(e)[-1], loops, ranges))
    else if (is_call_to(e, "for")) {
      inner <- if (is_call_to(e[[4]], "{")) as.list(e[[4]])[-1] else list(e[[4]])
      r <- ranges; r[[as.character(e[[2]])]] <- e[[3]]
      out <- c(out, jags_statements(inner, c(loops, as.character(e[[2]])), r))
    } else if (is_call_to(e, "~")) {
      if (!is_var(e[[2]])) stop("Cannot read `", expr_key(e), "`.", call. = FALSE)
      out <- c(out, list(c(jags_dist(e[[3]]), list(lhs = e[[2]], rel = "~", loops = used_loops(e[[2]], loops), ranges = ranges))))
    } else if (is_call_to(e, c("<-", "="))) {
      lhs <- e[[2]]; rhs <- e[[3]]
      if (!is_var(lhs)) {
        if (!is_call_to(lhs, names(LINKS))) stop("Cannot read `", expr_key(e), "`.", call. = FALSE)
        rhs <- call(LINKS[[as.character(lhs[[1]])]], rhs); lhs <- lhs[[2]]
      }
      out <- c(out, list(c(determ(lhs, rhs, used_loops(lhs, loops)), list(ranges = ranges))))
    } else stop("Cannot read `", expr_key(e), "` in the JAGS model.", call. = FALSE)
  }
  out
}

used_loops <- function(lhs, loops) {
  v <- vapply(unlist(lapply(var_index(lhs), expr_vars), recursive = FALSE), var_name, "")
  loops[loops %in% v]
}

# name, and the parameters in JAGS order. "prec" and "rate_of_scale" are JAGS's
# own ways to give a width; they are converted so the picture shows a width.
JAGS_DISTS <- list(
  dnorm = list("normal", c("mean", "prec")), dt = list("student_t", c("mean", "prec", "df")),
  dlnorm = list("lognormal", c("mean", "prec")), ddexp = list("laplace", c("mean", "inv")),
  dlogis = list("logistic", c("mean", "inv")), dmnorm = list("mv_normal", c("mean", "invcov")),
  dmnorm.vcov = list("mv_normal", c("mean", "cov")), dunif = list("uniform", c("low", "high")),
  dexp = list("exponential", "rate"), dgamma = list("gamma", c("shape", "rate")),
  dbeta = list("beta", c("a", "b")), dweib = list("weibull_rate", c("shape", "rate")),
  dweibull = list("weibull_rate", c("shape", "rate")), dpar = list("pareto", c("shape", "low")),
  dchisqr = list("chi_squared", "df"), dchisq = list("chi_squared", "df"), dbern = list("bernoulli", "prob"),
  dbin = list("binomial", c("prob", "size")), dbinom = list("binomial", c("prob", "size")),
  dpois = list("poisson", "rate"), dnegbin = list("negative_binomial_prob", c("prob", "size")),
  dnbinom = list("negative_binomial_prob", c("prob", "size")), dcat = list("categorical", "prob"),
  dmulti = list("multinomial", c("prob", "size")), ddirch = list("dirichlet", "a"), ddirich = list("dirichlet", "a"),
  dwish = list("wishart_rate", c("rate", "df")), dinterval = list("interval", c("x", "cuts"))
)

jags_dist <- function(e) {
  bounds <- NULL
  if (is_call_to(e, "%T%")) {
    b <- as.list(e[[3]])[-1]
    if (length(b) != 2) stop("Truncation needs two limits, as in T(0, ).", call. = FALSE)
    names(b) <- c("lower", "upper")
    bounds <- b[!vapply(b, is_missing_arg, TRUE)]
    e <- e[[2]]
  }
  name <- if (is.call(e)) expr_key(e[[1]]) else expr_key(e)
  spec <- JAGS_DISTS[[name]]
  if (is.null(spec)) stop("The JAGS distribution `", name, "` is not supported yet. ",
                          "Supported: ", paste(names(JAGS_DISTS), collapse = ", "), ".", call. = FALSE)
  args <- as.list(e)[-1]
  if (length(args) != length(spec[[2]])) stop("`", name, "` needs ", length(spec[[2]]), " parameter(s).", call. = FALSE)
  names(args) <- spec[[2]]
  list(dist = spec[[1]], params = args, bounds = if (length(bounds)) bounds)
}

read_jags <- function(code, simplify, notes) {
  if (grepl("(^|\\s|\\})parameters\\s*\\{", gsub("(?s)/\\*.*?\\*/|#[^\n]*", " ", code, perl = TRUE))) stop("This looks like Stan code, which cannot be read. Type the model with bayes_diagram() instead.", call. = FALSE)
  p <- parse_jags(code)
  if (p$data) notes$add("The data block only prepares the data, so it is not drawn.")
  simplify_jags(jags_statements(p$body), simplify, notes$add)
}

# ---- entry points ------------------------------------------------------------

#' Draw an existing model
#'
#' Turns a model you already have into a diagram: JAGS code, or a model from
#' rjags, runjags, R2jags, brms or rstanarm.
#'
#' @param x The model. JAGS code goes through [jags_model()] first. For brms,
#'   either a fitted model or a formula together with `data`.
#' @param simplify For JAGS: rewrite computational details the way a person
#'   would write them. `TRUE` for all, `FALSE` for none, or any of
#'   `"precision"` (show standard deviations, not precisions),
#'   `"shape"` (show beta and gamma by mode or mean when the code computes their
#'   parameters from one), `"shift"` (fold `kappa <- kappaMinusTwo + 2` into its
#'   prior), `"sums"`, `"ordinal"`, `"constants"`, `"derived"` (hide quantities
#'   that only report results) and `"names"` (`sIdx` becomes `s`).
#' @param quiet If `TRUE`, do not report what was changed or left out.
#' @param ... Passed to methods.
#' @return A `bayes_diagram`. The changes and omissions it reports are also kept in
#'   its `notes`.
#' @details The aim is that anything that cannot be drawn faithfully stops with a
#'   message naming it, and anything changed or left out is reported. The model
#'   code is only read, never run, and every loop is taken to run at least once. Numbers that had to be worked out, such as a
#'   standard deviation from a precision, are rounded to four significant digits.
#'   Two JAGS changes happen even with `simplify = FALSE`: a formula used as a
#'   parameter gets a name and a line of its own, and `dinterval()` lines are
#'   left out. Check the diagram against the model before publishing it.
#' @examples
#' f <- system.file("examples", "robust-regression.txt", package = "bayesdiagrams")
#' as_bayes_diagram(jags_model(f))
#' @export
as_bayes_diagram <- function(x, ...) UseMethod("as_bayes_diagram")

# A misspelt argument must not be ignored.
no_extras <- function(...) {
  x <- names(list(...))
  if (...length()) stop("Unknown argument", if (length(x)) paste0(": ", paste0("`", x, "`", collapse = ", ")), ".", call. = FALSE)
}

#' @export
as_bayes_diagram.default <- function(x, ...) {
  stop("Cannot draw an object of class `", class(x)[1], "`. Use JAGS code via jags_model(), a brms or rstanarm ",
       "model, or type the model with bayes_diagram().", call. = FALSE)
}

#' @export
as_bayes_diagram.bayes_diagram <- function(x, ...) x

#' @export
as_bayes_diagram.character <- function(x, ...) as_bayes_diagram(jags_model(x), ...)

#' @rdname as_bayes_diagram
#' @export
as_bayes_diagram.jags_model <- function(x, simplify = TRUE, quiet = FALSE, ...) {
  no_extras(...)
  notes <- note_keeper()
  st <- read_jags(x$code, simplify, notes)
  d <- build_diagram(st, notes$add)
  # a quantity that acts on another one must have an arrow or a note
  used <- function(src) vapply(st[unique(unlist(Map(setdiff, src, seq_along(src))))], function(s) expr_key(s$lhs), "")
  acts <- used(feeds(st, sure = TRUE))
  if (length(idle <- setdiff(used(feeds(st)), acts))) notes$add(paste0("Nothing in the model uses ", quote_names(idle), "."))
  loose <- intersect(sub("^leaf:", "", grep("^leaf:", names(d$nodes), value = TRUE)), acts)
  loose <- loose[!vapply(loose, function(id) any(startsWith(notes$get(), paste0("`", id, "` depends on its own"))), TRUE)]
  if (length(loose)) stop("Internal problem: no arrow could be drawn from ", quote_names(loose), ". Please report it.", call. = FALSE)
  finish(d, notes, quiet)
}

# rjags
#' @export
as_bayes_diagram.jags <- function(x, ...) as_bayes_diagram(jags_model(c(x$model(), "")), ...)

# runjags
#' @export
as_bayes_diagram.runjags <- function(x, ...) as_bayes_diagram(jags_model(c(as.character(x$model), "")), ...)

# R2jags
#' @export
as_bayes_diagram.rjags <- function(x, ...) as_bayes_diagram(x$model, ...)
