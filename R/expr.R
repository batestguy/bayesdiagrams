# Helpers for walking R expressions. JAGS code and typed formulas both arrive as
# R calls, so these serve every reader.

is_call_to <- function(e, f) is.call(e) && is.symbol(e[[1]]) && as.character(e[[1]]) %in% f

# An empty subscript, as in p[] or x[, j], is stored as the name `.all`; R's own
# empty argument cannot be passed around safely.
is_missing_arg <- function(e) identical(e, quote(.all))

fill_missing <- function(e) {
  if (is.call(e)) for (i in seq_along(e)[-1]) {
    if (identical(e[[i]], quote(expr = ))) e[[i]] <- quote(.all) else if (is.call(e[[i]])) e[[i]] <- fill_missing(e[[i]])
  }
  e
}

var_name <- function(e) if (is.symbol(e)) as.character(e) else expr_key(e[[2]])

var_index <- function(e) if (is.symbol(e)) list() else as.list(e)[-(1:2)]

make_var <- function(name, index = list()) {
  if (length(index)) as.call(c(list(as.name("["), as.name(name)), index)) else as.name(name)
}

# Every variable in an expression, in reading order. Subscripts come after the
# variable they belong to, because a subscript can itself be a parameter.
expr_vars <- function(e, index = TRUE) {
  if (is_missing_arg(e)) return(list())
  if (is.symbol(e)) return(list(e))
  if (!is.call(e)) return(list())
  if (is_var(e)) return(c(list(e), if (index) unlist(lapply(var_index(e), expr_vars), recursive = FALSE)))
  if (is_call_to(e, "sum_over")) return(unlist(lapply(as.list(e)[-(1:2)], expr_vars, index = index), recursive = FALSE))
  unlist(lapply(as.list(e)[-1], expr_vars, index = index), recursive = FALSE)
}

# Rewrite an expression bottom-up.
map_expr <- function(e, f) {
  if (is_missing_arg(e)) return(e)
  if (is.call(e)) {
    for (i in seq_along(e)[-1]) if (!is_missing_arg(e[[i]])) e[[i]] <- map_expr(e[[i]], f)
  }
  f(e)
}

# Does a use of a variable, such as theta[s[i]], refer to the definition theta[s]?
# `from` and `to` are the loop ranges around the definition and around the use.
# They are known for JAGS code; for typed formulas they are NULL.
same_var <- function(def, use, loops, from = NULL, to = NULL) {
  if (!identical(var_name(def), var_name(use))) return(FALSE)
  d <- var_index(def); u <- var_index(use)
  if (!length(d) || !length(u)) return(TRUE)
  if (length(d) != length(u)) return(FALSE)
  if (!is.null(from) && !is.null(to)) return(could_set(def, use, from, to))
  all(mapply(function(a, b) {
    if (is_missing_arg(a) || is_missing_arg(b)) return(TRUE)
    if (any(vapply(expr_vars(a), var_name, "") %in% loops)) return(TRUE)
    # beta[1] feeds beta[1:3] and beta[j], but not beta[2:3]
    if (is.numeric(a) && !is.numeric(b)) return(is_call_to(b, ":") && may_overlap(list(a, a), as.list(b)[-1]) || !is_call_to(b, ":"))
    identical(expr_key(a), expr_key(b))
  }, d, u))
}

# The lowest and highest value a subscript can take, or NULL if not known.
index_range <- function(e, ranges) {
  if (is_call_to(e, ":")) return(list(e[[2]], e[[3]]))
  v <- expr_vars(e)
  if (any(!vapply(v, is.symbol, TRUE))) return(NULL) # theta[s[i]]: could be any
  moving <- intersect(unique(vapply(v, var_name, "")), names(ranges))
  if (!length(moving)) return(list(e, e))
  r <- ranges[[moving[1]]]
  if (length(moving) > 1 || !is_call_to(r, ":")) return(NULL)
  if (!(is.symbol(e) || (is_call_to(e, c("+", "-")) && length(e) == 3 && is.symbol(e[[2]]) && !length(expr_vars(e[[3]]))))) return(NULL)
  at <- function(x) if (is.symbol(e)) x else call(as.character(e[[1]]), call("(", x), e[[3]])
  list(at(r[[2]]), at(r[[3]]))
}

# FALSE only when the ranges are certain to be apart.
may_overlap <- function(a, b) {
  if (is.null(a) || is.null(b)) return(TRUE)
  !is_above(a[[1]], b[[2]]) && !is_above(b[[1]], a[[2]])
}

is_above <- function(x, y) { g <- difference(x, y); !is.null(g) && g > 0 }
# `facts` are expressions known to be 0 or more, such as K - 2 from a loop 2:K.
at_least <- function(x, y, facts = list()) {
  g <- difference(x, y)
  if (!is.null(g)) return(g >= 0)
  any(vapply(facts, function(f) { g <- difference(call("-", x, call("(", y)), f); !is.null(g) && g >= 0 }, TRUE))
}

# Every loop in the code is taken to run at least once.
loop_facts <- function(ranges) {
  r <- Filter(function(r) is_call_to(r, ":") && !any(names_in(r) %in% names(ranges)), ranges)
  lapply(unname(r), function(r) call("-", r[[3]], call("(", r[[2]])))
}

# Line up the subscripts of a definition with those of a use, one entry each:
#   set    lowest and highest value the definition gives this subscript
#   use    lowest and highest value it takes where it is used
#   point  the subscript as used
#   tied   TRUE if the subscript shares a letter with another, as in S[k, k - 1]
#   twin   the value it must then have, worked out from the other one
#   filled FALSE if `set` might be empty, as in 1:(i - 1) at i = 1
# Subscripts depend on each other: in L[i, j] with j in 1:(i - 1), the limit for
# j is worked out from the value i has in the use. NULL means not known.
line_up <- function(def, use, from, to) {
  d <- var_index(def); u <- var_index(use)
  held <- list()
  first <- list()
  for (p in seq_along(d)) {
    v <- if (is.symbol(d[[p]])) as.character(d[[p]]) else ""
    if (v %in% names(from) && is.null(first[[v]])) {
      first[[v]] <- p
      if (!is_slice(u[[p]])) held[[v]] <- u[[p]]
    }
  }
  put <- function(e) map_expr(e, function(x) if (is.symbol(x) && !is.null(held[[as.character(x)]])) held[[as.character(x)]] else x)
  lapply(seq_along(d), function(p) {
    a <- d[[p]]; b <- u[[p]]
    if (is_missing_arg(a) || is_missing_arg(b)) return(list())
    out <- list(use = index_range(b, to), point = if (!is_slice(b)) b, filled = TRUE)
    mine <- intersect(names_in(a), names(from))
    shared <- vapply(mine, function(v) !identical(first[[v]], p) && any(vapply(d[-p], function(o) v %in% names_in(o), TRUE)), TRUE)
    if (any(shared)) {
      out$tied <- TRUE
      if (all(mine %in% names(held))) {
        out$twin <- put(a)
        out$twin_use <- index_range(out$twin, to)
      }
    }
    r <- index_range(a, from)
    outer <- intersect(unlist(lapply(r, names_in)), names(from))
    if (length(setdiff(outer, names(held)))) r <- NULL
    if (length(r) && length(outer)) { r <- lapply(r, put); out$filled <- FALSE }
    out$set <- r
    out
  })
}

# Could the definition set the element that is used?
could_set <- function(def, use, from, to) {
  all(vapply(line_up(def, use, from, to), function(x) {
    pt <- if (!is.null(x$point)) list(x$point, x$point)
    tw <- if (!is.null(x$twin)) list(x$twin, x$twin)
    may_overlap(x$set, x$use) && may_overlap(x$set, pt) &&
      may_overlap(tw, pt) && may_overlap(tw, x$use) && may_overlap(x$twin_use, pt)
  }, TRUE))
}

# Is every element used, such as th[T], certain to come from this definition?
covers <- function(def, use, from, to) {
  d <- var_index(def)
  if (length(d) != length(var_index(use)) || !length(d)) return(FALSE)
  if (identical(expr_key(def), expr_key(use)) && length(from) && identical(from, to[names(from)])) return(TRUE)
  facts <- c(loop_facts(from), loop_facts(to))
  all(vapply(line_up(def, use, from, to), function(x) {
    if (isTRUE(x$tied)) return(!is.null(x$twin) && !is.null(x$point) && isTRUE(difference(x$twin, x$point) == 0))
    if (is.null(x$set)) return(FALSE)
    within <- function(a) !is.null(a) && at_least(a[[1]], x$set[[1]], facts) && at_least(x$set[[2]], a[[2]], facts)
    edge <- function(e) isTRUE(difference(e, x$set[[1]]) == 0) || isTRUE(difference(e, x$set[[2]]) == 0)
    within(x$use) || (!is.null(x$point) && within(list(x$point, x$point))) ||
      (x$filled && !is.null(x$use) && edge(x$use[[1]]) && edge(x$use[[2]]))
  }, TRUE))
}

# Is it known where the element is, but not certain that this definition sets it?
might_miss <- function(def, use, from, to) {
  if (is.null(from) || is.null(to) || !length(var_index(use))) return(FALSE)
  if (any(vapply(var_index(use), function(b) is.null(index_range(b, to)), TRUE))) return(FALSE) # tau[g[i]]
  !covers(def, use, from, to)
}

# Values of two expressions at a few made-up settings of their variables. Only
# the functions in `known` are worked out. Any other call, such as step(x - 10),
# is a value of its own: trying a few settings could miss that it ever changes.
probe <- function(a, b, known) {
  vars <- character()
  hide <- function(e) {
    if (is_missing_arg(e) || is.numeric(e)) return(e)
    if (is_var(e) || !is_call_to(e, known)) {
      vars <<- unique(c(vars, expr_key(e)))
      return(as.name(sprintf(".v%d", match(expr_key(e), vars))))
    }
    for (i in seq_along(e)[-1]) e[[i]] <- hide(e[[i]])
    e
  }
  a <- hide(a); b <- hide(b)
  out <- list()
  for (k in 1:4) {
    val <- stats::setNames(as.list(0.31 + 0.17 * k + 0.37 * (seq_along(vars) * k * 0.618) %% 2.3), sprintf(".v%d", seq_along(vars)))
    v <- c(safe_eval(a, val), safe_eval(b, val))
    if (length(v) != 2) return(NULL)
    out[[k]] <- v
  }
  do.call(rbind, out)
}

# Are two expressions equal whatever values their variables take?
same_value <- function(a, b) {
  p <- probe(a, b, c("+", "-", "*", "/", "^", "(", "pow", "sqrt", "exp", "log", "ilogit", "phi"))
  !is.null(p) && all(abs(p[, 1] - p[, 2]) <= 1e-8 * (1 + abs(p[, 1])))
}

# a - b when it is the same whatever the variables are, as in K - (K - 1).
difference <- function(a, b) {
  if (identical(expr_key(a), expr_key(b))) return(0)
  p <- probe(a, b, c("+", "-", "*", "("))
  if (is.null(p)) return(NULL)
  g <- p[, 1] - p[, 2]
  if (max(g) - min(g) < 1e-8) round(g[1], 6)
}

# Model code is data, so it is never run. Only these functions can be worked
# out, and only on plain numbers.
SAFE <- list2env(list(
  "+" = `+`, "-" = `-`, "*" = `*`, "/" = `/`, "^" = `^`, "(" = `(`, sqrt = sqrt, exp = exp, log = log, abs = abs,
  pow = function(a, b) a^b, equals = function(a, b) as.numeric(a == b), step = function(x) as.numeric(x >= 0),
  ilogit = stats::plogis, phi = stats::pnorm
), parent = emptyenv())

safe_eval <- function(e, values = list()) {
  v <- tryCatch(suppressWarnings(eval(e, values, SAFE)), error = function(x) NULL)
  if (is.numeric(v) && length(v) == 1 && is.finite(v)) as.numeric(v) else NULL
}

constant_value <- function(e) if (!is_missing_arg(e) && !length(expr_vars(e))) safe_eval(e)

count_ops <- function(e) {
  if (!is.call(e) || is_var(e)) return(0)
  self <- !is_call_to(e, "(")
  self + sum(vapply(as.list(e)[-1], count_ops, 0))
}
