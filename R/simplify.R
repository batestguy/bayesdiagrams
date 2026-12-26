# JAGS code spells out things a reader does not want to see. Each rule here
# rewrites statements without changing the model, and says what it did.

RULES <- c("names", "constants", "derived", "ordinal", "precision", "shape", "shift", "sums")

simplify_jags <- function(st, simplify, note) {
  on <- if (isTRUE(simplify)) RULES else if (isFALSE(simplify)) character() else simplify
  if (length(bad <- setdiff(on, RULES))) stop("Unknown simplification: ", paste(bad, collapse = ", "),
                                              ". Choose from: ", paste(RULES, collapse = ", "), call. = FALSE)
  st <- drop_interval(st, note)
  if (!any(vapply(st, function(s) s$rel == "~", TRUE))) stop("This model has no `~` lines, so there is nothing to draw.", call. = FALSE)
  if ("names" %in% on) st <- short_indices(st, note)
  drawn <- vapply(st, function(s) if (s$rel == "~") var_name(s$lhs) else "", "")
  limits <- unlist(lapply(st, function(s) lapply(s$ranges, function(r) if (!length(find_calls(r, c("length", "dim")))) names_in(r))))
  if (length(both <- intersect(limits, drawn))) note(paste0(quote_names(both), " sets how far a loop runs; that link is not drawn."))
  before <- unused(st)
  if ("constants" %in% on) st <- fold_constants(st, note)
  if ("derived" %in% on) st <- drop_derived(st, note)
  if ("ordinal" %in% on) st <- find_ordinal(st, note)
  if ("shape" %in% on) st <- find_shapes(st, note)
  st <- to_widths(st, "precision" %in% on, note)
  if ("shift" %in% on) st <- fold_shifts(st, note)
  st <- tidy_slices(st)
  if ("sums" %in% on) st <- fold_sums(st, note)
  if ("derived" %in% on) st <- drop_derived(st, function(m) NULL) # leftovers from the rules above
  if (any(vapply(st, function(s) any(vapply(exprs_of(s), function(e) any(lengths(find_calls(e, "pnorm")) == 4), TRUE)), TRUE)))
    note("In a formula, \u03a6(x, m, t) is the normal probability below x for mean m and precision t, as in the code.")
  lost <- setdiff(unused(st), before)
  if (length(lost)) stop("Internal problem: simplifying this model lost the link from ", quote_names(lost),
                         ". Try `simplify = FALSE`, and please report it.", call. = FALSE)
  lapply(st, function(s) {
    if (s$rel == "~") {
      if (s$dist == "student_t" && isTRUE(is_one(s$params$df))) {
        s$dist <- "cauchy"; s$params$df <- NULL
        note("A t distribution with 1 degree of freedom is shown under its other name, Cauchy.")
      }
      h <- half_form(s$dist, s$params, s$bounds)
      if (h$dist != s$dist) note("A distribution centred at 0 and cut off below 0 is shown as a half distribution.")
      if (s$dist %in% c("categorical", "multinomial") && scaled_by_jags(s$params$prob, st)) {
        note(sprintf("JAGS rescales the values given to `%s` so that they add up to 1.", deparse_plain(s$params$prob)))
      }
      s$dist <- h$dist; s["bounds"] <- list(h$bounds)
      s$params <- h$params[intersect(names(get_dist(h$dist)$slots), names(h$params))]
    }
    s
  })
}

# Random quantities with no effect on another one. Rewriting must never add to
# these: that would mean a link has been lost.
unused <- function(st) {
  st <- drop_derived(tidy_slices(st), function(m) NULL)
  used <- unique(unlist(feeds(st)))
  vapply(st[setdiff(seq_along(st), used)], function(s) expr_key(s$lhs), "")
}

# Softmax: probabilities written as exp(...) are not yet probabilities.
scaled_by_jags <- function(p, st) {
  if (is.null(p) || !is_var(p)) return(FALSE)
  any(vapply(st, function(d) d$rel == "=" && var_name(d$lhs) == var_name(p) && is_call_to(d$rhs, "exp"), TRUE))
}

is_one <- function(e) is.numeric(e) && e == 1

exprs_of <- function(s) if (s$rel == "~") c(s$params, s$bounds) else list(rhs = s$rhs)

map_statement <- function(s, f) {
  s$lhs <- map_expr(s$lhs, f)
  if (!is.null(s$shown)) s$shown <- map_expr(s$shown, f)
  if (s$rel == "~") {
    s$params <- lapply(s$params, map_expr, f = f)
    if (length(s$bounds)) s$bounds <- lapply(s$bounds, map_expr, f = f)
  } else s$rhs <- map_expr(s$rhs, f)
  if (length(s$ranges)) s$ranges <- lapply(s$ranges, map_expr, f = f)
  s
}

names_in <- function(e) vapply(expr_vars(e), var_name, "")

quote_names <- function(x, max = 6) {
  x <- unique(x)
  paste0(paste0("`", utils::head(x, max), "`", collapse = ", "), if (length(x) > max) paste(" and", length(x) - max, "more"))
}

drop_interval <- function(st, note) {
  k <- vapply(st, function(s) s$rel == "~" && s$dist == "interval", TRUE)
  if (any(k)) note(paste0("Censoring or binning is not drawn: ", quote_names(vapply(st[k], function(s) expr_key(s$lhs), "")),
                          " only records which interval a value fell in."))
  # an outcome made by cutting at estimated thresholds is part of the model
  for (s in st[k]) {
    s$params$x <- NULL
    all_st <- c(list(s), st)
    src <- feeds(all_st)
    seen <- 1; todo <- src[[1]]
    while (length(todo <- setdiff(todo, seen))) {
      seen <- c(seen, todo)
      todo <- unlist(src[todo[vapply(all_st[todo], function(d) d$rel == "=", TRUE)]])
    }
    who <- vapply(Filter(function(d) d$rel == "~", all_st[seen[-1]]), function(d) expr_key(d$lhs), "")
    if (length(who)) stop("`", expr_key(s$lhs), "` is made by dinterval() with limits that depend on ", quote_names(who),
                                   ". That is not supported yet.", call. = FALSE)
  }
  st[!k]
}

short_indices <- function(st, note) {
  loops <- unique(unlist(lapply(st, `[[`, "loops")))
  short <- sub("(Idx|Index|_idx|_index|\\.idx)([0-9]*)$", "\\2", loops)
  taken <- unique(unlist(lapply(st, function(s) c(var_name(s$lhs), unlist(lapply(exprs_of(s), names_in))))))
  ok <- short != loops & nzchar(short) & !short %in% taken & !duplicated(short) & !grepl("^[0-9]", short)
  ren <- stats::setNames(short[ok], loops[ok])
  if (!length(ren)) return(st)
  note(paste0("Shortened subscripts: ", paste0("`", names(ren), "` to `", ren, "`", collapse = ", "), "."))
  lapply(st, function(s) {
    s <- map_statement(s, function(e) if (is.symbol(e) && as.character(e) %in% names(ren)) as.name(ren[[as.character(e)]]) else e)
    s$loops <- ifelse(s$loops %in% names(ren), ren[s$loops], s$loops)
    s$loops <- unname(as.character(s$loops))
    names(s$ranges) <- unname(ifelse(names(s$ranges) %in% names(ren), ren[names(s$ranges)], names(s$ranges)))
    s
  })
}

# Which statements a statement draws on.
feeds <- function(st, sure = FALSE) {
  lapply(st, function(s) {
    vars <- Filter(function(v) !is_counter(v, s), unlist(lapply(exprs_of(s), expr_vars), recursive = FALSE))
    which(vapply(st, function(d) any(vapply(vars, function(v) {
      same_var(d$lhs, v, d$loops, d$ranges, s$ranges) && !(sure && ruled_out(d, v, s, st))
    }, TRUE)), TRUE))
  })
}

# Inside `for (k in ...)`, a bare k is the counter, even if the model also has a
# quantity called k.
is_counter <- function(v, s) is.symbol(v) && as.character(v) %in% names(s$ranges)

# Each element is set once, so a definition sure to hold it rules out the rest.
ruled_out <- function(d, v, s, st) {
  !covers(d$lhs, v, d$ranges, s$ranges) &&
    any(vapply(st, function(n) var_name(n$lhs) == var_name(v) && covers(n$lhs, v, n$ranges, s$ranges), TRUE))
}

fold_constants <- function(st, note) {
  src <- feeds(st)
  const <- vapply(st, function(s) s$rel == "=", TRUE)
  repeat {
    new <- const & vapply(src, function(k) all(const[k]), TRUE)
    if (identical(new, const)) break
    const <- new
  }
  if (!any(const)) return(st)
  # a constant that is only used by constants is of no interest; plain values
  # with a fixed name are written in directly, but only where no other line
  # could be the one that sets the element, as with b[j] in two loops
  plain <- which(const & vapply(st, function(s) is.numeric(s$rhs) || is.symbol(s$rhs), TRUE))
  key <- vapply(st, function(s) expr_key(s$lhs), "")
  pass <- 0
  repeat {
    if ((pass <- pass + 1) > length(st) + 1) stop("These depend on each other in a circle: ", quote_names(key[plain]), ".", call. = FALSE)
    old <- st
    value <- function(e, s) {
      if (!is_var(e) || is_counter(e, s) || !length(k <- plain[key[plain] == expr_key(e)])) return(e)
      hit <- which(vapply(old, function(d) same_var(d$lhs, e, d$loops, d$ranges, s$ranges), TRUE))
      if (length(hit) != 1 || !hit %in% k || might_miss(old[[hit]]$lhs, e, old[[hit]]$ranges, s$ranges)) return(e)
      old[[hit]]$rhs
    }
    st <- lapply(old, function(s) {
      new <- map_statement(s, function(e) value(e, s))
      new$lhs <- s$lhs
      new
    })
    if (identical(st, old)) break
  }
  keep <- st[!const]
  shown <- unlist(lapply(keep, function(s) unlist(lapply(exprs_of(s), names_in))))
  random <- vapply(keep, function(s) var_name(s$lhs), "")
  left <- st[const & vapply(st, function(s) var_name(s$lhs) %in% c(shown, random), TRUE)]
  fixed <- Filter(function(s) var_name(s$lhs) %in% random, left)
  if (length(fixed)) note(paste0("Held fixed in the code, not drawn: ", paste(vapply(fixed, function(s) {
    where <- s$ranges[names(s$ranges) %in% unlist(lapply(var_index(s$lhs), names_in))]
    paste0("`", expr_key(s$lhs), " = ", expr_key(s$rhs), "`",
           if (length(where)) paste0(" for ", paste0("`", names(where), "` in `", vapply(where, expr_key, ""), "`", collapse = " and ")))
  }, ""), collapse = ", "), "."))
  # the lines that remain do not set every element of these: `partial` holds
  # the constant lines that set the rest
  keep <- lapply(keep, function(s) { s$partial <- Filter(function(f) var_name(f$lhs) == var_name(s$lhs), fixed); s })
  named <- Filter(function(s) !var_name(s$lhs) %in% random, left)
  if (length(named)) note(paste0("Constants shown by name; their values are in the code: ",
                                 quote_names(vapply(named, function(s) var_name(s$lhs), "")), "."))
  keep
}

drop_derived <- function(st, note) {
  src <- feeds(st)
  keep <- vapply(st, function(s) s$rel == "~", TRUE)
  repeat {
    new <- keep; new[unlist(src[keep])] <- TRUE
    if (identical(new, keep)) break
    keep <- new
  }
  if (any(!keep)) note(paste0("Left out quantities that only report results: ",
                              quote_names(vapply(st[!keep], function(s) var_name(s$lhs), "")), "."))
  st[keep]
}

# ---- looking up definitions --------------------------------------------------

# If `e` is a variable defined by `=`, its formula with subscripts filled in.
# NULL if another line, or the data, could also be what sets `e`.
definition <- function(e, st, ranges) {
  if (!is_var(e)) return(NULL)
  hit <- Filter(function(d) same_var(d$lhs, e, d$loops, d$ranges, ranges), st)
  if (length(hit) != 1 || hit[[1]]$rel != "=") return(NULL)
  d <- hit[[1]]
  if (might_miss(d$lhs, e, d$ranges, ranges) || (length(d$partial) > 0 && !covers(d$lhs, e, d$ranges, ranges))) return(NULL)
  fill_definition(d, e)
}

fill_definition <- function(d, e) {
  from <- var_index(d$lhs); to <- var_index(e)
  if (length(from) != length(to)) return(NULL)
  put <- list()
  for (i in seq_along(from)) {
    if (is.symbol(from[[i]]) && as.character(from[[i]]) %in% d$loops) put[[as.character(from[[i]])]] <- to[[i]]
    else if (!identical(expr_key(from[[i]]), expr_key(to[[i]]))) return(NULL) # tau[1] says nothing about tau[g[i]]
  }
  map_expr(d$rhs, function(x) if (is.symbol(x) && !is.null(put[[as.character(x)]])) put[[as.character(x)]] else x)
}

# ---- widths ------------------------------------------------------------------

as_pow <- function(e) if (is_call_to(e, "pow") && length(e) == 3) call("^", e[[2]], e[[3]]) else e

# The square root of `e` when it is a perfect square, else NULL.
exact_root <- function(e) {
  e <- as_pow(strip_parens(e))
  if (!is.null(v <- constant_value(e))) return(if (v >= 0) tidy_number(sqrt(v)))
  if (is_call_to(e, "^")) {
    p <- constant_value(e[[3]])
    if (!is.null(p) && p == 2) return(strip_parens(e[[2]]))
  }
  if (is_call_to(e, "*") && identical(e[[2]], e[[3]])) return(e[[2]])
  if (is_call_to(e, c("*", "/"))) {
    a <- exact_root(e[[2]]); b <- exact_root(e[[3]])
    if (!is.null(a) && !is.null(b)) return(as.call(list(e[[1]], a, group_if(b, is_call_to(e, "/")))))
  }
  NULL
}

group_if <- function(e, need) if (need && is_call_to(e, c("+", "-", "*", "/"))) call("(", e) else e

width_from_precision <- function(e) {
  e <- as_pow(strip_parens(e))
  if (!is.null(v <- constant_value(e)) && v > 0) return(tidy_number(1 / sqrt(v)))
  if (is_call_to(e, "^") && isTRUE(constant_value(e[[3]]) == -2)) return(strip_parens(e[[2]]))
  if (is_call_to(e, "/")) {
    top <- exact_root(e[[2]]); under <- strip_parens(e[[3]])
    root <- exact_root(under)
    if (is_one(top)) return(if (!is.null(root)) root else call("sqrt", under))
    if (!is.null(top) && !is.null(root)) return(call("/", root, group_if(top, TRUE)))
  }
  if (!is.null(r <- exact_root(e))) return(call("/", 1, group_if(r, TRUE)))
  call("/", 1, call("sqrt", e))
}

to_widths <- function(st, tidy, note) {
  changed <- FALSE
  out <- lapply(st, function(s) {
    if (s$rel != "~") return(s)
    if (!is.null(p <- s$params[["prec"]])) {
      if (tidy) {
        d <- definition(p, st, s$ranges)
        if (!is.null(d)) p <- d
        changed <<- TRUE
        s$params$sd <- width_from_precision(p)
      } else s$params$sd <- call("/", 1, call("sqrt", p))
      s$params[["prec"]] <- NULL
    }
    if (!is.null(p <- s$params[["inv"]])) {
      s$params$sd <- if (is_call_to(p, "/") && is_one(p[[2]])) strip_parens(p[[3]]) else call("/", 1, group_if(p, TRUE))
      s$params[["inv"]] <- NULL
    }
    if (!is.null(p <- s$params[["invcov"]])) { s$params$cov <- call("^", p, -1); s$params[["invcov"]] <- NULL }
    s
  })
  if (changed) note("JAGS gives normal and t distributions a precision; the diagram shows the standard deviation or scale instead.")
  out
}

# ---- beta and gamma by mode or mean ------------------------------------------

find_shapes <- function(st, note) {
  lapply(st, function(s) {
    open_up <- function(e) { d <- definition(strip_parens(e), st, s$ranges); if (is.null(d)) e else d }
    if (s$rel != "~" || !s$dist %in% c("beta", "gamma")) return(s)
    a <- open_up(s$params[[1]]); b <- open_up(s$params[[2]])
    if (s$dist == "gamma") a <- map_expr(a, function(x) if (identical(x, s$params[[2]])) call("(", b) else x)
    vars <- expr_vars(a, FALSE)
    if (!length(vars)) return(s)
    hit <- NULL
    if (s$dist == "beta") {
      # a = m * (k - 2) + 1  or  a = m * k
      p <- strip_parens(a)
      if (is_call_to(p, "+") && is_one(p[[3]])) {
        q <- strip_parens(p[[2]])
        if (is_call_to(q, "*")) for (o in list(2:3, 3:2)) {
          m <- strip_parens(q[[o[1]]]); k <- strip_parens(q[[o[2]]])
          if (is_call_to(k, "-") && length(k) == 3 && isTRUE(k[[3]] == 2)) {
            k <- strip_parens(k[[2]])
            if (same_value(b, bquote((1 - (.(m))) * ((.(k)) - 2) + 1))) hit <- list("beta_mode", list(mode = m, concentration = k))
          }
        }
      } else if (is_call_to(p, "*")) for (o in list(2:3, 3:2)) {
        m <- strip_parens(p[[o[1]]]); k <- strip_parens(p[[o[2]]])
        if (is.null(hit) && same_value(b, bquote((1 - (.(m))) * (.(k))))) hit <- list("beta_mean", list(mean = m, concentration = k))
      }
    } else {
      vars <- vars[!duplicated(vapply(vars, expr_key, ""))]
      for (m in vars) for (w in vars) if (is.null(hit) && !identical(m, w)) {
        rate <- bquote((.(m) + sqrt(.(m)^2 + 4 * .(w)^2)) / (2 * .(w)^2))
        if (same_value(b, rate) && same_value(a, bquote(1 + .(m) * .(rate)))) hit <- list("gamma_mode", list(mode = m, sd = w))
        else if (same_value(b, bquote(.(m) / .(w)^2)) && same_value(a, bquote(.(m)^2 / .(w)^2))) hit <- list("gamma_mean", list(mean = m, sd = w))
      }
    }
    if (is.null(hit)) return(s)
    note(sprintf("The %s distribution of `%s` is shown by its %s.", s$dist, expr_key(s$lhs),
                 paste(c(mode = "mode", mean = "mean", sd = "standard deviation", concentration = "concentration")[names(hit[[2]])], collapse = " and ")))
    s$dist <- hit[[1]]; s$params <- hit[[2]]
    s
  })
}

# ---- ordinal outcomes --------------------------------------------------------

# dcat() is a normal cut at thresholds when its probabilities are exactly
#   p[1] = pnorm(th[1]), p[k] = pnorm(th[k]) - pnorm(th[k - 1]), p[K] = 1 - pnorm(th[K - 1])
# all with the same mean and precision. Anything else is left as it is written.
find_ordinal <- function(st, note) {
  for (i in seq_along(st)) {
    s <- st[[i]]
    if (s$rel != "~" || s$dist != "categorical" || !is_var(s$params$prob)) next
    use <- s$params$prob
    defs <- Filter(function(d) var_name(d$lhs) == var_name(use), st)
    if (length(defs) < 2 || !all(vapply(defs, function(d) d$rel == "=" && length(var_index(d$lhs)) == length(var_index(defs[[1]]$lhs)), TRUE))) next
    at <- if (is.symbol(use)) 1 else which(vapply(var_index(use), is_slice, TRUE))
    if (length(at) != 1 || at > length(var_index(defs[[1]]$lhs))) next
    k <- cut_normal(defs, at)
    if (is.null(k)) next
    # written with the outcome's own subscripts
    put <- list()
    if (!is.symbol(use)) for (p in seq_along(var_index(use))[-at]) {
      from <- var_index(k$lhs)[[p]]
      if (is.symbol(from)) put[[as.character(from)]] <- var_index(use)[[p]]
    }
    fill <- function(e) map_expr(e, function(x) if (is.symbol(x) && !is.null(put[[as.character(x)]])) put[[as.character(x)]] else x)
    th <- var_index(k$cut); th[[k$q]] <- quote(.all)
    st[[i]]$dist <- "ordinal"
    st[[i]]$params <- list(mean = fill(k$mean), prec = fill(k$prec),
                           cutpoints = if (length(th) > 1) fill(make_var(var_name(k$cut), th)) else as.name(var_name(k$cut)))
    note(sprintf("`%s` is drawn as a normal distribution cut at the thresholds `%s`.", expr_key(s$lhs), var_name(k$cut)))
  }
  drop_derived(st, function(m) NULL)
}

is_cut <- function(e) is_call_to(e, "pnorm") && length(e) == 4 && is_var(e[[2]]) && !is.symbol(e[[2]])

# Check the pattern above; `at` is the subscript that counts the categories.
cut_normal <- function(defs, at) {
  seen <- c(first = 0, last = 0)
  parts <- list() # each: cut point, and the category number it must carry
  for (d in defs) {
    cat <- var_index(d$lhs)[[at]]
    e <- strip_parens(d$rhs)
    if (is_call_to(e, "max") && length(e) == 3 && is_zero(e[[2]])) e <- strip_parens(e[[3]]) # guards against rounding only
    below <- bquote(.(cat) - 1)
    if (is_cut(e)) {
      if (!identical(constant_value(cat), 1)) return(NULL)
      seen["first"] <- seen["first"] + 1
      parts <- c(parts, list(list(e, cat)))
    } else if (is_call_to(e, "-") && length(e) == 3 && is_cut(e[[3]]) && (is_one(e[[2]]) || is_cut(e[[2]]))) {
      if (is_one(e[[2]])) seen["last"] <- seen["last"] + 1 else parts <- c(parts, list(list(e[[2]], cat)))
      parts <- c(parts, list(list(e[[3]], below)))
    } else return(NULL)
  }
  if (any(seen != 1) || any(vapply(defs, function(d) length(d$partial) > 0, TRUE))) return(NULL)
  one <- parts[[1]][[1]]
  if (length(unique(vapply(parts, function(p) paste(expr_key(p[[1]][[3]]), expr_key(p[[1]][[4]]), var_name(p[[1]][[2]]),
                                                    length(var_index(p[[1]][[2]]))), ""))) != 1) return(NULL)
  for (q in seq_along(var_index(one[[2]]))) {
    right <- vapply(parts, function(p) same_value(var_index(p[[1]][[2]])[[q]], p[[2]]), TRUE)
    rest <- unique(lapply(parts, function(p) vapply(var_index(p[[1]][[2]])[-q], expr_key, "")))
    if (all(right) && length(rest) == 1) return(list(lhs = defs[[1]]$lhs, mean = one[[3]], prec = one[[4]], cut = one[[2]], q = q))
  }
  NULL
}

find_calls <- function(e, f) {
  if (!is.call(e)) return(list())
  c(if (is_call_to(e, f)) list(e), unlist(lapply(as.list(e)[-1], function(x) if (is_missing_arg(x)) list() else find_calls(x, f)), recursive = FALSE))
}

# ---- shifts and aliases ------------------------------------------------------

fold_shifts <- function(st, note) {
  i <- 1
  while (i <= length(st)) {
    s <- st[[i]]; i <- i + 1
    if (s$rel != "=") next
    e <- strip_parens(s$rhs)
    # x <- y + c, x <- c + y, x <- y - c, x <- y, x <- exp(y)
    y <- NULL
    if (is_var(e)) { y <- e; shown <- NULL }
    else if (is_call_to(e, "exp") && is_var(e[[2]])) { y <- e[[2]]; shown <- call("log", s$lhs) }
    else if (is_call_to(e, c("+", "-")) && length(e) == 3) {
      if (is_var(e[[2]]) && is.numeric(e[[3]])) { y <- e[[2]]; shown <- call(if (is_call_to(e, "+")) "-" else "+", s$lhs, e[[3]]) }
      else if (is_call_to(e, "+") && is_var(e[[3]]) && is.numeric(e[[2]])) { y <- e[[3]]; shown <- call("-", s$lhs, e[[2]]) }
    }
    if (is.null(y)) next
    if (sum(vapply(st, function(d) var_name(d$lhs) == var_name(s$lhs), TRUE)) > 1) next # only some elements are defined this way
    if (!identical(var_index(s$lhs), var_index(y))) next # x[i] <- y + 2 is one draw shared by all i
    j <- which(vapply(st, function(d) identical(d$lhs, y), TRUE))
    if (length(j) != 1 || st[[j]]$rel != "~" || !is.null(st[[j]]$shown)) next
    self <- i - 1
    users <- setdiff(which(vapply(feeds(st), function(k) j %in% k, TRUE)), self)
    if (is.null(shown)) {
      # a plain alias: use the original name everywhere
      if (!all(vapply(var_index(s$lhs), is.symbol, TRUE))) next
      a <- var_name(s$lhs); b <- var_name(y)
      st <- lapply(st[-self], map_statement, f = function(x) {
        if (is.symbol(x) && as.character(x) == a) as.name(b) else x
      })
      note(sprintf("`%s` is just another name for `%s`.", a, b))
    } else {
      if (length(users)) next # the unshifted quantity is needed elsewhere
      st[[j]]$shown <- shown
      note(sprintf("`%s` is written as `%s ~ ...`.", expr_key(y), expr_key(shown)))
      st[[j]]$lhs <- s$lhs
      st <- st[-self]
    }
    i <- 1
  }
  st
}

# ---- slices and sums ---------------------------------------------------------

is_slice <- function(i) is_missing_arg(i) || is_call_to(i, ":")

# The subscript a variable was defined with in place of a slice such as 1:Nx.
loop_for <- function(v, pos, st) {
  for (d in st) if (var_name(d$lhs) == var_name(v)) {
    k <- var_index(d$lhs)
    if (length(k) >= pos && is.symbol(k[[pos]]) && as.character(k[[pos]]) %in% d$loops) return(k[[pos]])
  }
  NULL
}

# Functions that work element by element, so a sum can be taken over their insides.
BY_ELEMENT <- c("+", "-", "*", "/", "^", "(", "pow", "exp", "log", "sqrt", "abs", "ilogit", "logit", "phi", "probit", "equals", "step")

slices_of <- function(v) which(vapply(var_index(v), is_slice, TRUE))

# sum(b[1:J] * x[i, 1:J]) -> a sum over j. Returns NULL, leaving the code as
# written, whenever the elements might not pair up one for one.
sum_by_index <- function(body, vectors, s, st, avoid) {
  calls <- function(e) if (is.call(e) && !is_var(e)) c(expr_key(e[[1]]), unlist(lapply(as.list(e)[-1], calls)))
  if (!all(calls(body) %in% c(BY_ELEMENT, "sum_over"))) return(NULL)
  defined <- vapply(st, function(d) var_name(d$lhs), "")
  # a bare name may be one number or a whole vector
  whole <- function(v) is.symbol(v) && !as.character(v) %in% c(s$loops, avoid) &&
    (as.character(v) %in% vectors || !as.character(v) %in% defined || any(vapply(st[defined == as.character(v)], function(d) length(var_index(d$lhs)) > 0, TRUE)))
  vars <- expr_vars(body, FALSE)
  if (any(vapply(vars, function(v) whole(v) && !as.character(v) %in% vectors, TRUE))) return(NULL)
  body <- map_expr(body, function(e) if (is.symbol(e) && as.character(e) %in% vectors && whole(e)) make_var(as.character(e), list(quote(.all))) else e)
  vars <- Filter(function(v) length(slices_of(v)) > 0, expr_vars(body, FALSE))
  n <- unique(lengths(lapply(vars, slices_of)))
  if (length(n) != 1) return(NULL)
  taken <- unique(c(avoid, s$loops, names_in(s$lhs), unlist(lapply(exprs_of(s), names_in))))
  idx <- list(); limits <- list(); ranges_used <- list()
  for (d in seq_len(n)) {
    ranges <- unique(lapply(vars, function(v) var_index(v)[[slices_of(v)[d]]]))
    given <- Filter(Negate(is_missing_arg), ranges)
    if (length(given) > 1) return(NULL) # b[2:J] * x[1:(J - 1)] pairs different numbers
    from1 <- !length(given) || isTRUE(constant_value(given[[1]][[2]]) == 1)
    if (!from1 && length(ranges) > 1) return(NULL)
    own <- lapply(vars, function(v) loop_for(v, slices_of(v)[d], st))
    pick <- setdiff(c(vapply(Filter(Negate(is.null), own), as.character, ""), "j", "k", "l", "m", "h", "q"), c(taken, defined))
    if (!length(pick)) return(NULL)
    taken <- c(taken, pick[1])
    idx[[d]] <- as.name(pick[1])
    # leave the limits out only when the sum covers everything there is; for
    # data, no line says how much that is
    fits <- vapply(vars, function(v) {
      p <- slices_of(v)[d]
      own <- Filter(function(d) var_name(d$lhs) == var_name(v), st)
      own <- Filter(function(d) length(var_index(d$lhs)) >= p, c(own, if (length(own)) own[[1]]$partial))
      sets <- unique(lapply(own, function(d) { k <- var_index(d$lhs)[[p]]; if (is.symbol(k) && !is.null(d$ranges[[as.character(k)]])) d$ranges[[as.character(k)]] else k }))
      if (!length(sets) || !length(given)) return(NA)
      length(sets) == 1 && is_slice(sets[[1]]) && identical(expr_key(sets[[1]]), expr_key(given[[1]]))
    }, TRUE)
    all_of_it <- from1 && all(fits, na.rm = TRUE) && any(fits, na.rm = TRUE)
    limits[d] <- list(if (length(given) && !all_of_it) lapply(as.list(given[[1]])[-1], strip_parens))
    ranges_used[[pick[1]]] <- if (length(given)) given[[1]] else quote(.all)
  }
  body <- strip_parens(map_expr(body, function(x) {
    if (is_var(x) && length(at <- slices_of(x))) for (d in seq_along(at)) x[[at[d] + 2]] <- idx[[d]]
    x
  }))
  for (d in rev(seq_len(n))) body <- as.call(c(list(as.name("sum_over"), idx[[d]], body), limits[[d]]))
  list(expr = body, idx = vapply(idx, as.character, ""), ranges = ranges_used)
}

fold_sums <- function(st, note) {
  lapply(st, function(s) {
    used <- character(); found <- list()
    one <- function(e) {
      if (is_missing_arg(e) || !is.call(e) || is_var(e)) return(e)
      for (i in seq_along(e)[-1]) if (!is_missing_arg(e[[i]])) e[[i]] <- one(e[[i]])
      vectors <- character()
      if (is_call_to(e, "inprod") && length(e) == 3) {
        vectors <- vapply(Filter(is.symbol, as.list(e)[-1]), as.character, "")
        body <- call("*", e[[2]], e[[3]])
      } else if (is_call_to(e, "sum") && length(e) == 2) body <- e[[2]] else return(e)
      if (!length(vectors) && !any(vapply(expr_vars(body, FALSE), function(v) length(slices_of(v)) > 0, TRUE))) return(e)
      r <- sum_by_index(body, vectors, s, st, used)
      if (is.null(r)) return(e)
      used <<- c(used, r$idx)
      found <<- c(found, r$ranges)
      note(sprintf("Sums over a range are written as a sum over `%s`.", paste(r$idx, collapse = "` and `")))
      r$expr
    }
    if (s$rel == "~") s$params <- lapply(s$params, one) else s$rhs <- one(s$rhs)
    s$ranges <- c(s$ranges, found)
    s
  })
}

# pr[i, 1:K] used whole is written pr[i, k], the way it was defined; mu[1:N] and
# p[] become plain mu and p. Slices inside sums are left for fold_sums().
tidy_slices <- function(st) {
  # pr[i, k] stands for the whole only if no other line sets pr[i, 1], say
  one_line <- function(e, p, st) {
    own <- Filter(function(d) var_name(d$lhs) == var_name(e) && length(var_index(d$lhs)) >= p, st)
    length(unique(vapply(own, function(d) expr_key(var_index(d$lhs)[[p]]), ""))) == 1 && !any(vapply(own, function(d) length(d$partial) > 0, TRUE))
  }
  one <- function(e) {
    if (is_missing_arg(e) || !is.call(e) || is_call_to(e, c("sum", "inprod", "mean"))) return(e)
    if (is_var(e)) {
      idx <- var_index(e); keep <- list()
      for (p in seq_along(idx)) {
        i <- idx[[p]]
        if (is_slice(i)) i <- if (length(idx) > 1 && one_line(e, p, st)) loop_for(e, p, st)
        # no loop to name it by: keep an empty subscript, so links still match
        keep <- c(keep, list(if (is.null(i)) quote(.all) else i))
      }
      if (all(vapply(keep, is_missing_arg, TRUE))) keep <- list()
      return(make_var(var_name(e), keep))
    }
    for (i in seq_along(e)[-1]) if (!is_missing_arg(e[[i]])) e[[i]] <- one(e[[i]])
    e
  }
  lapply(st, function(s) {
    if (s$rel == "~") s$params <- lapply(s$params, one) else s$rhs <- one(s$rhs)
    if (any(vapply(var_index(s$lhs), is_slice, TRUE))) s$lhs <- one(s$lhs)
    s
  })
}
