# The shared middle format. Every reader produces statements; build_diagram()
# turns statements into nodes and edges.
#
# A statement is list(lhs, rel, loops) plus either
#   dist, params, bounds   for "~", or
#   rhs                    for "=".
# `shown` holds a transformed left-hand side, as in kappa - 2 ~ gamma(S, R).

stoch <- function(lhs, dist, params, loops = character(), bounds = NULL, shown = NULL) {
  list(lhs = lhs, rel = "~", dist = dist, params = params, bounds = bounds, loops = loops, shown = shown)
}

determ <- function(lhs, rhs, loops = character()) {
  list(lhs = lhs, rel = "=", rhs = rhs, loops = loops)
}

strip_parens <- function(e) { while (is_call_to(e, "(")) e <- e[[2]]; e }

GENERIC <- c(mean = "mu", sd = "sigma", rate = "lambda", prob = "theta", df = "nu", mode = "omega",
             concentration = "kappa", cov = "Sigma")

# A parameter that is itself a formula gets a name and a line of its own.
lift_formulas <- function(st, note) {
  defined <- vapply(st, function(s) var_name(s$lhs), "")
  taken <- unique(c(defined, unlist(lapply(st, function(s) {
    es <- if (s$rel == "~") c(s$params, s$bounds) else list(s$rhs)
    vapply(unlist(lapply(es, expr_vars), recursive = FALSE), var_name, "")
  }))))
  out <- list()
  for (s in st) {
    if (s$rel == "~") for (p in names(s$params)) {
      e <- strip_parens(s$params[[p]])
      s$params[[p]] <- e
      vars <- vapply(expr_vars(e), var_name, "")
      fun <- is.call(e) && !is_var(e) && !as.character(e[[1]])[1] %in% c("+", "-", "*", "/", "^", "sqrt")
      if (!any(vapply(expr_vars(e, index = FALSE), var_name, "") %in% defined) || !(count_ops(e) >= 2 || fun) || is_inverse_root(e)) next
      base <- if (p %in% names(GENERIC)) GENERIC[[p]] else p
      nm <- base; k <- 0
      while (nm %in% taken) { k <- k + 1; nm <- paste0(base, "_", c("y", "z", letters)[k]) }
      taken <- c(taken, nm)
      used <- s$loops[s$loops %in% vars]
      new <- make_var(nm, lapply(used, as.name))
      out <- c(out, list(c(determ(new, e, used), if (!is.null(s$ranges)) list(ranges = s$ranges))))
      s$params[[p]] <- new
      note(sprintf("Named the formula inside `%s`: %s = %s.", expr_key(s$lhs), expr_key(new), expr_key(e)))
    }
    if (s$rel == "=") s$rhs <- strip_parens(s$rhs)
    out <- c(out, list(s))
  }
  out
}

is_inverse_root <- function(e) {
  is_call_to(e, "/") && is.numeric(e[[2]]) && e[[2]] == 1 && is_call_to(e[[3]], "sqrt") && is_var(e[[3]][[2]])
}

build_diagram <- function(st, note = function(x) NULL) {
  if (!length(st)) stop("There is nothing to draw: the model has no statements.", call. = FALSE)
  st <- lift_formulas(st, note)
  nodes <- list()
  for (s in st) {
    id <- expr_key(s$lhs)
    if (id %in% names(nodes)) stop("`", id, "` is defined twice.", if (length(s$ranges))
      " If two loops each set part of it, give the loops different letters.", call. = FALSE)
    nodes[[id]] <- c(list(type = if (s$rel == "~") "dist" else "expr"), s)
  }
  edges <- link_nodes(nodes, note)
  fed <- vapply(edges, `[[`, "", "from")
  for (id in setdiff(names(nodes), fed)) {
    s <- nodes[[id]]
    leaf <- paste0("leaf:", id)
    nodes[[leaf]] <- list(type = "var", expr = s$lhs, lhs = s$lhs)
    edges <- c(edges, list(new_edge(id, leaf, "var", id, s)))
  }
  structure(list(nodes = nodes, edges = edges, moves = list(), labels = list(),
                 theme = theme_spec(), notes = character()), class = "bayes_diagram")
}

# Every loop letter in the subscripts, once for each subscript it is in.
letters_used <- function(index, loops) unlist(lapply(index, function(i) if (!is_missing_arg(i)) intersect(names_in(i), loops)))

new_edge <- function(from, to, slot, key, s) {
  # mu[1, i] feeding plain mu[i]: say which element this is
  own <- var_index(s$lhs)
  fixed <- vapply(own, function(i) is.numeric(i) || (!is.null(s$ranges) && !is_missing_arg(i) && !any(names_in(i) %in% s$loops)), TRUE)
  use <- var_index(str2lang(key))
  told <- length(use) == length(fixed) && all(mapply(function(a, b) is.numeric(b) || identical(expr_key(a), expr_key(b)), own[fixed], use[fixed]))
  # S[k, k] feeding S[k, l]: say that this is the diagonal
  tied <- any(duplicated(letters_used(own, s$loops))) && !identical(expr_key(s$lhs), key)
  if (is.null(s$shown) && (any(fixed) && !told || tied)) s$shown <- s$lhs
  list(from = from, to = to, slot = slot, key = key, rel = s$rel, index = s$loops, lhs = s$shown)
}

node_slots <- function(n) switch(n$type, dist = c(n$params, n$bounds), expr = list(rhs = n$rhs), var = list(var = n$expr))

DISCRETE <- c("bernoulli", "binomial", "categorical", "poisson")

# The variables in an expression that statement `s` could be the source of. A
# subscript counts only if `s` is a discrete choice, as in mu[z[i]]; otherwise
# the omega in A[omega] is just a label. In JAGS code there are no labels.
feedable <- function(e, s) {
  picks <- if (!is.null(s$ranges)) TRUE else if (s$rel == "~") s$dist %in% DISCRETE else length(var_index(s$lhs)) > 0
  if (picks) expr_vars(e) else expr_vars(e, index = FALSE)
}

# u[0, g[i]] means the u[0, g] that was defined, not u[x, g]: another
# definition wins if it agrees word for word in more of the subscripts. A letter
# that counts, such as s in p[s, c], agrees with anything, so it proves nothing.
fits_better <- function(nodes, def, use, loops) {
  u <- var_index(use)
  same <- function(e, loops) {
    d <- var_index(e)
    if (length(d) != length(u)) return(integer())
    which(vapply(seq_along(d), function(p) identical(expr_key(d[[p]]), expr_key(u[[p]])) && !any(names_in(d[[p]]) %in% loops), TRUE))
  }
  mine <- same(def, loops)
  any(vapply(nodes, function(n) var_name(n$lhs) == var_name(use) && n$type != "var" && all(mine %in% (k <- same(n$lhs, n$loops))) && length(k) > length(mine) &&
               same_var(n$lhs, use, n$loops), TRUE))
}

# If `v` occurs in `e` only inside a subscript, the variable it is part of.
as_subscript <- function(e, v) {
  key <- expr_key(v)
  whole <- expr_vars(e, index = FALSE)
  if (key %in% vapply(whole, expr_key, "")) return(NULL)
  for (w in whole) if (key %in% vapply(expr_vars(w), expr_key, "")) return(w)
  NULL
}

# y[t - 1] used where y[t] is defined: an earlier value, not a circle.
is_lagged <- function(def, use, loops) {
  d <- var_index(def); u <- var_index(use)
  length(d) == length(u) && any(mapply(function(a, b) {
    is.symbol(a) && as.character(a) %in% loops && is_call_to(b, "-") && length(b) == 3 && identical(a, b[[2]]) && is.numeric(b[[3]]) && b[[3]] > 0
  }, d, u))
}

# Arrows from earlier values that would close a circle are reported, not drawn.
drop_lags <- function(edges, note) {
  reaches <- function(a, b, es) {
    seen <- a
    repeat {
      new <- setdiff(vapply(Filter(function(e) e$from %in% seen, es), `[[`, "", "to"), seen)
      if (b %in% c(seen, new)) return(TRUE)
      if (!length(new)) return(FALSE)
      seen <- c(seen, new)
    }
  }
  drop <- vapply(edges, function(e) isTRUE(e$lag) && reaches(e$to, e$from, edges), TRUE)
  for (e in edges[drop]) note(sprintf("`%s` depends on its own earlier values, through `%s`; that loop is not drawn as an arrow.", e$from, e$to))
  lapply(edges[!drop], function(e) { e$lag <- NULL; e })
}

link_nodes <- function(nodes, note) {
  edges <- list()
  for (id in names(nodes)) {
    s <- nodes[[id]]
    for (to in names(nodes)) {
      sl <- node_slots(nodes[[to]])
      chosen <- FALSE # a selector such as m gets one arrow per picture
      code <- !is.null(s$ranges) && !is.null(nodes[[to]]$ranges)
      for (p in names(sl)) { done <- character(); for (v in feedable(sl[[p]], s)) {
        if (expr_key(v) %in% done || !same_var(s$lhs, v, s$loops, s$ranges, nodes[[to]]$ranges)) next
        # typed: mu[a] means the mu[a] that was defined, even if there is also a mu[i]
        if (!code && expr_key(v) != id && expr_key(v) %in% names(nodes)) next
        if (!code && fits_better(nodes, s$lhs, v, s$loops)) next
        if (code && (is_counter(v, nodes[[to]]) || ruled_out(s, v, nodes[[to]], nodes))) next
        done <- c(done, expr_key(v)) # th[1] - th[2] gets an arrow at each
        if (to == id) {
          note(sprintf("`%s` depends on its own earlier values; that loop is not drawn as an arrow.", id))
        } else {
          inside <- as_subscript(sl[[p]], v)
          if (!is.null(inside)) {
            if (chosen) break
            chosen <- TRUE
            note(sprintf("`%s` chooses which values apply; one arrow is drawn to each picture it affects.", id))
            v <- inside
          }
          edges <- c(edges, list(c(new_edge(id, to, p, expr_key(v), s), list(lag = is_lagged(s$lhs, v, s$loops)))))
        }
      } }
    }
  }
  # refuse circular definitions, which have no top or bottom
  edges <- drop_lags(edges, note)
  left <- names(nodes); from <- vapply(edges, `[[`, "", "from"); to <- vapply(edges, `[[`, "", "to")
  repeat {
    roots <- left[!left %in% to[from %in% left]]
    if (!length(roots)) break
    left <- setdiff(left, roots)
  }
  if (length(left)) stop("These depend on each other in a circle: ", paste(left, collapse = ", "), call. = FALSE)
  edges
}

# ---- typed formulas ----------------------------------------------------------

#' Draw a Bayesian model from typed formulas
#'
#' Write each line of the model as you would on paper: `~` for "is distributed
#' as" and `<-` for "equals". Layout, arrows and labels are worked out for you.
#'
#' @param ... Model lines, such as `y[i] ~ normal(mu[i], sigma)` or
#'   `mu[i] <- beta[0] + beta[1] * x[i]`. The left-hand side may be transformed,
#'   as in `kappa - 2 ~ gamma(S, R)`. Give `lower` or `upper` to truncate, as in
#'   `normal(0, S, lower = 0)`. See [distributions()] for the names available.
#' @param index Names of the subscripts that repeat, such as `c("i", "s")`. By
#'   default every single lower-case letter used as a subscript.
#' @param quiet If `TRUE`, do not report automatic changes.
#' @return A `bayes_diagram`. Printing or plotting it draws the picture.
#' @seealso [as_bayes_diagram()] for existing models, [save_diagram()],
#'   [move_node()], [theme_diagram()], [alt_text()].
#' @examples
#' d <- bayes_diagram(
#'   y[i]    ~ normal(mu[i], sigma),
#'   mu[i]  <- beta[0] + beta[1] * x[i],
#'   beta[0] ~ normal(M[0], S[0]),
#'   beta[1] ~ normal(M[1], S[1]),
#'   sigma   ~ uniform(L, H)
#' )
#' plot(d)
#' @export
bayes_diagram <- function(..., index = NULL, quiet = FALSE) {
  lines <- lapply(eval(substitute(alist(...))), fill_missing)
  nm <- names(lines)
  notes <- note_keeper()
  st <- lapply(seq_along(lines), function(k) {
    e <- lines[[k]]
    if (!is.null(nm) && nzchar(nm[k])) e <- call("<-", as.name(nm[k]), e)
    read_line(e, index)
  })
  d <- build_diagram(st, notes$add)
  finish(d, notes, quiet)
}

note_keeper <- function() {
  x <- character()
  list(add = function(m) x <<- unique(c(x, m)), get = function() x)
}

finish <- function(d, notes, quiet) {
  force(d) # building the diagram adds notes, so it has to happen first
  d$notes <- notes$get()
  if (!quiet && length(d$notes)) message(paste0("* ", d$notes, collapse = "\n"))
  d
}

loop_letters <- function(lhs, index) {
  v <- unique(vapply(unlist(lapply(var_index(lhs), expr_vars), recursive = FALSE), var_name, ""))
  if (is.null(index)) v[grepl("^[a-z]$", v)] else v[v %in% index]
}

read_line <- function(e, index = NULL) {
  bad <- function() stop("Each line must look like `a ~ dist(...)` or `a <- formula`, not `", expr_key(e), "`.", call. = FALSE)
  if (is_call_to(e, "~") && length(e) == 3) {
    lhs <- e[[2]]; shown <- NULL
    if (!is_var(lhs)) {
      v <- expr_vars(lhs, index = FALSE)
      if (length(v) != 1) bad()
      shown <- lhs; lhs <- v[[1]]
    }
    r <- resolve_dist(e[[3]])
    return(stoch(lhs, r$dist, r$params, loop_letters(lhs, index), r$bounds, shown))
  }
  if (is_call_to(e, c("<-", "=")) && length(e) == 3 && is_var(e[[2]])) {
    return(determ(e[[2]], e[[3]], loop_letters(e[[2]], index)))
  }
  bad()
}

# ---- editing -----------------------------------------------------------------

find_node <- function(d, node) {
  ids <- names(d$nodes)
  norm <- tryCatch(expr_key(str2lang(node)), error = function(e) node)
  if (norm %in% ids) return(norm)
  hit <- ids[vapply(d$nodes, function(n) n$type != "var" && var_name(n$lhs) == node, TRUE)]
  if (length(hit) == 1) return(hit)
  stop(if (length(hit)) "More than one node is called `" else "No node is called `", node, "`. Choose from: ",
       paste(if (length(hit)) hit else ids, collapse = ", "), call. = FALSE)
}

check_diagram <- function(d) if (!inherits(d, "bayes_diagram")) stop("This needs a `bayes_diagram`.", call. = FALSE)

#' Adjust a diagram
#'
#' `move_node()` nudges one part of the picture; arrows follow it.
#' `relabel()` changes how a quantity is written, everywhere it appears.
#' `drop_node()` removes a part along with its arrows.
#'
#' @param d A `bayes_diagram`.
#' @param node The quantity whose distribution or formula to change, such as
#'   `"sigma"` or `"beta[1]"`. For the symbol at the very bottom, use
#'   `"leaf:y[i]"`.
#' @param dx,dy How far to move: right and up are positive. One unit is the
#'   width (`dx`) or height (`dy`) of a distribution picture.
#' @param name The quantity's name, without subscripts.
#' @param label The new text. Greek names such as `"eta"` become letters.
#' @return The changed diagram.
#' @examples
#' d <- bayes_diagram(y[i] ~ normal(mu, sigma), mu ~ normal(M, S), sigma ~ uniform(L, H))
#' d |> move_node("sigma", dx = 0.5) |> relabel("mu", "eta")
#' @export
move_node <- function(d, node, dx = 0, dy = 0) {
  check_diagram(d)
  id <- find_node(d, node)
  old <- d$moves[[id]]
  d$moves[[id]] <- c(dx, dy) + if (is.null(old)) c(0, 0) else old
  d
}

#' @rdname move_node
#' @export
relabel <- function(d, name, label) {
  check_diagram(d)
  known <- unique(unlist(lapply(d$nodes, function(n) {
    vapply(unlist(lapply(c(node_slots(n), n$lhs), expr_vars), recursive = FALSE), var_name, "")
  })))
  if (!name %in% known) stop("Nothing is called `", name, "`.", call. = FALSE)
  d$labels[[name]] <- label
  d
}

#' @rdname move_node
#' @export
drop_node <- function(d, node) {
  check_diagram(d)
  id <- find_node(d, node)
  gone <- c(id, paste0("leaf:", id))
  d$nodes <- d$nodes[!names(d$nodes) %in% gone]
  d$edges <- Filter(function(e) !e$from %in% gone && !e$to %in% gone, d$edges)
  if (!length(d$nodes)) stop("That would leave nothing to draw.", call. = FALSE)
  d
}

#' Change the look of a diagram
#'
#' @param d A `bayes_diagram`.
#' @param name `"textbook"`, `"modern"`, `"mono"` (black and white, for
#'   journals) or `"dark"`.
#' @param arrows `"straight"` or `"curved"`.
#' @param ... Individual settings to override, such as `fill`, `stroke`, `ink`,
#'   `arrow`, `background` (colours) or `size` (symbol size in points).
#' @return The changed diagram.
#' @examples
#' d <- bayes_diagram(y[i] ~ poisson(lambda), lambda ~ gamma(S, R))
#' theme_diagram(d, "mono", arrows = "curved")
#' @export
theme_diagram <- function(d, name = c("textbook", "modern", "mono", "dark"),
                          arrows = c("straight", "curved"), ...) {
  check_diagram(d)
  th <- theme_spec(match.arg(name), if (match.arg(arrows) == "curved") "curve" else "straight")
  extra <- list(...)
  unknown <- setdiff(names(extra), names(th))
  if (length(unknown)) stop("Unknown theme setting: ", paste(unknown, collapse = ", "),
                            ". Choose from: ", paste(names(th), collapse = ", "), call. = FALSE)
  d$theme <- utils::modifyList(th, extra)
  d
}

# ---- output ------------------------------------------------------------------

diagram_scene <- function(d) {
  drawn <- lapply(d$nodes, draw_node, th = c(d$theme, list(labels = d$labels)))
  pos <- layout_nodes(d, drawn)
  build_scene(d$nodes, d$edges, pos, c(d$theme, list(labels = d$labels)), drawn)
}

#' Draw a diagram
#'
#' The picture is scaled to fit the current plot window, text included.
#'
#' @param x A `bayes_diagram`.
#' @param max_scale Largest enlargement allowed, so small models do not balloon.
#' @param ... Ignored.
#' @return `x`, invisibly.
#' @export
plot.bayes_diagram <- function(x, max_scale = 1.6, ...) {
  grid::grid.newpage()
  grid::grid.draw(scene_grob(diagram_scene(x), max_scale))
  invisible(x)
}

#' A diagram as a grid object
#'
#' For placing a diagram inside another figure, for example with patchwork,
#' cowplot or grid viewports. It scales to fit wherever it is drawn.
#'
#' @param d A `bayes_diagram`.
#' @param max_scale Largest enlargement allowed.
#' @return A grid grob.
#' @examples
#' d <- bayes_diagram(y[i] ~ poisson(lambda), lambda ~ gamma(S, R))
#' grid::grid.newpage()
#' grid::grid.draw(diagram_grob(d))
#' @export
diagram_grob <- function(d, max_scale = 1.6) {
  check_diagram(d)
  scene_grob(diagram_scene(d), max_scale)
}

#' @export
print.bayes_diagram <- function(x, ...) {
  plot(x, ...)
  invisible(x)
}

#' @export
summary.bayes_diagram <- function(object, ...) {
  cat(vapply(Filter(function(n) n$type != "var", object$nodes), node_line, ""), sep = "\n")
  invisible(object)
}

# As R code, without the marker for an empty subscript.
deparse_plain <- function(e) {
  expr_key(map_expr(e, function(x) if (is_var(x) && !is.symbol(x)) make_var(var_name(x), Filter(Negate(is_missing_arg), var_index(x))) else x))
}

node_line <- function(n) {
  expr_key <- function(e) deparse_plain(e)
  lhs <- expr_key(if (is.null(n$shown)) n$lhs else n$shown)
  each <- if (length(n$loops)) paste0("   for each ", paste(n$loops, collapse = ", ")) else ""
  if (n$type == "expr") return(paste0(lhs, " = ", expr_key(n$rhs), each))
  a <- c(n$params, n$bounds)
  args <- if (length(a)) paste(names(a), "=", vapply(a, expr_key, ""), collapse = ", ") else ""
  paste0(lhs, " ~ ", n$dist, "(", args, ")", each)
}

#' Save a diagram to a file
#'
#' @param d A `bayes_diagram`.
#' @param file File name ending in `.pdf`, `.svg` or `.png`.
#' @param scale Enlargement. At 1, symbols are about 14 points high.
#' @param width Width in inches. If given, it replaces `scale`; the height
#'   follows, so the picture is never stretched.
#' @param dpi Dots per inch, for PNG only.
#' @return The file name, invisibly.
#' @details Text is drawn as shapes, so the file looks the same on every
#'   computer, but text in it cannot be selected or searched. SVG files carry
#'   the [alt_text()] description for screen readers.
#' @examples
#' d <- bayes_diagram(y[i] ~ poisson(lambda), lambda ~ gamma(S, R))
#' save_diagram(d, file.path(tempdir(), "poisson.svg"))
#' @export
save_diagram <- function(d, file, scale = 1, width = NULL, dpi = 300) {
  check_diagram(d)
  scene <- diagram_scene(d)
  if (!is.null(width)) scale <- width / scene_size(scene)[[1]]
  save_scene(scene, file, scale, dpi, alt_text(d))
}

#' Describe a diagram in words
#'
#' @param d A `bayes_diagram`.
#' @return One string, for use as alternative text for screen readers.
#' @examples
#' alt_text(bayes_diagram(y[i] ~ poisson(lambda), lambda ~ gamma(S, R)))
#' @export
alt_text <- function(d) {
  check_diagram(d)
  say <- function(e) speak(e, d$labels)
  words <- vapply(Filter(function(n) n$type != "var", d$nodes), function(n) {
    each <- if (length(n$loops)) paste0("For each ", paste(n$loops, collapse = " and "), ", ") else ""
    lhs <- say(if (is.null(n$shown)) n$lhs else n$shown)
    if (n$type == "expr") return(paste0(each, lhs, " equals ", say(n$rhs), "."))
    sp <- get_dist(n$dist)
    p <- if (length(n$params)) {
      word <- PARAM_WORDS[names(n$params)] %|na|% names(n$params)
      if (n$dist == "lognormal") word <- paste("log-scale", word)
      if (n$dist %in% c("wishart_rate", "wishart")) word <- sub("^(rate|scale)$", "\\1 matrix", word)
      bits <- paste(word, vapply(n$params, say, ""))
      paste0(" with ", if (length(bits) > 1) paste(paste(bits[-length(bits)], collapse = ", "), "and", bits[length(bits)]) else bits)
    } else ""
    b <- if (length(n$bounds)) paste0(", limited to values ", paste(c(lower = "above", upper = "below")[names(n$bounds)],
                                                                 vapply(n$bounds, say, ""), collapse = " and ")) else ""
    paste0(each, lhs, " has ", if (grepl("^[aeiou]", sp$label) && !grepl("^uni", sp$label)) "an " else "a ", sp$label, " distribution", p, b, ".")
  }, "")
  paste(c("Diagram of a Bayesian model.", words), collapse = " ")
}

`%|na|%` <- function(a, b) unname(ifelse(is.na(a), b, a))

speak <- function(e, labels = list()) {
  e <- map_expr(e, function(x) {
    if (is.symbol(x) && !is.null(labels[[as.character(x)]])) as.name(labels[[as.character(x)]]) else x
  })
  e <- map_expr(e, function(x) {
    if (!is_call_to(x, "sum_over")) return(x)
    range <- if (length(x) == 5) paste0(" from ", expr_key(x[[4]]), " to ", expr_key(x[[5]])) else ""
    call(paste0("the sum over ", expr_key(x[[2]]), range, " of "), x[[3]])
  })
  s <- gsub("`", "", deparse_plain(e))
  s <- gsub("\\[([^][]*)\\]", " \\1", s)
  s <- gsub(" \\* ", " times ", s); s <- gsub(" \\+ ", " plus ", s); s <- gsub(" - ", " minus ", s)
  s
}
