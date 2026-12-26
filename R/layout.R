# Automatic layout. Rows run from the data upwards. Within a row, each node
# wants to sit above the symbol it feeds; isotonic regression finds the closest
# arrangement that keeps the order and leaves room between neighbours.

node_ranks <- function(nodes, edges) {
  from <- vapply(edges, `[[`, "", "from"); to <- vapply(edges, `[[`, "", "to")
  rank <- stats::setNames(rep(0, length(nodes)), names(nodes))
  for (pass in seq_along(nodes)) {
    new <- rank
    for (k in seq_along(edges)) new[from[k]] <- max(new[from[k]], new[to[k]] + 1)
    if (identical(new, rank)) break
    rank <- new
  }
  # a prior beside a mere formula joins the row of priors above it
  type <- vapply(nodes, `[[`, "", "type")
  root <- !names(nodes) %in% to
  for (r in seq_len(max(rank))) {
    here <- rank == r
    if (r < max(rank) && any(here & !root) && all(type[here & !root] == "expr")) rank[here & root] <- r + 1
  }
  rank
}

# Weighted isotonic regression by pooling neighbours that are out of order.
pool_order <- function(y, w) {
  val <- numeric(); wt <- numeric(); n <- integer()
  for (i in seq_along(y)) {
    val <- c(val, y[i]); wt <- c(wt, w[i]); n <- c(n, 1L)
    while ((k <- length(val)) > 1 && val[k - 1] > val[k]) {
      val[k - 1] <- (val[k - 1] * wt[k - 1] + val[k] * wt[k]) / (wt[k - 1] + wt[k])
      wt[k - 1] <- wt[k - 1] + wt[k]; n[k - 1] <- n[k - 1] + n[k]
      val <- val[-k]; wt <- wt[-k]; n <- n[-k]
    }
  }
  rep(val, n)
}

spread_out <- function(want, left, right, gap, weight) {
  # want: preferred x of each item in order; left/right: extents either side
  n <- length(want)
  if (n == 1) return(want)
  need <- c(0, cumsum(right[-n] + left[-1] + pmin(gap[-n], gap[-1])))
  pool_order(want - need, weight) + need
}

layout_nodes <- function(d, drawn) {
  nodes <- d$nodes; edges <- d$edges; ids <- names(nodes)
  rank <- node_ranks(nodes, edges)
  box <- lapply(drawn, function(x) join_extents(lapply(x$shapes, shape_extent)))
  aim <- vapply(edges, function(e) {
    a <- drawn[[e$to]]$slots[[e$slot]]; a$cx[a$key == e$key][1]
  }, 0)

  # items: real nodes, plus a slim stand-in wherever an arrow passes a row
  item <- data.frame(id = ids, row = unname(rank), left = -vapply(box, `[`, 0, 1),
                     right = vapply(box, `[`, 0, 2), gap = 24,
                     # nodes with parents of their own hold the spine straight
                     weight = ifelse(ids %in% vapply(edges, `[[`, "", "to"), 5, 1))
  link <- list()
  for (k in seq_along(edges)) {
    a <- edges[[k]]$from; b <- edges[[k]]$to
    below <- match(b, ids); off <- aim[k]
    if (rank[[a]] - rank[[b]] > 1) for (r in seq(rank[[b]] + 1, rank[[a]] - 1)) {
      item <- rbind(item, data.frame(id = paste0("pass:", k, ":", r), row = r, left = 5, right = 5, gap = 12, weight = 1))
      link <- c(link, list(data.frame(up = nrow(item), down = below, off = off)))
      below <- nrow(item); off <- 0
    }
    link <- c(link, list(data.frame(up = match(a, ids), down = below, off = off)))
  }
  link <- if (length(link)) do.call(rbind, link) else data.frame(up = integer(), down = integer(), off = numeric())

  rows <- split(seq_len(nrow(item)), item$row)
  x <- numeric(nrow(item))
  settle <- function(x, r, want) {
    k <- rows[[as.character(r)]]
    o <- k[order(round(want[k], 3), k)]
    x[o] <- spread_out(want[o], item$left[o], item$right[o], item$gap[o], item$weight[o])
    x
  }
  wish <- function(x, k, up) {
    vapply(seq_along(x), function(j) {
      if (!j %in% k) return(x[j])
      v <- if (up) { l <- link[link$up == j, ]; x[l$down] + l$off } else { l <- link[link$down == j, ]; x[l$up] - l$off }
      if (length(v)) mean(v) else x[j]
    }, 0)
  }
  cost <- function(x) {
    cross <- 0
    for (r in unique(item$row[link$down])) {
      l <- link[item$row[link$down] == r, ]
      if (nrow(l) < 2) next
      top <- x[l$up]; bot <- x[l$down] + l$off
      s <- outer(top, top, `-`) * outer(bot, bot, `-`)
      cross <- cross + sum(s[upper.tri(s)] < -1e-6)
    }
    cross * 1e4 + sum(abs(x[link$up] - x[link$down] - link$off))
  }
  top <- max(item$row)
  x <- settle(x, 0, seq_along(x) * 1e-2)
  best <- NULL; low <- Inf
  for (sweep in 1:5) {
    for (r in seq_len(top)) x <- settle(x, r, wish(x, rows[[as.character(r)]], TRUE))
    if (cost(x) < low - 1e-6) { low <- cost(x); best <- x }
    for (r in rev(seq_len(top)) - 1) x <- settle(x, r, wish(x, rows[[as.character(r)]], FALSE))
  }
  x <- if (is.null(best)) x else best

  # rows are far enough apart that no arrow runs too flat
  y <- numeric(top + 1)
  for (r in seq_len(top)) {
    below <- ids[rank == r - 1]; here <- ids[rank == r]
    l <- link[item$row[link$up] == r, ]
    slope <- if (nrow(l)) max(abs(x[l$up] - x[l$down] - l$off)) else 0
    ht <- if (length(below)) max(vapply(box[below], `[`, 0, 4)) else 0
    dp <- if (length(here)) max(-vapply(drawn[here], function(v) v$out[2], 0)) else 0
    y[r + 1] <- y[r] + ht + dp + min(max(44, 0.34 * slope), 92)
  }
  th <- d$theme
  pos <- lapply(seq_along(ids), function(j) {
    m <- d$moves[[ids[j]]]
    c(x[j], y[rank[[j]] + 1]) + if (is.null(m)) c(0, 0) else m * c(th$icon_w, th$icon_h)
  })
  names(pos) <- ids
  via <- lapply(seq_along(edges), function(k) {
    j <- grep(paste0("^pass:", k, ":"), item$id)
    if (!length(j)) return(NULL)
    j <- j[order(-item$row[j])]
    # enter and leave each row level with the top and bottom of what is in it
    do.call(rbind, lapply(j, function(m) {
      b <- box[ids[rank == item$row[m]]]
      span <- if (length(b)) c(max(vapply(b, `[`, 0, 4)), min(vapply(b, `[`, 0, 3))) else c(1, -1)
      cbind(x[m], y[item$row[m] + 1] + span)
    }))
  })
  attr(pos, "via") <- via
  pos
}
