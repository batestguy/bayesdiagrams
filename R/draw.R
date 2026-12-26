# From nodes with positions to a scene: a flat list of shapes in points.
# Nothing here touches a graphics device, so every position can be tested.

p_area <- function(x, y, fill) list(type = "area", x = x, y = y, fill = fill)
p_line <- function(x, y, col, lwd = 1, lty = "solid", end = "round") {
  list(type = "line", x = x, y = y, col = col, lwd = lwd, lty = lty, end = end)
}
p_text <- function(box, col) list(type = "text", box = box, col = col)

shift_shape <- function(s, dx, dy) {
  if (s$type == "text") s$box <- shift_box(s$box, dx, dy) else { s$x <- s$x + dx; s$y <- s$y + dy }
  s
}

shape_extent <- function(s) {
  if (s$type == "text") return(ink_box(s$box))
  pad <- if (s$type == "line") s$lwd / 2 else 0
  c(range(s$x) + c(-pad, pad), range(s$y) + c(-pad, pad))
}

join_extents <- function(m) {
  m <- matrix(unlist(m), nrow = 4)
  c(min(m[1, ]), max(m[2, ]), min(m[3, ]), max(m[4, ]))
}

# Put a box so that its ink is centred on (or starts/ends at) a point.
place_box <- function(b, x, y, h = "centre", v = "centre") {
  k <- ink_box(b)
  dx <- switch(h, centre = x - mean(k[1:2]), left = x - k[1], right = x - k[2])
  dy <- switch(v, centre = y - mean(k[3:4]), bottom = y - k[3], top = y - k[4], base = y)
  shift_box(b, dx, dy)
}

arrow_head <- function(x, y, angle, size) {
  # tip at (x, y), swept-back barbs
  px <- c(0, -1, -0.72, -1) * size
  py <- c(0, 0.40, 0, -0.40) * size
  list(x = x + px * cos(angle) - py * sin(angle), y = y + px * sin(angle) + py * cos(angle))
}

# ---- nodes -------------------------------------------------------------------
# Each returns shapes and atoms around a local origin, plus `out`, the point its
# arrows leave from.

draw_dist <- function(node, th) {
  spec <- get_dist(node$dist)
  cv <- truncate_curve(spec$curve(), names(node$bounds))
  W <- th$icon_w; H <- th$icon_h
  X <- function(x) (x - 0.5) * W
  Y <- function(y) y * H
  shapes <- list()
  add <- function(...) shapes <<- c(shapes, list(...))

  bars <- !is.null(cv$bar)
  if (bars) {
    for (i in seq_along(cv$x)) {
      bx <- X(cv$x[i] + c(-0.5, -0.5, 0.5, 0.5) * cv$bar); by <- Y(c(0, cv$y[i], cv$y[i], 0))
      add(p_area(bx, by, th$fill), p_line(bx, by, th$stroke, th$curve_lwd))
    }
  } else if (!is.null(cv$loop)) {
    for (k in unique(cv$loop)) {
      i <- cv$loop == k
      add(p_area(X(cv$x[i]), Y(cv$y[i]), th$fill), p_line(X(c(cv$x[i], cv$x[i][1])), Y(c(cv$y[i], cv$y[i][1])), th$stroke, th$curve_lwd * 0.8))
    }
  } else {
    n <- length(cv$x)
    add(p_area(X(c(cv$x[1], cv$x, cv$x[n])), Y(c(0, cv$y, 0)), th$fill))
  }

  # horizontal extent of the picture at or above height h
  reach <- function(h, side) {
    x <- if (bars) c(cv$x - cv$bar / 2, cv$x + cv$bar / 2) else cv$x
    y <- if (bars) rep(cv$y, 2) else cv$y
    if (side == "right") max(x[y >= h]) else min(x[y >= h])
  }

  gap <- 0.30 * th$size
  if (!is.null(cv$cuts)) for (x in cv$cuts) {
    add(p_line(rep(X(x), 2), c(0, Y(stats::approx(cv$x, cv$y, x)$y)), th$stroke, th$curve_lwd * 0.8, end = "butt"))
  }
  slots <- list(); texts <- list(); placed <- list()
  for (p in names(node$params)) {
    sl <- spec$slots[[p]]
    if (is.null(sl)) stop("No place for parameter `", p, "` on a ", spec$label, " icon.", call. = FALSE)
    b <- typeset(node$params[[p]], th$size, labels = th$labels)
    if (sl$at == "top") {
      b <- place_box(b, X(sl$x), H + 1.1 * gap, v = "bottom")
      # centre the letter itself, not letter + subscript, over the guide
      if (is_var(node$params[[p]])) b <- shift_box(b, X(sl$x) - b$atoms$cx[1])
      add(p_line(rep(X(sl$x), 2), c(0, H), th$guide, 0.8, "22", "butt"))
    } else if (sl$at == "point") {
      b <- place_box(b, X(sl$x), Y(sl$h) + gap, v = "bottom")
      if (is_var(node$params[[p]])) b <- shift_box(b, X(sl$x) - b$atoms$cx[1])
    } else {
      side <- sl$at; s <- if (side == "right") 1 else -1
      k <- ink_box(b)
      low <- max(0, sl$h - ((k[4] - k[3]) / 2 + 2) / H)
      b <- place_box(b, X(reach(low, side)) + s * gap, Y(sl$h), h = if (side == "right") "left" else "right")
      if (sl$spread) {
        xs <- X(c(sl$x, reach(sl$h, side)))
        add(p_line(xs + s * c(3, -3), rep(Y(sl$h), 2), th$guide, 0.9, end = "butt"))
        for (j in 1:2) {
          a <- arrow_head(xs[j] + (if (j == 1) s else -s) * 0.7, Y(sl$h),
                          if (xor(j == 1, s < 0)) pi else 0, 4.4)
          add(p_area(a$x, a$y, th$guide))
        }
      }
    }
    placed[[p]] <- b
  }
  placed <- spread_symbols(placed, spec$slots)
  for (p in names(placed)) {
    slots[[p]] <- placed[[p]]$atoms
    texts <- c(texts, list(p_text(placed[[p]], th$ink)))
  }
  if (!bars && is.null(cv$loop)) {
    # densities that start or stop above zero get their vertical edge
    n <- length(cv$x)
    a <- cv$y[1] > 0.12; z <- cv$y[n] > 0.12
    add(p_line(X(c(if (a) cv$x[1], cv$x, if (z) cv$x[n])), Y(c(if (a) 0, cv$y, if (z) 0)), th$stroke, th$curve_lwd))
  }
  over <- 0.03 * W
  add(p_line(c(-W / 2 - over, W / 2 + over), c(0, 0), th$ink, 1))
  label <- text_box(spec$label, "roman", th$name_size)
  if (length(node$bounds)) {
    # e.g. "normal, > 0" or "normal, L to H"
    b <- lapply(node$bounds, typeset, size = th$name_size, labels = th$labels)
    sep <- function(t) text_box(t, "roman", th$name_size)
    label <- hcat(c(list(label, sep(",")), if (length(b) == 2) list(b$lower, sep("to"), b$upper) else
      list(sep(if (names(b) == "lower") ">" else "<"), b[[1]])), c(0, rep(0.3 * th$name_size, 4)))
  }
  label <- place_box(label, 0, -1.05 * th$name_size, v = "base")
  if (length(node$bounds)) for (p in names(node$bounds)) slots[[p]] <- label$atoms
  add(p_text(label, th$muted))
  # the picture itself, as slim columns, for arrows to steer clear of
  body <- list()
  if (!bars && is.null(cv$loop)) {
    at <- seq(cv$x[1], cv$x[length(cv$x)], length.out = 15)
    top <- stats::approx(cv$x, cv$y, at, ties = "max")$y
    body <- lapply(seq_len(14), function(i) c(X(at[i]), X(at[i + 1]), 0, Y(min(top[i + 0:1]))))
  } else body <- list(c(-W * 0.4, W * 0.4, 0, H * 0.6))
  list(shapes = c(shapes, texts), slots = slots, out = c(0, -1.05 * th$name_size - 6), body = body)
}

# Keep long symbols out of each other's way: a symbol at the side moves out from
# under one on top, so an arrow can reach it, and two on top move apart.
spread_symbols <- function(placed, slots) {
  at <- vapply(names(placed), function(p) slots[[p]]$at, "")
  up <- names(at)[at %in% c("top", "point")]
  if (length(up) == 2) {
    a <- ink_box(placed[[up[1]]]); b <- ink_box(placed[[up[2]]])
    if (a[1] > b[1]) { up <- rev(up); k <- a; a <- b; b <- k }
    short <- 9 - (b[1] - a[2])
    if (short > 0) {
      placed[[up[1]]] <- shift_box(placed[[up[1]]], -short / 2)
      placed[[up[2]]] <- shift_box(placed[[up[2]]], short / 2)
    }
  }
  for (p in names(at)[at %in% c("left", "right")]) for (u in up) {
    s <- if (at[[p]] == "right") 1 else -1
    k <- ink_box(placed[[u]]); a <- placed[[p]]$atoms
    here <- if (nrow(a)) a$cx[1] else mean(ink_box(placed[[p]])[1:2])
    edge <- if (s > 0) k[2] else k[1]
    short <- 7 - s * (here - edge)
    if (nrow(a) && short > 0) placed[[p]] <- shift_box(placed[[p]], s * short)
  }
  placed
}

brace_shape <- function(x0, x1, y, h, col, lwd) {
  # curly brace opening upwards, tip pointing down
  m <- (x0 + x1) / 2; q <- min(h, (x1 - x0) / 4)
  t <- seq(0, 1, length.out = 14)
  bez <- function(a, b, c) cbind((1 - t)^2 * a[1] + 2 * t * (1 - t) * b[1] + t^2 * c[1],
                                 (1 - t)^2 * a[2] + 2 * t * (1 - t) * b[2] + t^2 * c[2])
  left <- rbind(bez(c(x0, y), c(x0, y - h / 2), c(x0 + q, y - h / 2)),
                bez(c(m - q, y - h / 2), c(m, y - h / 2), c(m, y - h)))
  right <- cbind(2 * m - left[, 1], left[, 2])[rev(seq_len(nrow(left))), ]
  p <- rbind(left, right)
  p_line(p[, 1], p[, 2], col, lwd)
}

draw_expr <- function(node, th) {
  b <- place_box(typeset(node$rhs, th$size, labels = th$labels), 0, 0, v = "base")
  k <- ink_box(b)
  y <- min(k[3], -0.25 * th$size) - 3
  h <- 0.55 * th$size
  list(shapes = list(p_text(b, th$ink), brace_shape(k[1] - 2, k[2] + 2, y, h, th$ink, th$lwd)),
       slots = list(rhs = b$atoms), out = c(0, y - h - 3))
}

draw_var <- function(node, th) {
  b <- typeset(node$expr, th$size * 1.12, labels = th$labels)
  b <- shift_box(b, -b$atoms$cx[1])
  list(shapes = list(p_text(b, th$ink)), slots = list(var = b$atoms), out = c(0, ink_box(b)[3] - 3))
}

draw_node <- function(node, th) {
  switch(node$type, dist = draw_dist(node, th), expr = draw_expr(node, th), var = draw_var(node, th))
}

# ---- arrows ------------------------------------------------------------------

arrow_path <- function(from, to, route) {
  t <- seq(0, 1, length.out = 80)
  if (route == "straight" || abs(from[1] - to[1]) < 0.5) {
    return(cbind(from[1] + t * (to[1] - from[1]), from[2] + t * (to[2] - from[2])))
  }
  k <- 0.5 * (from[2] - to[2])
  bez <- function(a, b, c, d) (1 - t)^3 * a + 3 * t * (1 - t)^2 * b + 3 * t^2 * (1 - t) * c + t^3 * d
  cbind(bez(from[1], from[1], to[1], to[1]),
        bez(from[2], from[2] - k, to[2] + k, to[2]))
}

# Where a straight line from `from` towards the symbol meets the symbol's box
# grown by `gap`.
box_entry <- function(from, atom, gap) {
  aim <- c(atom$cx, (atom$y0 + atom$y1) / 2)
  d <- from - aim
  edge <- c(if (d[1] >= 0) atom$x1 + gap - aim[1] else aim[1] - atom$x0 + gap,
            if (d[2] >= 0) atom$y1 + gap - aim[2] else aim[2] - atom$y0 + gap)
  aim + d * min(1, (edge / abs(d))[abs(d) > 1e-9])
}

# Smallest gap between a box and a path sampled as points; 0 if they touch.
box_path_gap <- function(k, path) {
  dx <- pmax(k[1] - path[, 1], 0, path[, 1] - k[2])
  dy <- pmax(k[3] - path[, 2], 0, path[, 2] - k[4])
  min(sqrt(dx^2 + dy^2))
}

# "~" or "=", then "... i" when the quantity repeats over an index
relation_box <- function(edge, th) {
  s <- th$rel_size
  b <- if (edge$rel == "~") text_box("~", "roman", s * 1.45) else text_box("=", "roman", s * 1.1)
  # both signs sit on the maths axis, level with a minus sign
  b <- shift_box(b, 0, 0.26 * s - mean(ink_box(b)[3:4]))
  if (!is.null(edge$lhs)) b <- hcat(list(typeset(edge$lhs, s * 0.92, atoms = FALSE, labels = th$labels), b), 0.2 * s)
  if (length(edge$index)) {
    idx <- typeset(as.name(edge$index[1]), s * 0.86, atoms = FALSE)
    for (i in edge$index[-1]) {
      idx <- hcat(list(idx, text_box(",", "roman", s * 0.86), typeset(as.name(i), s * 0.86, atoms = FALSE)), c(0, 1))
    }
    b <- hcat(list(b, text_box("\u2026", "roman", s), idx), c(0.35 * s, 0.12 * s))
  }
  b
}

arrow_route <- function(from, atom, route, via = NULL, beside = FALSE) {
  gap <- 3; head <- 7
  if (route == "straight") {
    # a symbol beside a curve may be entered from its side; anywhere else a
    # neighbour could be in the way, so come from directly above
    tip <- if (beside) box_entry(from, atom, gap) else c(atom$cx, atom$y1 + gap)
    angle <- atan2(tip[2] - from[2], tip[1] - from[1])
  } else {
    tip <- c(atom$cx, atom$y1 + gap)
    angle <- -pi / 2
  }
  # the line stops inside the head, so the two always join
  end <- tip - 0.7 * head * c(cos(angle), sin(angle))
  path <- if (route == "via") {
    # smooth through the gaps left for this arrow; x is a function of y
    p <- rbind(from, via, end)
    y <- seq(from[2], end[2], length.out = 120)
    cbind(stats::splinefun(rev(p[, 2]), rev(p[, 1]), method = "monoH.FC")(y), y)
  } else arrow_path(from, end, route)
  list(tip = tip, path = path, head = arrow_head(tip[1], tip[2], angle, head))
}

# How many obstacles a path runs into. Obstacles are extents c(x0, x1, y0, y1).
path_hits <- function(path, obstacles, gap = 2) {
  sum(vapply(obstacles, function(k) box_path_gap(k, path) < gap, TRUE))
}

boxes_meet <- function(a, b, pad = 1) {
  a[1] - pad < b[2] && b[1] < a[2] + pad && a[3] - pad < b[4] && b[3] < a[4] + pad
}

# Two labels side by side with little room between them read as one label.
run_together <- function(a, b, room = 16) {
  a[3] < b[4] && b[3] < a[4] && a[1] - room < b[2] && b[1] < a[2] + room
}

# Try places along the arrow, both sides, and keep the first that is clear.
place_relation <- function(edge, a, others, boxes, labels, th) {
  lab <- relation_box(edge, th)
  n <- nrow(a$path)
  first <- if (!is.null(edge$side)) edge$side else if (a$tip[1] - a$path[1, 1] > 8) "left" else "right"
  best <- NULL; low <- Inf
  for (t in c(0.5, 0.42, 0.58, 0.34, 0.66, 0.26, 0.74, 0.18)) for (side in c(first, setdiff(c("left", "right"), first))) {
    mid <- a$path[max(1, round(t * n)), ]; s <- if (side == "right") 1 else -1
    b <- place_box(lab, mid[1], mid[2], if (side == "right") "left" else "right")
    k <- ink_box(b); push <- 0
    while (box_path_gap(k + c(push, push, 0, 0), a$path) < 5) push <- push + s
    k <- k + c(push, push, 0, 0)
    bad <- 10 * sum(vapply(boxes, boxes_meet, TRUE, b = k)) + 10 * sum(vapply(labels, boxes_meet, TRUE, b = k)) +
      2 * sum(vapply(labels, run_together, TRUE, b = k)) +
      3 * sum(vapply(others, function(o) box_path_gap(k, o) < 3, TRUE)) +
      (side != first) * 0.5 + abs(t - 0.5)
    if (bad < low) { low <- bad; best <- shift_box(b, push) }
    if (low < 0.3) return(best)
  }
  best
}

# ---- scene -------------------------------------------------------------------

shift_atoms <- function(a, at) {
  a$x0 <- a$x0 + at[1]; a$x1 <- a$x1 + at[1]; a$cx <- a$cx + at[1]
  a$y0 <- a$y0 + at[2]; a$y1 <- a$y1 + at[2]
  a
}

atom_extent <- function(a) c(a$x0, a$x1, a$y0, a$y1)

build_scene <- function(nodes, edges, pos, th = theme_spec(), drawn = lapply(nodes, draw_node, th = th)) {
  boxes <- list(); node_shapes <- list()
  for (id in names(nodes)) {
    at <- pos[[id]]; d <- drawn[[id]]
    d$shapes <- lapply(d$shapes, shift_shape, at[1], at[2])
    d$slots <- lapply(d$slots, shift_atoms, at = at)
    d$out <- d$out + at
    drawn[[id]] <- d
    boxes[[id]] <- join_extents(lapply(d$shapes, shape_extent))
    node_shapes <- c(node_shapes, d$shapes)
  }
  via <- attr(pos, "via")
  arrows <- lapply(seq_along(edges), function(k) {
    e <- edges[[k]]
    atoms <- drawn[[e$to]]$slots[[e$slot]]
    atom <- atoms[atoms$key == e$key, ][1, ]
    if (is.na(atom$cx)) stop("Nothing called `", e$key, "` in `", e$to, "`.", call. = FALSE)
    from <- drawn[[e$from]]$out
    beside <- nodes[[e$to]]$type == "dist" && nrow(atoms) == 1 && isTRUE(get_dist(nodes[[e$to]]$dist)$slots[[e$slot]]$at %in% c("left", "right"))
    # what this arrow must not run through: other nodes, and other symbols here
    all <- do.call(rbind, drawn[[e$to]]$slots)
    mine <- all$x0 >= atom$x0 - 1e-6 & all$x1 <= atom$x1 + 1e-6
    avoid <- c(boxes[setdiff(names(nodes), c(e$from, e$to))],
               lapply(which(!mine), function(i) atom_extent(all[i, ])),
               lapply(drawn[[e$to]]$body, function(b) b + pos[[e$to]][c(1, 1, 2, 2)]))
    v <- via[[k]]
    usable <- !is.null(v) && all(diff(c(from[2], v[, 2], atom$y1 + 10)) < 0)
    tries <- unique(c(th$route, if (usable) "via", "straight", "curve", "hook"))
    best <- NULL; low <- Inf
    for (r in tries) {
      if (r == "hook") {
        # come in level with the top of the row, then straight down
        lid <- max(boxes[[e$to]][4], atom$y1 + 12) + 4
        if (lid + 8 >= from[2]) next
        a <- arrow_route(from, atom, "via", cbind(atom$cx, lid))
      } else a <- arrow_route(from, atom, r, via[[k]], beside)
      h <- path_hits(a$path, avoid)
      if (h < low) { low <- h; best <- a }
      if (low == 0) break
    }
    c(best, list(atom = atom, hits = low))
  })
  # Several arrows out of one picture say the same thing. When they are packed
  # too tightly to label each, those whose label would sit on an arrow go without.
  says <- vapply(edges, function(e) paste(c(e$from, e$rel, e$index, if (!is.null(e$lhs)) expr_key(e$lhs)), collapse = " "), "")
  place <- function(k, labels) place_relation(edges[[k]], arrows[[k]], lapply(arrows[-k], `[[`, "path"), boxes, labels, th)
  touched <- function(k, lab) sum(vapply(arrows[-k], function(o) box_path_gap(ink_box(lab), o$path) < 1, TRUE))
  labs <- vector("list", length(edges))
  for (group in split(seq_along(edges), factor(says, unique(says)))) {
    hit <- integer()
    for (k in group) {
      lab <- place(k, lapply(Filter(Negate(is.null), labs), ink_box))
      labs[[k]] <- lab
      hit <- c(hit, touched(k, lab))
      if (length(hit) > 1 && hit[length(hit)] > 0) labs[k] <- list(NULL)
    }
    if (hit[1] > 0 && any(hit[-1] == 0)) labs[group[1]] <- list(NULL)
  }
  for (k in seq_along(edges)) {
    a <- arrows[[k]]
    if (!is.null(labs[[k]])) arrows[[k]]$label <- ink_box(labs[[k]])
    arrows[[k]]$shapes <- c(list(p_line(a$path[, 1], a$path[, 2], th$arrow, th$lwd * 1.15, end = "butt"),
                                 p_area(a$head$x, a$head$y, th$arrow)), if (!is.null(labs[[k]])) list(p_text(labs[[k]], th$ink)))
  }
  # arrows go underneath so a symbol is never crossed out
  shapes <- c(unlist(lapply(arrows, `[[`, "shapes"), recursive = FALSE), node_shapes)
  list(shapes = shapes, boxes = boxes, arrows = arrows, theme = th, drawn = drawn,
       extent = join_extents(lapply(shapes, shape_extent)))
}

# Everything that can go wrong with a picture, measured. Empty when it is clean.
check_scene <- function(scene, nodes, edges) {
  bad <- character()
  ids <- names(scene$boxes)
  if (length(ids) > 1) for (p in utils::combn(ids, 2, simplify = FALSE)) {
    if (boxes_meet(scene$boxes[[p[1]]], scene$boxes[[p[2]]], 0)) bad <- c(bad, paste("overlap:", p[1], "/", p[2]))
  }
  for (k in seq_along(edges)) {
    e <- edges[[k]]; a <- scene$arrows[[k]]; what <- paste(e$from, "->", e$to)
    near <- unlist(lapply(names(nodes), function(id) {
      s <- do.call(rbind, scene$drawn[[id]]$slots)
      if (is.null(s)) return(NULL)
      # a subscript lies inside its own symbol, so compare whole symbols
      stats::setNames(vapply(seq_len(nrow(s)), function(i) box_path_gap(atom_extent(s[i, ]), t(a$tip)), 0), s$key)
    }))
    if (abs(near[near == min(near)][1] - box_path_gap(atom_extent(a$atom), t(a$tip))) > 1e-6 || min(near) > 5) bad <- c(bad, paste("misses its symbol:", what))
    if (a$hits > 0) bad <- c(bad, paste("arrow runs through something:", what))
    if (is.null(a$label)) next
    if (any(vapply(scene$arrows[-k], function(o) box_path_gap(a$label, o$path) < 0.5, TRUE))) bad <- c(bad, paste("label on an arrow:", what))
    if (any(vapply(scene$boxes, boxes_meet, TRUE, b = a$label, pad = 0))) bad <- c(bad, paste("label on a picture:", what))
    if (any(vapply(scene$arrows[-k], function(o) !is.null(o$label) && boxes_meet(o$label, a$label, 0), TRUE))) bad <- c(bad, paste("labels overlap:", what))
    if (any(vapply(scene$arrows[-k], function(o) !is.null(o$label) && run_together(o$label, a$label, 12), TRUE))) bad <- c(bad, paste("labels run together:", what))
  }
  inside <- vapply(scene$shapes, function(s) {
    x <- shape_extent(s); all(x[c(1, 3)] >= scene$extent[c(1, 3)] - 1e-6, x[c(2, 4)] <= scene$extent[c(2, 4)] + 1e-6)
  }, TRUE)
  if (!all(inside)) bad <- c(bad, "something is cut off")
  bad
}
