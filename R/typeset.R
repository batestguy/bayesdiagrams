# A small maths typesetter.
#
# R's plotmath cannot say where an individual symbol ended up, and an arrow has
# to land on one symbol inside an expression. So expressions are set here, glyph
# by glyph, and every variable leaves behind an "atom": its key and ink box.
#
# All lengths are in points, y pointing up, baseline at y = 0. Glyphs are drawn
# as outlines, so every graphics device gives the same picture and none needs
# the font installed.

.cache <- new.env(parent = emptyenv())

UNITS <- 1000 # glyphs are measured once at this size, then scaled

font_path <- function(face) {
  key <- paste0("font:", face)
  if (is.null(.cache[[key]])) {
    file <- c(italic = "STIXTwoText-Italic.ttf", roman = "STIXTwoText-Regular.ttf")[[face]]
    .cache[[key]] <- system.file("fonts", file, package = "bayesdiagrams", mustWork = TRUE)
  }
  .cache[[key]]
}

# Outline of one glyph at UNITS size, plus its ink box.
glyph_shape <- function(index, face) {
  key <- paste("glyph", face, index)
  if (is.null(.cache[[key]])) {
    o <- systemfonts::glyph_outline(index, path = font_path(face), size = UNITS, tolerance = 0.6)
    .cache[[key]] <- list(
      x = o$x, y = o$y, contour = o$contour,
      ink = if (nrow(o)) c(range(o$x), range(o$y)) else c(0, 0, 0, 0)
    )
  }
  .cache[[key]]
}

# Glyph indices, offsets and advance width of a run of text at UNITS size.
shape_run <- function(text, face) {
  key <- paste("run", face, text)
  if (is.null(.cache[[key]])) {
    chars <- strsplit(text, "")[[1]]
    info <- systemfonts::glyph_info(chars, path = font_path(face), size = UNITS, res = 72)
    if (any(info$index == 0)) {
      stop("The diagram font has no glyph for: ",
           paste(unique(chars[info$index == 0]), collapse = " "), call. = FALSE)
    }
    x <- systemfonts::shape_string(text, path = font_path(face), size = UNITS, res = 72)$shape$x_offset
    if (length(x) != length(chars)) x <- c(0, cumsum(info$x_advance))[seq_along(chars)]
    .cache[[key]] <- list(index = info$index, x = x,
                          width = x[length(x)] + info$x_advance[length(chars)])
  }
  .cache[[key]]
}

# ---- boxes -------------------------------------------------------------------

no_glyphs <- function() data.frame(face = character(), index = integer(), x = numeric(),
                                   y = numeric(), size = numeric())
# straight strokes, for the few signs the font lacks
no_rules <- function() data.frame(x0 = numeric(), x1 = numeric(), y = numeric(), y1 = numeric(), lwd = numeric())
no_atoms <- function() data.frame(key = character(), x0 = numeric(), x1 = numeric(),
                                  y0 = numeric(), y1 = numeric(), cx = numeric())

new_box <- function(width = 0, glyphs = no_glyphs(), rules = no_rules(), atoms = no_atoms()) {
  structure(list(width = width, glyphs = glyphs, rules = rules, atoms = atoms), class = "bd_box")
}

shift_box <- function(b, dx = 0, dy = 0) {
  b$glyphs$x <- b$glyphs$x + dx; b$glyphs$y <- b$glyphs$y + dy
  b$rules$x0 <- b$rules$x0 + dx; b$rules$x1 <- b$rules$x1 + dx; b$rules$y <- b$rules$y + dy; b$rules$y1 <- b$rules$y1 + dy
  b$atoms$x0 <- b$atoms$x0 + dx; b$atoms$x1 <- b$atoms$x1 + dx; b$atoms$cx <- b$atoms$cx + dx
  b$atoms$y0 <- b$atoms$y0 + dy; b$atoms$y1 <- b$atoms$y1 + dy
  b
}

merge_boxes <- function(boxes, width) {
  new_box(width,
          do.call(rbind, lapply(boxes, `[[`, "glyphs")),
          do.call(rbind, lapply(boxes, `[[`, "rules")),
          do.call(rbind, lapply(boxes, `[[`, "atoms")))
}

# Ink extent c(x0, x1, y0, y1): what is really painted, not the advance width.
ink_box <- function(b) {
  g <- b$glyphs
  ink <- vapply(seq_len(nrow(g)), function(i) {
    s <- g$size[i] / UNITS
    glyph_shape(g$index[i], g$face[i])$ink * s + c(g$x[i], g$x[i], g$y[i], g$y[i])
  }, numeric(4))
  r <- b$rules
  if (!nrow(g) && !nrow(r)) return(c(0, b$width, 0, 0))
  h <- r$lwd / 2
  c(min(ink[1, ], r$x0 - h), max(ink[2, ], r$x1 + h), min(ink[3, ], r$y - h, r$y1 - h), max(ink[4, ], r$y + h, r$y1 + h))
}

hcat <- function(boxes, gap = 0) {
  gap <- rep_len(gap, length(boxes))
  x <- 0
  for (i in seq_along(boxes)) {
    w <- boxes[[i]]$width
    boxes[[i]] <- shift_box(boxes[[i]], x)
    x <- x + w + if (i < length(boxes)) gap[i] else 0
  }
  merge_boxes(boxes, x)
}

text_box <- function(text, face = "roman", size = 12) {
  run <- shape_run(text, face)
  s <- size / UNITS
  new_box(run$width * s,
          data.frame(face = face, index = run$index, x = run$x * s, y = 0, size = size))
}

strokes <- function(x, y, lwd) {
  n <- length(x)
  lwd <- rep_len(lwd, n - 1)
  data.frame(x0 = x[-n], x1 = x[-1], y = y[-n], y1 = y[-1], lwd = lwd)
}

# A root sign with its bar over everything it covers.
root_box <- function(b, size) {
  ink <- ink_box(b)
  top <- max(ink[4], 0.45 * size) + 0.14 * size; low <- min(ink[3], 0) - 0.02 * size
  w <- 0.5 * size; thin <- 0.05 * size
  sign <- strokes(c(0.02, 0.12, 0.27, 0.46, 0.46) * size + c(0, 0, 0, 0, 0.1 * size + max(ink[2], b$width)),
                  c(low + 0.42 * (top - low), low + 0.5 * (top - low), low, top, top), c(thin, 1.9 * thin, thin, thin))
  merge_boxes(list(new_box(0, rules = sign), shift_box(b, w)), w + max(ink[2], b$width) + 0.08 * size)
}

# A sign from BINARY. The font has no "or equal" signs, so those get a bar.
sign_box <- function(op, size) {
  if (!op %in% c("<=", ">=")) return(text_box(BINARY[[op]], size = size))
  b <- shift_box(text_box(substr(op, 1, 1), size = size), 0, 0.06 * size)
  ink <- ink_box(b)
  b$rules <- strokes(ink[1:2], rep(ink[3] - 0.09 * size, 2), 0.055 * size)
  b
}

add_scripts <- function(base, sub = NULL, sup = NULL, size) {
  parts <- list(base)
  w <- base$width
  ink <- ink_box(base)
  if (!is.null(sub)) {
    # tuck the subscript under the slant of an italic letter
    drop <- max(0.19 * size, -ink[3] * 0.35 + 0.14 * size)
    parts <- c(parts, list(shift_box(sub, base$width + 0.03 * size, -drop)))
    w <- max(w, base$width + 0.03 * size + sub$width)
  }
  if (!is.null(sup)) {
    dx <- max(base$width, ink[2]) + 0.05 * size
    parts <- c(parts, list(shift_box(sup, dx, max(0.36 * size, ink[4] - 0.30 * size))))
    w <- max(w, dx + sup$width)
  }
  merge_boxes(parts, w)
}

# ---- names -------------------------------------------------------------------

GREEK <- c(
  alpha = "\u03b1", beta = "\u03b2", gamma = "\u03b3", delta = "\u03b4",
  epsilon = "\u03b5", zeta = "\u03b6", eta = "\u03b7", theta = "\u03b8",
  iota = "\u03b9", kappa = "\u03ba", lambda = "\u03bb", mu = "\u03bc",
  nu = "\u03bd", xi = "\u03be", pi = "\u03c0", rho = "\u03c1",
  sigma = "\u03c3", tau = "\u03c4", upsilon = "\u03c5", phi = "\u03c6",
  chi = "\u03c7", psi = "\u03c8", omega = "\u03c9",
  Gamma = "\u0393", Delta = "\u0394", Theta = "\u0398", Lambda = "\u039b",
  Xi = "\u039e", Pi = "\u03a0", Sigma = "\u03a3", Phi = "\u03a6",
  Psi = "\u03a8", Omega = "\u03a9"
)

# How a name is written, as pieces of (base, subscript):
#   beta0 -> beta_0, sigma_y -> sigma_y, muAbil -> mu_Abil, zbeta0 -> z beta_0,
#   a1a2 -> a_1 a_2. Other names stay whole words.
split_name <- function(name) {
  piece <- function(base, sub = NULL) list(list(base = base, sub = sub))
  greek <- names(GREEK)[order(-nchar(names(GREEK)))]
  m <- regmatches(name, regexec(paste0("^(z?)(", paste(greek, collapse = "|"), ")([_.]?)([0-9]*)(.*)$"), name))[[1]]
  if (length(m)) {
    rest <- m[6]
    low <- paste0(tolower(substr(rest, 1, 1)), substring(rest, 2))
    if (low %in% names(GREEK)) rest <- GREEK[[low]]
    if (!nzchar(rest) || nzchar(m[4]) || nzchar(m[5]) || !identical(rest, m[6]) || grepl("^[A-Z]", rest)) {
      return(piece(paste0(m[2], GREEK[[m[3]]]), if (nzchar(paste0(m[5], rest))) paste0(m[5], rest)))
    }
  }
  m <- regmatches(name, regexec("^([A-Za-z])[_.](.+)$", name))[[1]]
  if (length(m)) return(piece(m[2], if (m[3] %in% names(GREEK)) GREEK[[m[3]]] else m[3]))
  if (grepl("^([A-Za-z]{1,4}[0-9]{1,2})+[A-Za-z]*$", name)) {
    k <- regmatches(name, gregexpr("[A-Za-z]+[0-9]*", name))[[1]]
    return(lapply(k, function(x) {
      d <- sub("^[A-Za-z]+", "", x)
      list(base = sub("[0-9]+$", "", x), sub = if (nzchar(d)) d)
    }))
  }
  piece(name)
}

name_box <- function(name, size, script = FALSE) {
  if (name %in% names(GREEK)) name <- GREEK[[name]]
  plain <- grepl("^[0-9.]+$", name) || (script && grepl("[A-Za-z]{2}", name))
  text_box(name, if (plain) "roman" else "italic", size)
}

# ---- expressions -------------------------------------------------------------

SCRIPT <- 0.72

expr_key <- function(e) paste(deparse(e, width.cutoff = 500L), collapse = "")

is_var <- function(e) {
  is.symbol(e) || (is.call(e) && identical(e[[1]], quote(`[`)))
}

label_box <- function(label, size) {
  if (label %in% names(GREEK) || nchar(label) == 1) name_box(label, size) else text_box(label, "roman", size)
}

var_box <- function(e, size, labels) {
  if (is.symbol(e)) {
    name <- as.character(e); index <- list()
  } else {
    name <- expr_key(e[[2]]); index <- as.list(e)[-(1:2)]
  }
  label <- labels[[name]]
  parts <- if (is.null(label)) split_name(name) else list(list(base = label))
  last <- parts[[length(parts)]]
  small <- size * SCRIPT
  subs <- list()
  if (!is.null(last$sub)) subs <- list(name_box(last$sub, small, script = TRUE))
  subs <- c(subs, lapply(Filter(Negate(is_missing_arg), index), typeset, size = small, labels = labels))
  sub <- NULL
  if (length(subs)) {
    sub <- subs[[1]]
    for (s in subs[-1]) sub <- hcat(list(sub, text_box(",", "roman", small), s), c(0, small * 0.1))
  }
  base <- if (is.null(label)) name_box(last$base, size) else label_box(label, size)
  if (length(parts) > 1) {
    front <- lapply(parts[-length(parts)], function(p) add_scripts(name_box(p$base, size), name_box(p$sub, small), size = size))
    base <- hcat(c(front, list(base)), 0.03 * size)
  }
  base_ink <- ink_box(base)
  b <- if (is.null(sub)) base else add_scripts(base, sub, size = size)
  ink <- ink_box(b)
  b$atoms <- rbind(data.frame(key = expr_key(e), x0 = ink[1], x1 = ink[2], y0 = ink[3], y1 = ink[4],
                        cx = mean(base_ink[1:2])), b$atoms)
  b
}

paren_box <- function(b, size) {
  ink <- ink_box(b)
  h <- max(size, (ink[4] - ink[3]) * 1.08)
  p <- function(ch) {
    q <- text_box(ch, "roman", h)
    k <- ink_box(q)
    dy <- if (h > size * 1.15) mean(ink[3:4]) - mean(k[3:4]) else 0
    shift_box(q, 0, dy)
  }
  hcat(list(p("("), b, p(")")), 0.03 * size)
}

FUNCTIONS <- c(ilogit = "logistic", inv_logit = "logistic", plogis = "logistic", phi = "\u03a6", pnorm = "\u03a6")

BINARY <- c("+" = "+", "-" = "\u2212", "~" = "~", "==" = "=", "<" = "<", ">" = ">",
            "<=" = "<=", ">=" = ">=")

# How tightly the written form of an expression holds together.
binds <- function(e) {
  if (is.numeric(e)) return(if (e < 0) 1 else if (grepl("[0-9]e", number_text(e)) && !grepl("^1e", number_text(e))) 2 else 5)
  if (!is.call(e) || is_var(e)) return(5)
  op <- if (is.symbol(e[[1]])) as.character(e[[1]]) else ""
  switch(op, "|" = -1, "~" = , "==" = , "<" = , ">" = , "<=" = , ">=" = 0, "+" = , "-" = 1, sum_over = 1.5,
         "*" = , "/" = , "%*%" = 2, ":" = 3, "^" = , sqrt = 4, 5)
}

INFIX <- c("+", "-", "*", "/", "%*%", "^", ":")
starts_with <- function(e, test) test(e) || (is_call_to(e, INFIX) && length(e) == 3 && starts_with(e[[2]], test))
is_negative <- function(e) (is.numeric(e) && e < 0) || (is_call_to(e, c("-", "+")) && length(e) == 2)
# Would something written straight after `e` seem to belong to its last part?
runs_on <- function(e) is_call_to(e, c("sum_over", "/")) || (is_call_to(e, INFIX) && runs_on(e[[length(e)]]))

# Put in every bracket a reader needs. A product is written without a sign, so
# this differs from R's own rules: (a / b) * c must not be written a/b c.
add_parens <- function(e) {
  if (!is.call(e) || is_var(e)) return(e)
  for (i in seq_along(e)[-1]) if (!is_missing_arg(e[[i]])) e[[i]] <- add_parens(e[[i]])
  if (is_call_to(e, "*") && is.numeric(e[[3]]) && !is.numeric(e[[2]])) e <- call("*", e[[3]], e[[2]]) # 5 s, not s 5
  wrap <- function(i, when) if (when) e[[i]] <<- call("(", e[[i]])
  neg <- function(i) starts_with(e[[i]], is_negative)
  b <- vapply(as.list(e)[-1], function(x) if (is_missing_arg(x)) 5 else binds(x), 0)
  op <- if (is.symbol(e[[1]])) as.character(e[[1]]) else ""
  if (length(e) == 2) {
    if (op %in% c("+", "-")) wrap(2, b[1] <= 1 || neg(2))
    return(e)
  }
  if (length(e) == 3) switch(op,
    "+" = { wrap(2, b[1] < 1); wrap(3, b[2] < 1 || neg(3)) },
    "-" = { wrap(2, b[1] < 1); wrap(3, b[2] <= 1 || neg(3)) },
    "*" = , "%*%" = {
      wrap(2, (b[1] < 2 && !is_negative(e[[2]])) || runs_on(e[[2]]))
      wrap(3, b[2] <= 1 || neg(3))
    },
    "/" = { wrap(2, (b[1] < 2 && !is_negative(e[[2]])) || runs_on(e[[2]])); wrap(3, b[2] <= 2 || neg(3)) },
    ":" = { wrap(2, b[1] <= 3); wrap(3, b[2] <= 3) },
    "^" = wrap(2, b[1] < 5),
    "~" = , "==" = , "<" = , ">" = , "<=" = , ">=" = { wrap(2, b[1] <= 0); wrap(3, b[2] <= 0) },
    "|" = { wrap(2, b[1] <= -1); wrap(3, b[2] <= -1) })
  if (op == "sum_over") wrap(3, b[2] <= 1 || neg(3))
  e
}

number_text <- function(x) format(x, digits = 7, scientific = abs(x) >= 1e6 || (x != 0 && abs(x) < 1e-4))

typeset <- function(e, size = 13, atoms = TRUE, labels = list()) {
  b <- typeset1(add_parens(e), size, labels)
  if (!atoms) b$atoms <- no_atoms()
  b
}

typeset1 <- function(e, size, labels = list()) {
  if (is.numeric(e)) {
    txt <- number_text(e)
    if (grepl("e", txt)) {
      m <- strsplit(txt, "e")[[1]]
      ten <- add_scripts(text_box("10", size = size),
                         sup = text_box(sub("-", "\u2212", as.character(as.integer(m[2]))),
                                        size = size * SCRIPT), size = size)
      if (m[1] == "1") return(ten)
      return(hcat(list(text_box(paste0(m[1], "\u00d7"), size = size), ten)))
    }
    return(text_box(sub("-", "\u2212", txt), "roman", size))
  }
  if (is.character(e)) return(text_box(e, "roman", size))
  if (is.logical(e)) return(text_box(as.character(e), "roman", size))
  if (is_var(e)) return(var_box(e, size, labels))
  op <- if (is.symbol(e[[1]])) as.character(e[[1]]) else NA_character_
  arg <- function(i) typeset1(e[[i + 1]], size, labels)
  n <- length(e) - 1

  if (op %in% "(") return(paren_box(arg(1), size))
  if (op %in% c("+", "-") && n == 1) {
    return(hcat(list(text_box(BINARY[[op]], size = size), arg(1)), 0.04 * size))
  }
  if (op %in% names(BINARY) && n == 2) {
    return(hcat(list(arg(1), sign_box(op, size), arg(2)), 0.22 * size))
  }
  if (op %in% c("*", "%*%")) {
    if (starts_with(e[[3]], is.numeric)) return(hcat(list(arg(1), text_box("\u00d7", size = size), arg(2)), 0.2 * size))
    return(hcat(list(arg(1), arg(2)), 0.14 * size))
  }
  if (op %in% "/") return(hcat(list(arg(1), text_box("/", size = size), arg(2)), 0.05 * size))
  if (op %in% "|") return(hcat(list(arg(1), text_box("|", size = size), arg(2)), 0.1 * size))
  if (op %in% ":") return(hcat(list(arg(1), text_box(":", size = size), arg(2)), 0.03 * size))
  if (op %in% "^") return(add_scripts(arg(1), sup = typeset1(e[[3]], size * SCRIPT, labels), size = size))

  if (op %in% "diag") return(hcat(list(text_box("diag", size = size), paren_box(arg(1), size)), 0.02 * size))
  if (op %in% "sqrt" && n == 1) return(root_box(typeset1(strip_parens(e[[2]]), size, labels), size))
  if (op %in% "sum_over") {
    sigma <- shift_box(text_box("\u03a3", size = size * 1.3), 0, -0.1 * size)
    from <- if (n == 4) call("==", e[[2]], e[[4]]) else e[[2]]
    sigma <- add_scripts(sigma, typeset(from, size * SCRIPT, atoms = FALSE),
                         if (n == 4) typeset(e[[5]], size * SCRIPT, atoms = FALSE), size = size)
    return(hcat(list(sigma, arg(2)), 0.12 * size))
  }
  if (length(e) == 1) return(text_box(paste0(expr_key(e), "()"), "roman", size))
  args <- lapply(as.list(e)[-1], typeset1, size = size, labels = labels)
  inner <- args[[1]]
  for (a in args[-1]) inner <- hcat(list(inner, text_box(",", size = size), a), c(0, 0.2 * size))
  fun <- expr_key(e[[1]])
  if (fun %in% names(FUNCTIONS)) fun <- FUNCTIONS[[fun]]
  hcat(list(text_box(fun, "roman", size), paren_box(inner, size)), 0.03 * size)
}
