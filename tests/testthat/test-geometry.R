for (arrow in c("straight", "curved")) {
  test_that(paste("pictures have no overlaps, misses or cut-offs:", arrow), {
    for (f in list(regression, two_level, varying)) {
      expect_identical(problems(theme_diagram(f(), arrows = arrow)), character())
    }
  })
}

test_that("the checker notices planted faults", {
  d <- regression()
  expect_match(problems(move_node(d, "sigma", dx = -1)), "overlap|through|label", all = FALSE)
  sc <- diagram_scene(d)
  sc$arrows[[1]]$tip <- sc$arrows[[1]]$tip + c(0, 9)
  expect_match(check_scene(sc, d$nodes, d$edges), "misses its symbol", all = FALSE)
  sc <- diagram_scene(d); sc$extent[2] <- sc$extent[2] - 20
  expect_match(check_scene(sc, d$nodes, d$edges), "cut off", all = FALSE)
})

test_that("every distribution draws, with every parameter on a free spot", {
  for (sp in all_dists()) {
    p <- lapply(names(sp$slots), function(s) as.name(substr(s, 1, 1)))
    names(p) <- names(sp$slots)
    d <- build_diagram(list(stoch(quote(y[i]), sp$name, p, "i")))
    expect_identical(problems(d), character(), info = sp$name)
    a <- lapply(draw_node(d$nodes[[1]], theme_spec())$slots, function(k) atom_extent(k[1, ]))
    if (length(a) > 1) for (q in utils::combn(length(a), 2, simplify = FALSE)) {
      expect_false(boxes_meet(a[[q[1]]], a[[q[2]]], 0), info = sp$name)
    }
  }
})

test_that("curves are the real densities", {
  cv <- .dists$normal$curve()
  expect_equal(cv$y, dnorm(cv$x * 6.2 - 3.1) / dnorm(0))
  expect_equal(.dists$binomial$curve()$y, dbinom(0:8, 8, 0.5) / max(dbinom(0:8, 8, 0.5)))
})

test_that("each variable in an expression is found where it is painted", {
  b <- typeset(quote(beta[0] + beta[1] * x[i]), 14)
  top <- b$atoms[b$atoms$key %in% c("beta[0]", "beta[1]", "x[i]"), ]
  expect_identical(top$key, c("beta[0]", "beta[1]", "x[i]"))
  expect_true(all(top$x1[1:2] < top$x0[2:3]))
})

test_that("a character the font lacks is an error, not a blank", {
  expect_error(text_box("\u4e2d"), "no glyph")
})

test_that("arrows packed side by side are not labelled on top of each other", {
  d <- as_bayes_diagram(jags_model("model { y ~ dnorm(th[1] - th[2], 1) for (j in 1:2) { th[j] ~ dnorm(0, 1) } }"), quiet = TRUE)
  expect_identical(problems(d), character())
  s <- diagram_scene(d)
  expect_true(any(vapply(s$arrows, function(a) !is.null(a$label), TRUE)))
  # and the check does notice a label that sits on an arrow
  p <- s$arrows[[2]]$path; mid <- colMeans(p[1:2, ])
  s$arrows[[1]]$label <- c(mid[[1]] - 3, mid[[1]] + 3, mid[[2]] - 3, mid[[2]] + 3)
  expect_match(check_scene(s, d$nodes, d$edges), "label on an arrow", all = FALSE)
})

test_that("neighbouring labels do not read as one", {
  skip_if_not_installed("brms")
  skip_if_not_installed("lme4")
  d <- as_bayes_diagram(brms::bf(Reaction ~ Days + (Days | Subject)), data = lme4::sleepstudy, quiet = TRUE)
  expect_identical(problems(d), character())
  # and the check does notice two labels side by side
  s <- diagram_scene(d)
  k <- which(!vapply(s$arrows, function(a) is.null(a$label), TRUE))[1:2]
  l <- s$arrows[[k[1]]]$label
  s$arrows[[k[2]]]$label <- l + (l[2] - l[1] + 8) * c(1, 1, 0, 0)
  expect_match(check_scene(s, d$nodes, d$edges), "labels run together", all = FALSE)
})
