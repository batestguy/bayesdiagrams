test_that("files are written in each format, and are not blank", {
  d <- regression(); dir <- withr::local_tempdir()
  for (x in c("pdf", "svg", "png")) {
    f <- file.path(dir, paste0("d.", x))
    expect_identical(save_diagram(d, f, dpi = 60), f)
    expect_gt(file.size(f), 5000)
  }
  svg <- readLines(file.path(dir, "d.svg"), encoding = "UTF-8")
  expect_match(svg, "aria-labelledby", all = FALSE)
  expect_match(svg, "<desc id='bd-desc'>Diagram of a Bayesian model", all = FALSE)
  expect_gt(sum(grepl("<path", svg)), 20)
  expect_error(save_diagram(d, file.path(dir, "d.docx")), "pdf, .svg or .png")
})

test_that("width sets the width", {
  f <- withr::local_tempfile(fileext = ".svg")
  save_diagram(regression(), f, width = 5)
  expect_match(readLines(f, 2)[2], "width='360.00pt'")
})

test_that("the description reads as sentences", {
  expect_identical(
    alt_text(bayes_diagram(y[i] ~ poisson(lambda), lambda ~ gamma(S, R))),
    paste("Diagram of a Bayesian model. For each i, y i has a Poisson distribution with rate lambda.",
          "lambda has a gamma distribution with shape S and rate R."))
})

test_that("pictures have not changed", {
  skip_on_cran(); skip_if_not_installed("vdiffr")
  # curves come from the platform's maths library, so compare on one platform
  skip_on_os(c("mac", "linux", "solaris"))
  vdiffr::expect_doppelganger("regression", function() plot(regression()))
  vdiffr::expect_doppelganger("two-level", function() plot(theme_diagram(two_level(), "mono", arrows = "curved")))
})

test_that("every sign the package writes can be drawn", {
  signs <- c(GREEK, FUNCTIONS, setdiff(BINARY, c("<=", ">=")), "\u00d7", "\u03a3", "\u2212", "|", ":", ",", "\u2026", "(", ")", "/")
  for (s in signs) for (face in c("roman", "italic")) expect_no_error(text_box(s, face))
  for (e in expression(sqrt(tau), 1 / sqrt(a + b), sqrt(sqrt(x[i])), a <= b, a >= 1)) {
    b <- typeset(e)
    expect_gt(nrow(b$rules), 0)
    expect_true(all(expr_vars(e) |> vapply(expr_key, "") %in% b$atoms$key))
  }
})

test_that("a precision with its own prior, the commonest JAGS form, is drawn", {
  d <- jags("model { for (i in 1:N) { y[i] ~ dnorm(mu, tau) } mu ~ dnorm(0, 0.001) tau ~ dgamma(0.01, 0.01) }")
  f <- tempfile(fileext = ".png"); save_diagram(d, f)
  expect_identical(problems(d), character())
  expect_gt(file.size(f), 5000)
})
