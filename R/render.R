# Scene -> grid. The whole picture scales as one, text and line widths included.

MARGIN <- 10

scene_size <- function(scene) {
  e <- scene$extent
  c(width = e[2] - e[1] + 2 * MARGIN, height = e[4] - e[3] + 2 * MARGIN) / 72
}

scene_grob <- function(scene, max_scale = Inf) {
  grid::gTree(scene = scene, max_scale = max_scale, cl = "bayes_diagram_grob")
}

#' @importFrom grid makeContent
#' @export
makeContent.bayes_diagram_grob <- function(x) {
  sc <- x$scene; th <- sc$theme
  size <- scene_size(sc) * 72
  avail <- c(grid::convertWidth(grid::unit(1, "npc"), "bigpts", TRUE),
             grid::convertHeight(grid::unit(1, "npc"), "bigpts", TRUE))
  s <- min(avail / size, x$max_scale)
  ox <- (avail[1] - s * size[1]) / 2 + s * (MARGIN - sc$extent[1])
  oy <- (avail[2] - s * size[2]) / 2 + s * (MARGIN - sc$extent[3])
  U <- function(v, o) grid::unit(v * s + o, "bigpts")
  lwd <- function(w) w * s * 96 / 72 # points to R line widths (1/96 inch)

  draw <- function(p) switch(p$type,
    area = grid::polygonGrob(U(p$x, ox), U(p$y, oy), gp = grid::gpar(fill = p$fill, col = NA)),
    line = grid::polylineGrob(U(p$x, ox), U(p$y, oy),
      gp = grid::gpar(col = p$col, lwd = lwd(p$lwd), lty = p$lty, lineend = p$end, linejoin = "round")),
    text = {
      g <- p$box$glyphs
      parts <- lapply(seq_len(nrow(g)), function(i) {
        o <- glyph_shape(g$index[i], g$face[i]); k <- g$size[i] / UNITS
        if (!length(o$x)) return(NULL)
        data.frame(x = o$x * k + g$x[i], y = o$y * k + g$y[i], id = o$contour, glyph = i)
      })
      d <- do.call(rbind, parts)
      ink <- grid::pathGrob(U(d$x, ox), U(d$y, oy), id = d$id, pathId = d$glyph, rule = "winding",
                            gp = grid::gpar(fill = p$col, col = NA))
      r <- p$box$rules
      if (!nrow(r)) return(ink)
      grid::grobTree(ink, grid::segmentsGrob(U(r$x0, ox), U(r$y, oy), U(r$x1, ox), U(r$y1, oy),
                                             gp = grid::gpar(col = p$col, lwd = lwd(r$lwd), lineend = "round")))
    })
  bg <- grid::rectGrob(gp = grid::gpar(fill = th$background, col = NA))
  grid::setChildren(x, do.call(grid::gList, c(list(bg), lapply(sc$shapes, draw))))
}

save_scene <- function(scene, file, scale = 1, dpi = 300, alt = NULL) {
  size <- scene_size(scene) * scale
  ext <- tolower(tools::file_ext(file))
  switch(ext,
    pdf = grDevices::pdf(file, width = size[1], height = size[2], title = "Bayesian model diagram"),
    svg = svglite::svglite(file, width = size[1], height = size[2]),
    png = ragg::agg_png(file, width = size[1], height = size[2], units = "in", res = dpi),
    stop("Use a file ending in .pdf, .svg or .png", call. = FALSE))
  tryCatch({
    grid::grid.newpage()
    grid::grid.draw(scene_grob(scene))
  }, finally = grDevices::dev.off())
  if (ext == "svg" && !is.null(alt)) describe_svg(file, alt)
  invisible(file)
}

# Give an SVG the title and description that screen readers announce.
describe_svg <- function(file, alt) {
  esc <- function(x) gsub(">", "&gt;", gsub("<", "&lt;", gsub("&", "&amp;", x, fixed = TRUE), fixed = TRUE), fixed = TRUE)
  x <- readLines(file, encoding = "UTF-8", warn = FALSE)
  i <- grep("<svg ", x, fixed = TRUE)[1]
  x[i] <- sub("<svg ", "<svg role='img' aria-labelledby='bd-title bd-desc' ", x[i], fixed = TRUE)
  x <- append(x, c("<title id='bd-title'>Bayesian model diagram</title>",
                   paste0("<desc id='bd-desc'>", esc(alt), "</desc>")), i)
  con <- file(file, "wb"); on.exit(close(con))
  writeLines(enc2utf8(x), con, useBytes = TRUE)
}
