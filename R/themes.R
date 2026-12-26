theme_spec <- function(name = "textbook", route = "straight") {
  base <- list(
    ink = "#1A1A1A", arrow = "#1A1A1A", muted = "#4A4A4A",
    fill = "#CFE5F4", stroke = "#2F78A8", guide = "#2F78A8", background = "#FFFFFF",
    size = 14, name_size = 10, rel_size = 13, lwd = 0.9, curve_lwd = 1.3,
    icon_w = 94, icon_h = 52, route = route
  )
  utils::modifyList(base, switch(name,
    textbook = list(),
    modern = list(ink = "#1F2430", arrow = "#5B6475", muted = "#5B6475", fill = "#F6D9C4",
                  stroke = "#B4511B", guide = "#B4511B"),
    mono = list(ink = "#000000", arrow = "#000000", muted = "#333333", fill = "#E4E4E4",
                stroke = "#000000", guide = "#555555"),
    dark = list(ink = "#F2F2F2", arrow = "#C9D1D9", muted = "#C9D1D9", fill = "#1F4E6E",
                stroke = "#8CC8EE", guide = "#8CC8EE", background = "#12181F"),
    stop("Unknown theme: ", name, call. = FALSE)
  ))
}
