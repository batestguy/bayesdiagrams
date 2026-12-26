# Runs the JAGS reader over the models in Kruschke's published programs.
#
#   Rscript data-raw/check-book-models.R <folder holding the unzipped programs> [output folder]
#
# The programs carry no licence, so they are never copied into this repository.
# Get DBDA2Eprograms.zip from the book's website and unzip it anywhere outside.
# Exit status is 1 if any model draws with a measured fault.
a <- commandArgs(TRUE)
if (!length(a) || !dir.exists(a[1])) stop("Give the folder holding the unzipped programs.")
out <- if (length(a) > 1) a[2] else file.path(tempdir(), "book")
dir.create(out, showWarnings = FALSE, recursive = TRUE)
pkgload::load_all(".", quiet = TRUE)

models <- list()
for (f in sort(list.files(a[1], "\\.R$", full.names = TRUE))) {
  if (grepl("^Stan", basename(f))) next
  txt <- paste(readLines(f, encoding = "latin1", warn = FALSE), collapse = "\n")
  for (q in c("\"", "'")) {
    m <- regmatches(txt, gregexpr(sprintf("(?s)model[sS]tring\\s*(=|<-)\\s*(paste0?\\(\\s*)?%s[^%s]*%s", q, q, q), txt, perl = TRUE))[[1]]
    m <- sub(sprintf("(?s)^[^%s]*%s(.*)%s$", q, q, q), "\\1", m, perl = TRUE)
    for (code in m[grepl("model\\s*\\{", m)]) models[[sub("\\.R$", "", basename(f))]] <- code
  }
}
res <- vapply(names(models), function(n) {
  tryCatch({
    d <- as_bayes_diagram(jags_model(models[[n]]), quiet = TRUE)
    s <- diagram_scene(d)
    save_scene(s, file.path(out, paste0(n, ".png")), dpi = 100)
    p <- check_scene(s, d$nodes, d$edges)
    if (length(p)) paste("FAULT:", paste(p, collapse = "; ")) else "ok"
  }, error = function(e) paste("STOPPED:", conditionMessage(e)))
}, "")
cat(sprintf("%-60s %s\n", names(res), res), sep = "")
cat(sprintf("\n%d models: %d clean, %d stopped with a message, %d with a fault.\nPictures: %s\n",
            length(res), sum(res == "ok"), sum(grepl("^STOPPED", res)), sum(grepl("^FAULT", res)), out))
quit(status = as.integer(any(grepl("^FAULT", res))))
