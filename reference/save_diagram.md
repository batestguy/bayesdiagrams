# Save a diagram to a file

Save a diagram to a file

## Usage

``` r
save_diagram(d, file, scale = 1, width = NULL, dpi = 300)
```

## Arguments

- d:

  A `bayes_diagram`.

- file:

  File name ending in `.pdf`, `.svg` or `.png`.

- scale:

  Enlargement. At 1, symbols are about 14 points high.

- width:

  Width in inches. If given, it replaces `scale`; the height follows, so
  the picture is never stretched.

- dpi:

  Dots per inch, for PNG only.

## Value

The file name, invisibly.

## Details

Text is drawn as shapes, so the file looks the same on every computer,
but text in it cannot be selected or searched. SVG files carry the
[`alt_text()`](https://batestguy.github.io/bayesdiagrams/reference/alt_text.md)
description for screen readers.

## Examples

``` r
d <- bayes_diagram(y[i] ~ poisson(lambda), lambda ~ gamma(S, R))
save_diagram(d, file.path(tempdir(), "poisson.svg"))
```
