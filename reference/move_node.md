# Adjust a diagram

`move_node()` nudges one part of the picture; arrows follow it.
`relabel()` changes how a quantity is written, everywhere it appears.
`drop_node()` removes a part along with its arrows.

## Usage

``` r
move_node(d, node, dx = 0, dy = 0)

relabel(d, name, label)

drop_node(d, node)
```

## Arguments

- d:

  A `bayes_diagram`.

- node:

  The quantity whose distribution or formula to change, such as
  `"sigma"` or `"beta[1]"`. For the symbol at the very bottom, use
  `"leaf:y[i]"`.

- dx, dy:

  How far to move: right and up are positive. One unit is the width
  (`dx`) or height (`dy`) of a distribution picture.

- name:

  The quantity's name, without subscripts.

- label:

  The new text. Greek names such as `"eta"` become letters.

## Value

The changed diagram.

## Examples

``` r
d <- bayes_diagram(y[i] ~ normal(mu, sigma), mu ~ normal(M, S), sigma ~ uniform(L, H))
d |> move_node("sigma", dx = 0.5) |> relabel("mu", "eta")
```
