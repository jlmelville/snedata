# Swiss Roll Data Set

Simulation data randomly sampled from a 2D plane curled up into 3
dimensions.

## Usage

``` r
swiss_roll(
  n = 1000,
  min_phi = 1.5 * pi,
  max_phi = 4.5 * pi,
  max_z = 10,
  as = c("data.frame", "list")
)
```

## Arguments

- n:

  Number of points to create.

- min_phi:

  Minimum value of the range of `phi` to sample from.

- max_phi:

  Maximum value of the range of `phi` to sample from.

- max_z:

  Upper limit for `z`. The lower limit is zero.

- as:

  Return a `"data.frame"` (default) or a `"list"` with the underlying
  coordinates for evaluating an embedding.

## Value

By default, a data frame with `x`, `y`, `z` and `color` columns. With
`as = "list"`, each component has one row per sample.

- `data` is the observed three-column coordinate matrix.

- `intrinsic` is the unrolled two-column matrix. Its coordinates are arc
  length along the spiral measured from angle zero and height `z`.
  Euclidean distances here give distances along the surface.

- `meta` is a data frame of sampling parameters `phi` (radians) and `z`,
  plus `color`.

- `noiseless` equals `data` because the roll has no added noise.

## Details

Creates a series of points randomly sampled from a swiss roll-shaped
manifold: a two-dimensional plane which has been rolled up into a spiral
shape. Or just look at a swiss roll.

The formula for sampling the x, y, and z coordinates used in this
dataset is from that given in the Stochastic Proximity Embedding paper
by Agrafiotis and Xu (I don't know who originally came up with the data
set, though):

    x <- phi * cos(phi)
    y <- phi * sin(phi)

where `phi` is sampled between `3 * pi / 2` and `4.5 * pi`, and `z` is
sampled between 0 and 10. The ranges of `phi` and `z` can be modified,
if desired.

Hue varies with the angle `phi`. Equal changes in angle cover more arc
length towards the outside of the spiral.

## References

I first saw the equations in

Agrafiotis, D. K., & Xu, H. (2002). A self-organizing principle for
learning nonlinear manifolds. *Proceedings of the National Academy of
Sciences*, *99*(25), 15869-15872.

But the dataset turns up everywhere, most notably:

Roweis, S. T., & Saul, L. K. (2000). Nonlinear dimensionality reduction
by locally linear embedding. *Science*, *290*(5500), 2323-2326.

If the idea of flattening a Swiss Roll didn't originate in that
publication, it was certainly popularized for its use in nonlinear
dimensionality reduction. A Matlab-formatted version of that dataset is
still available at:

[http://web.mit.edu/cocosci/isomap/datasets.html](http://web.mit.edu/cocosci/isomap/datasets.md)

I'm not sure exactly what parameters were used to generate it, but you
can get something similar by calling:
`swiss_roll(n = 20000, min_phi = 1.5 * pi, max_phi = 4.5 * pi, max_z = 50)`

## Examples

``` r
if (FALSE) { # \dontrun{
swiss1000 <- swiss_roll(n = 1000)
# Coloring should be obvious with a 2D plot of the cross section:
plot(swiss1000$x, swiss1000$y, col = swiss1000$color, pch = 20)
} # }
```
