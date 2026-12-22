# S-curve data set.

Simulation data randomly sampled from an S-shaped curve. Translated from
the [scikit-learn](https://scikit-learn.org/stable/index.html) Python
function `sklearn.datasets.make_s_curve`.

## Usage

``` r
s_curve(n_samples = 100, noise = 0, as = c("data.frame", "list"))
```

## Arguments

- n_samples:

  The number of points to create.

- noise:

  Add random noise normally-distributed with mean 0 and standard
  deviation `noise`.

- as:

  Return a `"data.frame"` (default) or a `"list"` with the underlying
  coordinates for evaluating an embedding.

## Value

By default, a data frame with `x`, `y`, `z` and `color` columns. With
`as = "list"`, each component has one row per sample.

- `data` is the observed three-column coordinate matrix.

- `intrinsic` is the unrolled two-column matrix of signed arc length `t`
  from the middle of the S and height `y`, both before adding noise.

- `meta` is a data frame with the sampling parameters `t` and `y`, plus
  `color`.

- `noiseless` is the three-column coordinate matrix before adding noise.

## Details

Creates a series of points sampled from an S-shaped curve in 3D, with
optional normally-distributed noise. The S shape is oriented such that
you should be able to see it if you plot `x` against `z`.

Points are colored based on their distance along the curve.

## References

Buitinck, L., Louppe, G., Blondel, M., Pedregosa, F., Mueller, A.,
Grisel, O., ... & Varoquaux, G. (2013). API design for machine learning
software: experiences from the scikit-learn project. *arXiv preprint*
*arXiv:1309.0238*.

## Examples

``` r
set.seed(42)
curve <- s_curve(500, noise = 0.05)
with(curve, plot(x, z, col = color, pch = 16, asp = 1))
```
