# Hairpin data set.

Fold a rectangular strip back on itself. Plot `x` against `z` to see the
two parallel faces and the turn that joins them. Color follows the
distance along the strip.

## Usage

``` r
hairpin(
  n = 4000,
  radius = 0.09,
  separation = 2 * radius,
  noise = 0.003,
  as = c("data.frame", "list")
)
```

## Arguments

- n:

  Number of points to create.

- radius:

  Positive radius of each quarter circle.

- separation:

  Distance between the flat faces. Must be at least twice `radius`. The
  turn must leave room for both faces.

- noise:

  Standard deviation of independent Gaussian noise added to each
  coordinate after bending. Set to zero for a clean strip.

- as:

  Return a `"data.frame"` (default) or a `"list"` with the underlying
  coordinates for evaluating an embedding.

## Value

By default, a data frame with `x`, `y`, `z` and `color` columns. With
`as = "list"`, each component has one row per sample.

- `data` is the observed three-column coordinate matrix.

- `intrinsic` is the unrolled two-column matrix of signed distance `t`
  along the strip from its midpoint and height `y` across it.

- `meta` is a data frame with `t`, `y` and `color`.

- `noiseless` is the three-column coordinate matrix before adding noise.

## Details

Points are sampled uniformly on a flat strip of length 1.3 and width
0.32. By default the turn is a semicircle. Increasing `separation`
inserts a straight section of length `separation - 2 * radius` between
two quarter circles. The turn uses `pi * radius` units of strip plus the
length of the straight section. The two flat faces share the rest
equally.

To bend the same strip in different ways, reset the seed before each
call and change only `radius` and `separation`. Each point keeps its
position on the unrolled strip, its color and its noise.

## Examples

``` r
# Keep the default gap but make the corners sharper.
set.seed(42)
sharp <- hairpin(
  radius = 0.014,
  separation = 0.180
)
with(sharp, plot(x, z, col = color, pch = 16, asp = 1))
```
