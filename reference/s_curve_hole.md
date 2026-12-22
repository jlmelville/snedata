# S-curve with a hole data set.

Simulation data randomly sampled from an S-shaped curve with a hole.

## Usage

``` r
s_curve_hole(n_samples = 100, noise = 0, as = c("data.frame", "list"))
```

## Arguments

- n_samples:

  The number of points to create making up the S-shaped curve. The
  result may have fewer rows after removing points for the hole.

- noise:

  Add random noise normally-distributed with mean 0 and standard
  deviation `noise`.

- as:

  Return a `"data.frame"` (default) or a `"list"` with the underlying
  coordinates for evaluating an embedding.

## Value

The data frame or list described in
[`s_curve()`](https://jlmelville.github.io/snedata/reference/s_curve.md),
restricted to the retained points. Colors use the full sample's scale.

## Details

Creates a series of points sampled from an S-shaped curve in 3D, with
optional normally-distributed noise. The S shape is oriented such that
you should be able to see it if you plot `x` against `z`. Points whose
observed squared distance from `(0, 1, 0)` is at most 0.3 are removed
after adding noise. The same rows are removed from every output
component.

The intrinsic coordinates unwrap the original surface. Straight lines
across the hole underestimate geodesic distances when paths must go
around the missing region.

Points are colored based on their distance along the curve.

This data set is based on
[`s_curve()`](https://jlmelville.github.io/snedata/reference/s_curve.md)
and is used to assess the behavior of the PaCMAP method of Wang and
co-workers (2021).

## References

Wang, Y., Huang, H., Rudin, C., & Shaposhnik, Y. (2021). Understanding
how dimension reduction tools work: an empirical approach to deciphering
t-SNE, UMAP, TriMAP, and PaCMAP for data visualization. *J Mach. Learn.
Res*, *22*, 1-73.

## See also

the [PaCMAP homepage](https://github.com/YingfanWang/PaCMAP).

## Examples

``` r
# Unroll the surface to see the hole.
set.seed(42)
sheet <- s_curve_hole(1000, as = "list")
plot(sheet$intrinsic, col = sheet$meta$color, pch = 16, asp = 1)
```
