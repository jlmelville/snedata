# Two Equal Size Clusters

Two gaussians with equal size and bandwidth, from "How to Use t-SNE
Effectively".

## Usage

``` r
two_clusters_data(n, dim = 50, as = c("data.frame", "list"))
```

## Arguments

- n:

  Number of points per gaussian.

- dim:

  Dimension of the gaussians. You may pass a vector of length 2 to
  create clusters of different dimensionalities, with the smaller
  cluster having zeros in the extra dimensions.

- as:

  Return a data frame (the default) or a list.

## Value

A data frame with coordinate columns `X1` through `Xdim` and a `color`
column. With `as = "list"`, `data` is the coordinate matrix and `meta`
is a data frame with one row per point. Its `cluster` factor identifies
the Gaussian that generated each point, numbered from 1 in sampling
order. Its `color` column gives the plotting colors.

## Details

Creates a dataset consisting of two symmetric gaussian distributions
with equal number of points and standard deviation 1, separated by a
distance of 10 units. Points are colored depending on which cluster they
belong to.

## References

<https://distill.pub/2016/misread-tsne/>

## See also

Other distill functions:
[`circle_data()`](https://jlmelville.github.io/snedata/reference/circle_data.md),
[`cube_data()`](https://jlmelville.github.io/snedata/reference/cube_data.md),
[`gaussian_data()`](https://jlmelville.github.io/snedata/reference/gaussian_data.md),
[`grid_data()`](https://jlmelville.github.io/snedata/reference/grid_data.md),
[`link_data()`](https://jlmelville.github.io/snedata/reference/link_data.md),
[`long_cluster_data()`](https://jlmelville.github.io/snedata/reference/long_cluster_data.md),
[`long_gaussian_data()`](https://jlmelville.github.io/snedata/reference/long_gaussian_data.md),
[`ortho_curve()`](https://jlmelville.github.io/snedata/reference/ortho_curve.md),
[`random_circle_cluster_data()`](https://jlmelville.github.io/snedata/reference/random_circle_cluster_data.md),
[`random_circle_data()`](https://jlmelville.github.io/snedata/reference/random_circle_data.md),
[`random_jump()`](https://jlmelville.github.io/snedata/reference/random_jump.md),
[`random_walk()`](https://jlmelville.github.io/snedata/reference/random_walk.md),
[`simplex_data()`](https://jlmelville.github.io/snedata/reference/simplex_data.md),
[`subset_clusters_data()`](https://jlmelville.github.io/snedata/reference/subset_clusters_data.md),
[`three_clusters_data()`](https://jlmelville.github.io/snedata/reference/three_clusters_data.md),
[`trefoil_data()`](https://jlmelville.github.io/snedata/reference/trefoil_data.md),
[`two_different_clusters_data()`](https://jlmelville.github.io/snedata/reference/two_different_clusters_data.md),
[`unlink_data()`](https://jlmelville.github.io/snedata/reference/unlink_data.md)

## Examples

``` r
df <- two_clusters_data(n = 50, dim = 2)
# two clusters with 10 members each, first 10 sampled from a 3D gaussian,
# second 10 are sampled from a 4D gaussian
df <- two_clusters_data(n = 10, dim = c(3, 4))

x <- two_clusters_data(n = 50, dim = 2, as = "list")
# Compare the mean of the first coordinate in each cluster
tapply(x$data[, 1], x$meta$cluster, mean)
#>           1           2 
#> -0.03338204  9.83747086 
```
