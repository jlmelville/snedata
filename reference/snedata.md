# snedata: Datasets for dimensionality reduction

Generate synthetic data or download benchmark datasets to explore how
dimensionality reduction methods handle curves, clusters, images and
text.

## Details

Use
[`swiss_roll()`](https://jlmelville.github.io/snedata/reference/swiss_roll.md)
to try unrolling a surface or
[`two_clusters_data()`](https://jlmelville.github.io/snedata/reference/two_clusters_data.md)
to compare groups with different numbers of dimensions. For image
datasets such as
[`download_mnist()`](https://jlmelville.github.io/snedata/reference/download_mnist.md),
`as = "list"` keeps pixel values in `data` and labels in `meta`. Use
only the features as input to an embedding.

The [datasets
guide](https://jlmelville.github.io/snedata/articles/datasets.html)
compares dataset sizes, optional packages and data sources. Browse the
[function
reference](https://jlmelville.github.io/snedata/reference/index.html)
for the full list of generators, downloaders and viewers.

## See also

Useful links:

- <https://jlmelville.github.io/snedata/>

- <https://github.com/jlmelville/snedata>

- Report bugs at <https://github.com/jlmelville/snedata/issues>

## Author

**Maintainer**: James Melville <jlmelville@gmail.com>

Authors:

- James Melville <jlmelville@gmail.com>

## Examples

``` r
set.seed(42)
roll <- swiss_roll(100)
plot(roll$x, roll$y, col = roll$color, pch = 16, asp = 1)

```
