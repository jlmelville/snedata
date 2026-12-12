#' snedata: Datasets for dimensionality reduction
#'
#' Generate synthetic data or download benchmark datasets to explore how
#' dimensionality reduction methods handle curves, clusters, images and text.
#'
#' Use [swiss_roll()] to try unrolling a surface or [two_clusters_data()] to
#' compare groups with different numbers of dimensions. For image datasets
#' such as [download_mnist()], `as = "list"` keeps pixel values in `data` and
#' labels in `meta`. Use only the features as input to an embedding.
#'
#' The [datasets guide](https://jlmelville.github.io/snedata/articles/datasets.html)
#' compares dataset sizes, optional packages and data sources. Browse the
#' [function reference](https://jlmelville.github.io/snedata/reference/index.html)
#' for the full list of generators, downloaders and viewers.
#'
#' @examples
#' set.seed(42)
#' roll <- swiss_roll(100)
#' plot(roll$x, roll$y, col = roll$color, pch = 16, asp = 1)
#'
#' @name snedata
"_PACKAGE"
