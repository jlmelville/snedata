# simulation data used in "How to Use t-SNE Effectively"
# https://distill.pub/2016/misread-tsne/
# https://github.com/distillpub/post--misread-tsne

#' 2D Grid
#'
#' 2D grid data from "How to Use t-SNE Effectively".
#'
#' Creates a two-dimensional square grid with equal spacing between points.
#' Point color goes from dark to light with increasing `x` coordinate and
#' from green to blue with increasing `y`.
#'
#' @param n Number of points per side.
#' @return Data frame with coordinates in the `x` and `y` columns,
#'  and a per-point color in the `color` column.
#' @examples
#' df <- grid_data(n = 10)
#' @family distill functions
#' @references <https://distill.pub/2016/misread-tsne/>
#' @export
grid_data <- function(n = 10) {
  n <- positive_integer_scalar(n, "n")
  df <- expand.grid(seq_len(n), seq_len(n))
  colnames(df) <- c("x", "y")
  g <- floor(linear_map(df$x, 0, 255))
  b <- floor(linear_map(df$y, 0, 255))
  df$color <- grDevices::rgb(red = 20, green = g, blue = b, maxColorValue = 255)
  df
}

#' Symmetric Gaussian
#'
#' Symmetric gaussian data from "How to Use t-SNE Effectively".
#'
#' Creates a randomly-sampled symmetric gaussian dataset of the specified
#' dimension.
#'
#' @param n Number of points.
#' @param dim Dimension of the gaussian.
#' @param sd Standard deviation.
#' @param color A single color, a vector of `n` colors, or `NULL` (the default).
#' @return A data frame with coordinate columns `X1` through `Xdim`.
#'   Supplying colors adds a `color` column.
#' @examples
#' df <- gaussian_data(n = 50, dim = 2)
#' @family distill functions
#' @references <https://distill.pub/2016/misread-tsne/>
#' @export
gaussian_data <- function(n, dim, sd = 1, color = NULL) {
  n <- positive_integer_scalar(n, "n")
  dim <- positive_integer_scalar(dim, "dim")
  sd <- nonnegative_finite_scalar(sd, "sd")
  if (!is.null(color)) {
    validate_point_colors(color, n)
  }
  df <- coordinate_frame(matrix(stats::rnorm(n * dim, sd = sd), ncol = dim))
  if (!is.null(color)) {
    df$color <- color
  }
  df
}

#' Elongated Gaussian Ellipsoid
#'
#' Elongated gaussian data from "How to Use t-SNE Effectively".
#'
#' Creates a randomly-sampled gaussian dataset of the specified
#' dimension, with standard deviation following the harmonic series: the first
#' column has standard deviation 1, the second 1/2, the third 1/3 and so on.
#'
#' @param n Number of points.
#' @param dim Dimension of the gaussian.
#' @param color A single color, a vector of `n` colors, or `NULL` (the default).
#' @return A data frame with coordinate columns `X1` through `Xdim`.
#'   Supplying colors adds a `color` column.
#' @examples
#' df <- long_gaussian_data(n = 50, dim = 2)
#' @family distill functions
#' @references <https://distill.pub/2016/misread-tsne/>
#' @export
long_gaussian_data <- function(n, dim, color = NULL) {
  df <- gaussian_data(n, dim, color = color)
  for (j in seq_len(dim)) {
    df[, j] <- df[, j] / j
  }
  df
}

# Distill's angleColor uses the same scale regardless of the sample range.
angle_colors <- function(theta) {
  hue_colors(floor(300 * theta / (2 * pi)), 50, 50)
}

circle_colors <- function(n) {
  # Preserve Distill's operation order at integer hue boundaries. The existing
  # theta_unif() rounds slightly differently and still defines the coordinates.
  angle_colors(2 * pi * (seq_len(n) - 1L) / n)
}

step_colors <- function(n) {
  angle_colors(1.5 * pi * (seq_len(n) - 1L) / n)
}

theta_to_circle_df <- function(theta, color) {
  data.frame(
    x = cos(theta),
    y = sin(theta),
    color = color,
    stringsAsFactors = FALSE
  )
}

#' Uniform 2D Circle
#'
#' 2D circle data with uniform spacing from "How to Use t-SNE Effectively".
#'
#' Creates a dataset where the points are located on the circumference of a
#' circle of unit radius, where the angle subtended by the point at the center
#' of the circle has been uniformly sampled. Each point has a color linearly
#' mapped from the angle to a rainbow color scheme.
#'
#' @param n Number of points around the circle.
#' @return Data frame with x and y coordinates in the columns `x` and
#'  `y` respectively, and color in the `color` column.
#' @examples
#' df <- circle_data(n = 50)
#' @family distill functions
#' @references <https://distill.pub/2016/misread-tsne/>
#' @export
circle_data <- function(n) {
  n <- positive_integer_scalar(n, "n")
  theta_to_circle_df(theta_unif(n), circle_colors(n))
}

#' Random 2D Circle
#'
#' Random points on a 2D circle from "How to Use t-SNE Effectively".
#'
#' Creates a dataset where the points are located on the circumference of a
#' circle of unit radius, where the angle subtended by the point at the center
#' of the circle has been randomly sampled. Each point has a color linearly
#' mapped from the angle to a rainbow color scheme.
#'
#' @param n Number of points.
#' @return Data frame with x and y coordinates in the columns `x` and
#'  `y` respectively, and color in the `color` column.
#' @examples
#' df <- random_circle_data(n = 50)
#' @family distill functions
#' @references <https://distill.pub/2016/misread-tsne/>
#' @export
random_circle_data <- function(n) {
  n <- positive_integer_scalar(n, "n")
  theta <- stats::runif(n = n, max = 2 * pi)
  theta_to_circle_df(theta, angle_colors(theta))
}

#' Fuzzy 2D Circle
#'
#' Clusters arranged in a circle from "How to Use t-SNE Effectively".
#'
#' Creates a dataset where the points are located on the circumference of a
#' circle of unit radius via [circle_data()], where the
#' angle subtended by the point at the center of the circle has been uniformly
#' sampled.
#'
#' Each point is replicated 20 times with independent Gaussian noise added to
#' both coordinates. The standard deviation is 0.1, ten times that of the
#' original Distill example, so nearby clusters overlap more. Each cluster
#' takes its color from the angle of its center.
#'
#' @param n Number of points to define the circle. These are then jittered
#'  as described in 'Details', so the total number of observations in the
#'  data frame will be `20 * n`.
#' @return Data frame with x and y coordinates in the columns `x` and
#'  `y` respectively, and color in the `color` column.
#' @examples
#' df <- random_circle_cluster_data(n = 50)
#' @family distill functions
#' @references <https://distill.pub/2016/misread-tsne/>
#' @export
random_circle_cluster_data <- function(n) {
  n <- positive_integer_scalar(n, "n")
  df <- replicate_rows(circle_data(n), n = 20)
  df$x <- df$x + stats::rnorm(n = nrow(df), sd = 0.1)
  df$y <- df$y + stats::rnorm(n = nrow(df), sd = 0.1)
  df
}

#' Two Equal Size Clusters
#'
#' Two gaussians with equal size and bandwidth, from "How to Use t-SNE
#' Effectively".
#'
#' Creates a dataset consisting of two symmetric gaussian distributions with
#' equal number of points and standard deviation 1, separated by a distance
#' of 10 units. Points are colored depending on which cluster they belong to.
#'
#' @param n Number of points per gaussian.
#' @param dim Dimension of the gaussians. You may pass a vector of length 2 to
#' create clusters of different dimensionalities, with the smaller cluster
#' having zeros in the extra dimensions.
#' @param as Return a data frame (the default) or a list.
#' @return A data frame with coordinate columns `X1` through `Xdim` and a
#'   `color` column. With `as = "list"`, `data` is the coordinate matrix and
#'   `meta` is a data frame with one row per point. Its `cluster` factor
#'   identifies the Gaussian that generated each point, numbered from 1 in
#'   sampling order. Its `color` column gives the plotting colors.
#'
#' @examples
#' df <- two_clusters_data(n = 50, dim = 2)
#' # two clusters with 10 members each, first 10 sampled from a 3D gaussian,
#' # second 10 are sampled from a 4D gaussian
#' df <- two_clusters_data(n = 10, dim = c(3, 4))
#'
#' x <- two_clusters_data(n = 50, dim = 2, as = "list")
#' # Compare the mean of the first coordinate in each cluster
#' tapply(x$data[, 1], x$meta$cluster, mean)
#' @family distill functions
#' @references <https://distill.pub/2016/misread-tsne/>
#' @export
two_clusters_data <- function(n, dim = 50, as = c("data.frame", "list")) {
  as <- match.arg(as)
  n <- positive_integer_scalar(n, "n")
  dim <- positive_integer_vector(dim, "dim", lengths = c(1L, 2L))
  if (length(dim) == 1L) {
    dim <- rep.int(dim, 2L)
  }
  cluster1 <- gaussian_data(n = n, dim = dim[1], color = "#003399")

  cluster2 <- gaussian_data(n = n, dim = dim[2], color = "#FF9900")
  cluster2[, 1] <- cluster2[, 1] + 10

  cluster_result(merge_by_row(cluster1, cluster2), n, as)
}

cluster_result <- function(df, n, as) {
  if (as == "data.frame") {
    return(df)
  }
  list(
    data = as.matrix(df[names(df) != "color"]),
    meta = data.frame(cluster = gl(nrow(df) %/% n, n), color = df$color)
  )
}

#' Two Gaussian Clusters With Unequal Standard Deviations
#'
#' Two gaussians with equal size but unequal bandwidths, from "How to Use t-SNE
#' Effectively".
#'
#' Creates a dataset consisting of two symmetric gaussian distributions with
#' equal number of points, but different standard deviations: the standard
#' deviations of the second cluster will be `1/scale` of the other.
#' Clusters are separated by 20 units. Points are colored depending on which
#' cluster they belong to.
#'
#' @param n Number of points per gaussian.
#' @param dim Dimension of the gaussians.
#' @param scale Amount to reduce the standard deviation of the second cluster,
#' relative to the first.
#' @inherit two_clusters_data params return
#'
#' @examples
#' df <- two_different_clusters_data(n = 50, dim = 2, scale = 5)
#' @family distill functions
#' @references <https://distill.pub/2016/misread-tsne/>
#' @export
two_different_clusters_data <- function(
  n,
  dim = 50,
  scale = 10,
  as = c("data.frame", "list")
) {
  as <- match.arg(as)
  n <- positive_integer_scalar(n, "n")
  dim <- positive_integer_scalar(dim, "dim")
  scale <- positive_finite_scalar(scale, "scale")
  cluster1 <- gaussian_data(n = n, dim = dim, color = "#003399")

  cluster2 <- gaussian_data(n = n, dim = dim, sd = 1 / scale, color = "#FF9900")
  cluster2[, 1] <- cluster2[, 1] + 20

  cluster_result(rbind(cluster1, cluster2), n, as)
}


#' Three Gaussian Clusters With Equal Standard Deviations
#'
#' Three gaussian clusters with equal size and bandwidth from "How to Use t-SNE
#' Effectively".
#'
#' Creates a dataset consisting of three symmetric gaussian distributions with
#' equal number of points and standard deviation 1. The clusters are arranged
#' in a line, with the second cluster 10 units from the first, and the third
#' cluster 50 units from the first. Points are colored depending on which
#' cluster they belong to.
#'
#' @param n Number of points per gaussian.
#' @param dim Dimension of the gaussians.
#' @inherit two_clusters_data params return
#' @examples
#' df <- three_clusters_data(n = 50, dim = 2)
#' @family distill functions
#' @references <https://distill.pub/2016/misread-tsne/>
#' @export
three_clusters_data <- function(n, dim = 50, as = c("data.frame", "list")) {
  as <- match.arg(as)
  n <- positive_integer_scalar(n, "n")
  dim <- positive_integer_scalar(dim, "dim")
  cluster1 <- gaussian_data(n = n, dim = dim, color = "#003399")

  cluster2 <- gaussian_data(n = n, dim = dim, color = "#FF9900")
  cluster2[, 1] <- cluster2[, 1] + 10

  cluster3 <- gaussian_data(n = n, dim = dim, color = "#66AA33")
  cluster3[, 1] <- cluster3[, 1] + 50

  cluster_result(rbind(cluster1, cluster2, cluster3), n, as)
}

#' Subset Cluster Data
#'
#' One tiny gaussian cluster inside of a big cluster from "How to Use t-SNE
#' Effectively".
#'
#' Creates a dataset consisting of two gaussians with the same center, but
#' with the first cluster having a standard deviation of 1, and the second
#' having a standard deviation of `big_sdev` (default 50). Points are
#' colored depending on which cluster they belong to (small cluster is dark
#' powder blue, large is light orange).
#'
#' @param n Number of points per gaussian.
#' @param dim Dimension of the gaussians.
#' @param big_sdev Standard deviation of the bigger cluster, default 50. The
#' smaller cluster has a standard deviation of 1.
#' @inherit two_clusters_data params return
#' @examples
#' df <- subset_clusters_data(n = 50, dim = 2)
#'
#' # 10D example where the big cluster is only twice the standard deviation of
#' # the small cluster
#' df <- subset_clusters_data(n = 50, dim = 10, big_sdev = 2)
#' @family distill functions
#' @references <https://distill.pub/2016/misread-tsne/>
#' @export
subset_clusters_data <- function(
  n,
  dim = 2,
  big_sdev = 50,
  as = c("data.frame", "list")
) {
  as <- match.arg(as)
  n <- positive_integer_scalar(n, "n")
  dim <- positive_integer_scalar(dim, "dim")
  big_sdev <- positive_finite_scalar(big_sdev, "big_sdev")
  cluster1 <- gaussian_data(n = n, dim = dim, color = "#003399")
  cluster2 <- gaussian_data(n = n, dim = dim, sd = big_sdev, color = "#FF9900")
  cluster_result(rbind(cluster1, cluster2), n, as)
}

#' Simplex Data
#'
#' Data in a rough simplex from "How to Use t-SNE Effectively".
#'
#' Create a dataset of the specified number of points arranged in a rough
#' simplex, which also determines the dimensionality of the dataset. Each
#' point has a single non-zero coordinate in a different column to all the
#' other points.
#'
#' @param n Number of points (and hence dimensionality) of the simplex.
#' @param noise Degree by which to perturb the points from their original
#'  locations. A normal distribution with the specified standard deviation is
#'  applied to the non-zero coordinate.
#' @param color A single color or a vector of `n` colors.
#' @return Data frame with coordinates in the `X1`, `X2` ...
#'  `Xn` columns, and color in the `color` column.
#' @examples
#' df <- simplex_data(n = 50)
#' @family distill functions
#' @references <https://distill.pub/2016/misread-tsne/>
#' @export
simplex_data <- function(n, noise = 0.5, color = "#003399") {
  n <- positive_integer_scalar(n, "n")
  noise <- nonnegative_finite_scalar(noise, "noise")
  validate_point_colors(color, n)
  m <- diag(n)
  diag(m) <- 1 + noise * stats::rnorm(n)
  df <- coordinate_frame(m)
  df$color <- color
  df
}

#' Cube Data
#'
#' Random points sampled from a cube, from "How to Use t-SNE Effectively".
#'
#' Create a dataset of points randomly sampled from a unit cube
#' of the specified dimension.
#'
#' @param n Number of points to sample.
#' @param dim Dimension of the cube.
#' @param color A single color or a vector of `n` colors.
#' @return Data frame with coordinates in the `X1`, `X2` ...
#'  `Xdim` columns, and color in the `color` column.
#' @examples
#' df <- cube_data(n = 50, dim = 3)
#' @family distill functions
#' @references <https://distill.pub/2016/misread-tsne/>
#' @export
cube_data <- function(n, dim, color = "#003399") {
  n <- positive_integer_scalar(n, "n")
  dim <- positive_integer_scalar(dim, "dim")
  validate_point_colors(color, n)
  df <- coordinate_frame(matrix(stats::runif(n * dim), nrow = n))
  df$color <- color
  df
}

# Helper function for unlink_data and link_data
rotate <- function(df) {
  cs <- cos(.4)
  sn <- sin(.4)
  y <- df$y
  z <- df$z
  df$y <- cs * y + sn * z
  df$z <- -sn * y + cs * z
  df
}

#' Two Unlinked Rings
#'
#' Points sampled from two unlinked circles, from "How to Use t-SNE
#' Effectively".
#'
#' Creates a 3D dataset where points are uniformly sampled from two (2D)
#' circles of unit radius, separated by 3 units. The two circles are not
#' co-planar. Points are colored depending from which circle they are sampled
#' from.
#'
#' For the linked version, see [link_data()].
#'
#' @param n Number of points per ring, giving `2 * n` rows in all.
#' @return Data frame with coordinates in the `x`, `y`, `z`
#' columns, and color in the `color` column.
#' @examples
#' df <- unlink_data(n = 50)
#' @family distill functions
#' @references <https://distill.pub/2016/misread-tsne/>
#' @export
unlink_data <- function(n) {
  n <- positive_integer_scalar(n, "n")
  theta <- theta_unif(n)
  ring1 <- rotate(data.frame(
    x = cos(theta),
    y = sin(theta),
    z = 0,
    color = "#ff9900",
    stringsAsFactors = FALSE
  ))
  ring2 <- rotate(data.frame(
    x = 3 + cos(theta),
    y = 0,
    z = sin(theta),
    color = "#003399",
    stringsAsFactors = FALSE
  ))
  rbind(ring1, ring2)
}

#' Two Linked Rings
#'
#' Points sampled from two linked circles, from "How to Use t-SNE
#' Effectively".
#'
#' Creates a 3D dataset where points are uniformly sampled from two (2D)
#' circles of unit radius, separated by 1 unit, and hence are overlapping.
#' The two circles are not co-planar. Points are colored depending from which
#' circle they are sampled from.
#'
#' For the unlinked version, see [unlink_data()].
#'
#' @inheritParams unlink_data
#' @return Data frame with coordinates in the `x`, `y`, `z`
#' columns, and color in the `color` column.
#' @examples
#' df <- link_data(n = 50)
#' @family distill functions
#' @references <https://distill.pub/2016/misread-tsne/>
#' @export
link_data <- function(n) {
  n <- positive_integer_scalar(n, "n")
  theta <- theta_unif(n)
  ring1 <- rotate(data.frame(
    x = cos(theta),
    y = sin(theta),
    z = 0,
    color = "#ff9900",
    stringsAsFactors = FALSE
  ))
  ring2 <- rotate(data.frame(
    x = 1 + cos(theta),
    y = 0,
    z = sin(theta),
    color = "#003399",
    stringsAsFactors = FALSE
  ))
  rbind(ring1, ring2)
}

#' Trefoil Knot
#'
#' Points sampled from a trefoil knot shape, from "How to Use t-SNE
#' Effectively".
#'
#' Creates a 3D dataset where points are uniformly sampled from a trefoil knot.
#' Points are colored based on mapping the angle parameter values used to
#' generate the knot coordinates to a rainbow color scheme.
#'
#' @param n Number of points to sample.
#' @return Data frame with coordinates in the `x`, `y`, `z`
#' columns, and color in the `color` column.
#' @examples
#' df <- trefoil_data(n = 50)
#' @family distill functions
#' @references <https://distill.pub/2016/misread-tsne/>
#' @export
trefoil_data <- function(n) {
  n <- positive_integer_scalar(n, "n")
  theta <- theta_unif(n)
  data.frame(
    x = sin(theta) + 2 * sin(2 * theta),
    y = cos(theta) - 2 * cos(2 * theta),
    z = -sin(3 * theta),
    color = circle_colors(n),
    stringsAsFactors = FALSE
  )
}

#' Long Cluster Data
#'
#' Two long, linear clusters in 2D from "How to Use t-SNE Effectively".
#'
#' Creates a 2D dataset where points are sampled from two long, linear,
#' closely-separated clusters. Points are colored depending from which cluster
#' they are sampled from.
#'
#' @param n Number of points to sample per cluster.
#' @return Data frame with coordinates in the `x`, `y` columns, and
#' color in the `color` column.
#' @examples
#' df <- long_cluster_data(n = 50)
#' @family distill functions
#' @references <https://distill.pub/2016/misread-tsne/>
#' @export
long_cluster_data <- function(n) {
  n <- positive_integer_scalar(n, "n")
  s <- .03 * n
  indices <- seq_len(n) - 1L

  cluster1 <- data.frame(
    x = indices + s * stats::rnorm(n),
    y = indices + s * stats::rnorm(n),
    color = "#003399",
    stringsAsFactors = FALSE
  )

  cluster2 <- data.frame(
    x = indices + s * stats::rnorm(n) + n / 5,
    y = indices + s * stats::rnorm(n) - n / 5,
    color = "#ff9900",
    stringsAsFactors = FALSE
  )

  rbind(cluster1, cluster2)
}

#' Mutually Orthogonal Step Data
#'
#' Points related by mutually orthogonal steps, from "How to Use t-SNE
#' Effectively".
#'
#' Creates N points from an N-dimensional space, where each point is related
#' by a mutually orthogonal step. Coordinates from a triangular matrix, where
#' the coordinates in the triangle are one, and are zero everywhere else.
#' Points are linearly mapped from their row id to a rainbow color scheme.
#'
#' @param n Number of points to sample.
#' @return Data frame with coordinates in the `X1`, `X2` ...
#'  `Xn` columns, and color in the `color` column.
#' @examples
#' df <- ortho_curve(n = 50)
#' @family distill functions
#' @references <https://distill.pub/2016/misread-tsne/>
#' @export
ortho_curve <- function(n) {
  n <- positive_integer_scalar(n, "n")
  m <- matrix(0, nrow = n, ncol = n)
  m[lower.tri(m)] <- 1

  df <- coordinate_frame(m)
  df$color <- step_colors(n)
  df
}

#' Random Walk Data
#'
#' Simulation data from a random walk process, from "How to Use t-SNE
#' Effectively".
#'
#' Creates a dataset where the coordinate of each point is related to the
#' previous point by a gaussian perturbation. Points are linearly mapped from
#' their position in the walk to a rainbow color scheme.
#'
#' @param n Number of points to sample.
#' @param dim Number of dimensions of the dataset.
#' @return Data frame with coordinates in the `X1`, `X2` ...
#'  `Xdim` columns, and color in the `color` column.
#' @examples
#' df <- random_walk(n = 100, dim = 100)
#' @family distill functions
#' @references <https://distill.pub/2016/misread-tsne/>
#' @export
random_walk <- function(n, dim) {
  n <- positive_integer_scalar(n, "n")
  dim <- positive_integer_scalar(dim, "dim")

  current <- rep(0, dim)
  m <- matrix(NA_real_, nrow = n, ncol = dim)
  for (i in seq_len(n)) {
    current <- current + stats::rnorm(dim)
    m[i, ] <- current
  }

  df <- coordinate_frame(m)
  df$color <- step_colors(n)
  df
}

#' Random Jump Data
#'
#' Simulation data from a random jump process, from "How to Use t-SNE
#' Effectively".
#'
#' Creates a dataset similar to [random_walk()] but with
#' additional gaussian noise added at each step. Points are linearly mapped from
#' their position in the walk to a rainbow color scheme.
#'
#' @param n Number of points to sample.
#' @param dim Number of dimensions of the dataset.
#' @return Data frame with coordinates in the `X1`, `X2` ...
#'  `Xdim` columns, and color in the `color` column.
#' @examples
#' df <- random_jump(n = 100, dim = 100)
#' @family distill functions
#' @references <https://distill.pub/2016/misread-tsne/>
#' @export
random_jump <- function(n, dim) {
  n <- positive_integer_scalar(n, "n")
  dim <- positive_integer_scalar(dim, "dim")

  m <- matrix(NA_real_, nrow = n, ncol = dim)
  current <- rep(0, dim)
  for (i in seq_len(n)) {
    current <- current + stats::rnorm(dim)
    m[i, ] <- current + stats::rnorm(dim) * sqrt(dim)
  }

  df <- coordinate_frame(m)
  df$color <- step_colors(n)
  df
}
