# Simulation data sets.

#' Sphere data set.
#'
#' Simulation data randomly sampled from the surface of a 3D sphere.
#'
#' Creates a series of points sampled from a 3D spherical surface.
#'
#' Points are colored based on the angle theta in their spherical coordinate
#' presentation. You can think of it as dividing the sphere surface like the
#' segments of an orange.
#'
#' @param n The number of points to create.
#' @return Data frame with `x`, `y`, `z` columns containing the
#'  coordinates of the points and `color` the RGB color.
#' @references
#' A dataset like this was used in:
#' Lee, J. A., Peluffo-Ordo'nez, D. H., & Verleysen, M. (2015).
#' Multi-scale similarities in stochastic neighbour embedding: Reducing
#' dimensionality while preserving both local and global structure.
#' *Neurocomputing*, *169*, 246-261.
#' @examples
#' set.seed(42)
#' globe <- sphere(500)
#' with(globe, plot(x, y, col = color, pch = 16, asp = 1))
#' @export
sphere <- function(n = 1000) {
  n <- positive_integer_scalar(n, "n")
  # from http://stats.stackexchange.com/questions/7977/how-to-generate-uniformly-distributed-points-on-the-surface-of-the-3-d-unit-sphe
  z <- stats::runif(n, min = -1, max = 1)
  theta <- stats::runif(n, min = -pi, max = pi)
  x <- sin(theta) * sqrt(1 - z^2)
  y <- cos(theta) * sqrt(1 - z^2)

  data.frame(
    x,
    y,
    z,
    color = linear_color_map(theta + pi),
    stringsAsFactors = FALSE
  )
}

#' Ball Data Set
#'
#' Simulation data randomly sampled from the entire volume of a ball of the
#' specified dimension (by default, 3-dimensional).
#'
#' Creates a series of points sampled from an `ndim`-dimensional spherical
#' volume. Points are colored based on the square of their distance from the
#' origin.
#'
#' @param n Number of points to create.
#' @param rad Radius of the ball.
#' @param ndim Dimension of the ball.
#' @return Data frame with `ndim` coordinate columns and `color` containing
#'   RGB colors. For `ndim = 3`, coordinates are named `x`, `y`, `z`;
#'   otherwise they are named `X1`, `X2`, ..., `Xndim`.
#' @references
#' A dataset like this was used in:
#' Lee, J. A., Peluffo-Ordo'nez, D. H., & Verleysen, M. (2015).
#' Multi-scale similarities in stochastic neighbour embedding: Reducing
#' dimensionality while preserving both local and global structure.
#' *Neurocomputing*, *169*, 246-261.
#' @examples
#' set.seed(42)
#' disk <- ball(500, ndim = 2)
#' with(disk, plot(X1, X2, col = color, pch = 16, asp = 1))
#' @export
ball <- function(n = 1000, rad = 1, ndim = 3) {
  n <- positive_integer_scalar(n, "n")
  rad <- positive_finite_scalar(rad, "rad")
  ndim <- positive_integer_scalar(ndim, "ndim")
  # from http://math.stackexchange.com/questions/87230/picking-random-points-in-the-volume-of-sphere-with-uniform-probability
  # and https://stats.stackexchange.com/a/481716
  u <- stats::runif(n)

  if (ndim == 3) {
    # this to maintain backwards compatibility from when this function only
    # supported a 3D ball
    dnames <- list(NULL, c("x", "y", "z"))
  } else {
    dnames <- list(NULL, paste0("X", seq_len(ndim)))
  }
  z <- matrix(stats::rnorm(ndim * n), nrow = n, dimnames = dnames)
  df <- data.frame((z * rad * u^(1 / ndim)) / sqrt(rowSums(z^2)))
  dist2 <- rowSums(df^2)
  df$color <- linear_color_map(dist2)
  df
}

#' Toroidal Helix Data Set
#'
#' Simulation data in the shape of a 3D toroidal helix.
#'
#' Creates a series of points sampled from a 3D helix with the ends joined
#' to each other.
#'
#' Unlike [ball()] and [sphere()], this data set is not
#' randomly sampled.
#'
#' Points are colored based on their distances from the origin.
#'
#' @param n Number of points to create.
#' @param rmajor Major radius.
#' @param rminor Minor radius.
#' @param nwinds Positive integer number of winds the helix makes.
#' @return Data frame with `x`, `y`, `z` columns containing the
#'  coordinates of the points and `color` the RGB color.
#' @references
#' A dataset like this was used in:
#' Lee, J. A., Peluffo-Ordo'nez, D. H., & Verleysen, M. (2015).
#' Multi-scale similarities in stochastic neighbour embedding: Reducing
#' dimensionality while preserving both local and global structure.
#' *Neurocomputing*, *169*, 246-261.
#' @examples
#' coils <- helix(500)
#' with(coils, plot(x, y, col = color, pch = 16, asp = 1))
#' @export
helix <- function(n = 1000, rmajor = 2, rminor = 1, nwinds = 8) {
  n <- positive_integer_scalar(n, "n")
  rmajor <- positive_finite_scalar(rmajor, "rmajor")
  rminor <- positive_finite_scalar(rminor, "rminor")
  nwinds <- positive_integer_scalar(nwinds, "nwinds")
  # http://math.stackexchange.com/questions/324527/do-these-equations-create-a-helix-wrapped-into-a-torus
  u <- seq(-pi, pi, length.out = n + 1)[-(n + 1)]
  w <- rmajor + (rminor * cos(nwinds * u))
  x <- w * cos(u)
  y <- w * sin(u)
  z <- rminor * sin(nwinds * u)

  df <- data.frame(x, y, z)

  dist <- sqrt(rowSums(df^2))
  df$color <- linear_color_map(dist)

  df
}

#' Swiss Roll Data Set
#'
#' Simulation data randomly sampled from a 2D plane curled up into 3 dimensions.
#'
#' Creates a series of points randomly sampled from a swiss roll-shaped
#' manifold: a two-dimensional plane which has been rolled up into a spiral
#' shape. Or just look at a swiss roll.
#'
#' The formula for sampling the x, y, and z coordinates used in this dataset is
#' from that given in the Stochastic Proximity Embedding paper by Agrafiotis
#' and Xu (I don't know who originally came up with the data set, though):
#'
#' ```r
#' x <- phi * cos(phi)
#' y <- phi * sin(phi)
#' ```
#'
#' where `phi` is sampled between `3 * pi / 2` and `4.5 * pi`, and `z` is
#' sampled between 0 and 10. The ranges of `phi` and `z` can be modified, if
#' desired.
#'
#' Hue varies with the angle `phi`. Equal changes in angle cover more arc
#' length towards the outside of the spiral.
#'
#' @param n Number of points to create.
#' @param min_phi Minimum value of the range of `phi` to sample from.
#' @param max_phi Maximum value of the range of `phi` to sample from.
#' @param max_z Upper limit for `z`. The lower limit is zero.
#' @param as Return a `"data.frame"` (default) or a `"list"` with the
#'   underlying coordinates for evaluating an embedding.
#' @return By default, a data frame with `x`, `y`, `z` and `color` columns.
#'   With `as = "list"`, each component has one row per sample.
#'   * `data` is the observed three-column coordinate matrix.
#'   * `intrinsic` is the unrolled two-column matrix. Its coordinates are
#'     arc length along the spiral measured from angle zero and height `z`.
#'     Euclidean distances here give distances along the surface.
#'   * `meta` is a data frame of sampling parameters `phi` (radians) and `z`,
#'     plus `color`.
#'   * `noiseless` equals `data` because the roll has no added noise.
#' @references
#' I first saw the equations in
#'
#' Agrafiotis, D. K., & Xu, H. (2002).
#' A self-organizing principle for learning nonlinear manifolds.
#' *Proceedings of the National Academy of Sciences*, *99*(25), 15869-15872.
#'
#' But the dataset turns up everywhere, most notably:
#'
#' Roweis, S. T., & Saul, L. K. (2000).
#' Nonlinear dimensionality reduction by locally linear embedding.
#' *Science*, *290*(5500), 2323-2326.
#'
#' If the idea of flattening a Swiss Roll didn't originate in that publication,
#' it was certainly popularized for its use in nonlinear dimensionality
#' reduction. Use [download_isomap_swiss_roll()] to get an archived copy
#' of the Isomap dataset.
#'
#' I'm not sure exactly what parameters were used to generate it, but you
#' can get something similar by calling:
#' `swiss_roll(n = 20000, min_phi = 1.5 * pi, max_phi = 4.5 * pi, max_z = 50)`
#'
#' @examples
#' set.seed(42)
#' roll <- swiss_roll(500)
#' with(roll, plot(x, y, col = color, pch = 16, asp = 1))
#' @export
swiss_roll <- function(
  n = 1000,
  min_phi = 1.5 * pi,
  max_phi = 4.5 * pi,
  max_z = 10,
  as = c("data.frame", "list")
) {
  as <- match.arg(as)
  n <- positive_integer_scalar(n, "n")
  min_phi <- positive_finite_scalar(min_phi, "min_phi")
  max_phi <- positive_finite_scalar(max_phi, "max_phi")
  max_z <- nonnegative_finite_scalar(max_z, "max_z")
  if (max_phi <= min_phi) {
    stop("max_phi must be greater than min_phi", call. = FALSE)
  }
  phi <- stats::runif(n, min = min_phi, max = max_phi)
  x <- phi * cos(phi)
  y <- phi * sin(phi)
  z <- stats::runif(n, max = max_z)

  color <- linear_color_map(phi)
  if (as == "data.frame") {
    return(data.frame(x, y, z, color, stringsAsFactors = FALSE))
  }
  data <- cbind(x, y, z)
  arc_length <- (phi * sqrt(1 + phi^2) + asinh(phi)) / 2
  list(
    data = data,
    intrinsic = cbind(arc_length, z),
    meta = data.frame(phi, z, color, stringsAsFactors = FALSE),
    noiseless = data
  )
}


#' S-curve data set.
#'
#' Simulation data randomly sampled from an S-shaped curve. Translated from the
#' [scikit-learn](https://scikit-learn.org/stable/index.html) Python
#' function `sklearn.datasets.make_s_curve`.
#'
#' Creates a series of points sampled from an S-shaped curve in 3D, with
#' optional normally-distributed noise. The S shape is oriented such that you
#' should be able to see it if you plot `x` against `z`.
#'
#' Points are colored based on their distance along the curve.
#'
#' @param n_samples The number of points to create.
#' @param noise Add random noise normally-distributed with mean 0 and standard
#'   deviation `noise`.
#' @inheritParams swiss_roll
#' @return By default, a data frame with `x`, `y`, `z` and `color` columns.
#'   With `as = "list"`, each component has one row per sample.
#'   * `data` is the observed three-column coordinate matrix.
#'   * `intrinsic` is the unrolled two-column matrix of signed arc length
#'     `t` from the middle of the S and height `y`, both before adding noise.
#'   * `meta` is a data frame with the sampling parameters `t` and `y`,
#'     plus `color`.
#'   * `noiseless` is the three-column coordinate matrix before adding noise.
#' @references
#' Buitinck, L., Louppe, G., Blondel, M., Pedregosa, F., Mueller, A.,
#' Grisel, O., ... & Varoquaux, G. (2013).
#' API design for machine learning software: experiences from the scikit-learn
#' project.
#' *arXiv preprint* *arXiv:1309.0238*.
#' @examples
#' set.seed(42)
#' curve <- s_curve(500, noise = 0.05)
#' with(curve, plot(x, z, col = color, pch = 16, asp = 1))
#' @export
s_curve <- function(
  n_samples = 100,
  noise = 0.0,
  as = c("data.frame", "list")
) {
  as <- match.arg(as)
  n_samples <- positive_integer_scalar(n_samples, "n_samples")
  noise <- nonnegative_finite_scalar(noise, "noise")
  tt <- 3 * pi * stats::runif(n = n_samples, min = -0.5, max = 0.5)
  x <- sin(tt)
  y <- 2.0 * stats::runif(n = n_samples)
  z <- sign(tt) * (cos(tt) - 1)
  strip_result(x, y, z, tt, noise, as)
}

strip_result <- function(x, y, z, tt, noise, as) {
  noiseless <- cbind(x, y, z)
  data <- noiseless + noise * stats::rnorm(nrow(noiseless) * 3)
  color <- linear_color_map(tt)
  if (as == "data.frame") {
    return(data.frame(data, color, stringsAsFactors = FALSE))
  }
  list(
    data = data,
    intrinsic = cbind(t = tt, y),
    meta = data.frame(t = tt, y, color, stringsAsFactors = FALSE),
    noiseless = noiseless
  )
}

#' S-curve with a hole data set.
#'
#' Simulation data randomly sampled from an S-shaped curve with a hole.
#'
#' Creates a series of points sampled from an S-shaped curve in 3D, with
#' optional normally-distributed noise. The S shape is oriented such that you
#' should be able to see it if you plot `x` against `z`. Points whose observed
#' squared distance from `(0, 1, 0)` is at most 0.3 are removed after adding
#' noise. The same rows are removed from every output component.
#'
#' The intrinsic coordinates unwrap the original surface. Straight lines
#' across the hole underestimate geodesic distances when paths must go
#' around the missing region.
#'
#' Points are colored based on their distance along the curve.
#'
#' This data set is based on [s_curve()] and is used to assess the
#' behavior of the PaCMAP method of Wang and co-workers (2021).
#'
#' @param n_samples The number of points to create making up the S-shaped curve.
#'   The result may have fewer rows after removing points for the hole.
#' @param noise Add random noise normally-distributed with mean 0 and standard
#'   deviation `noise`.
#' @inheritParams s_curve
#' @return The data frame or list described in [s_curve()], restricted
#'   to the retained points. Colors use the full sample's scale.
#' @references
#' Wang, Y., Huang, H., Rudin, C., & Shaposhnik, Y. (2021).
#' Understanding how dimension reduction tools work: an empirical approach to
#' deciphering t-SNE, UMAP, TriMAP, and PaCMAP for data visualization.
#' *J Mach. Learn. Res*, *22*, 1-73.
#' @seealso the [PaCMAP homepage](https://github.com/YingfanWang/PaCMAP).
#' @examples
#' # Unroll the surface to see the hole.
#' set.seed(42)
#' sheet <- s_curve_hole(1000, as = "list")
#' plot(sheet$intrinsic, col = sheet$meta$color, pch = 16, asp = 1)
#' @export
s_curve_hole <- function(
  n_samples = 100,
  noise = 0.0,
  as = c("data.frame", "list")
) {
  as <- match.arg(as)
  scurve <- s_curve(n_samples, noise, as = as)
  xyz <- if (as == "list") scurve$data else scurve[, 1:3]
  keep <- rowSums(sweep(xyz, 2, c(0, 1, 0), `-`)^2) > 0.3
  retain <- function(x) {
    x <- x[keep, , drop = FALSE]
    rownames(x) <- NULL
    x
  }
  if (as == "list") lapply(scurve, retain) else retain(scurve)
}

#' Hairpin data set.
#'
#' Fold a rectangular strip back on itself. Plot `x` against `z` to see
#' the two parallel faces and the turn that joins them. Color follows the
#' distance along the strip.
#'
#' Points are sampled uniformly on a flat strip of length 1.3 and width 0.32.
#' By default the turn is a semicircle. Increasing `separation` inserts a
#' straight section of length `separation - 2 * radius` between two quarter
#' circles. The turn uses `pi * radius` units of strip plus the length of
#' the straight section. The two flat faces share the rest equally.
#'
#' To bend the same strip in different ways, reset the seed before each
#' call and change only `radius` and `separation`. Each point keeps its
#' position on the unrolled strip, its color and its noise.
#'
#' @inheritParams swiss_roll
#' @param radius Positive radius of each quarter circle.
#' @param separation Distance between the flat faces. Must be at least
#'   twice `radius`. The turn must leave room for both faces.
#' @param noise Standard deviation of independent Gaussian noise added to
#'   each coordinate after bending. Set to zero for a clean strip.
#' @return By default, a data frame with `x`, `y`, `z` and `color` columns.
#'   With `as = "list"`, each component has one row per sample.
#'   * `data` is the observed three-column coordinate matrix.
#'   * `intrinsic` is the unrolled two-column matrix of signed distance
#'     `t` along the strip from its midpoint and height `y` across it.
#'   * `meta` is a data frame with `t`, `y` and `color`.
#'   * `noiseless` is the three-column coordinate matrix before adding noise.
#' @examples
#' # Keep the default gap but make the corners sharper.
#' set.seed(42)
#' sharp <- hairpin(
#'   radius = 0.014,
#'   separation = 0.180
#' )
#' with(sharp, plot(x, z, col = color, pch = 16, asp = 1))
#' @export
hairpin <- function(
  n = 4000,
  radius = 0.09,
  separation = 2 * radius,
  noise = 0.003,
  as = c("data.frame", "list")
) {
  as <- match.arg(as)
  n <- positive_integer_scalar(n, "n")
  radius <- positive_finite_scalar(radius, "radius")
  separation <- positive_finite_scalar(separation, "separation")
  noise <- nonnegative_finite_scalar(noise, "noise")

  half_length <- 1.3 / 2
  half_straight <- separation / 2 - radius
  half_turn <- half_straight + pi * radius / 2
  if (half_straight < 0) {
    stop("separation must be at least twice the radius", call. = FALSE)
  }
  if (half_turn >= half_length) {
    stop("The turn must leave room for both flat faces", call. = FALSE)
  }

  tt <- half_length * stats::runif(n, min = -1, max = 1)
  y <- stats::runif(n, max = 0.32)

  # From the midpoint, travel along the straight section, around a
  # quarter circle, then along a flat face in the negative x direction.
  straight <- pmax(-half_straight, pmin(half_straight, tt))
  angle <- pmax(-pi / 2, pmin(pi / 2, (tt - straight) / radius))
  x <- radius * cos(angle) - pmax(0, abs(tt) - half_turn)
  z <- straight + radius * sin(angle)
  strip_result(x, y, z, tt, noise, as)
}

#' 2D Curve Dataset.
#'
#' Simulation data of a 2D polynomial curve.
#'
#' This data set is used to assess the behavior of the PaCMAP method of Wang and
#' co-workers (2021) and some related dimensionality reduction methods,
#' specifically the effect of initialization on what should be an "easy" dataset
#' to embed.
#'
#' Hue varies with the `x` coordinate, even where the curve is steep.
#'
#' @return Data frame with 1450 rows, and 3 columns: `x`, `y` columns
#'   contain the coordinates of the points and `color` the RGB color.
#' @references
#' Wang, Y., Huang, H., Rudin, C., & Shaposhnik, Y. (2021).
#' Understanding how dimension reduction tools work: an empirical approach to
#' deciphering t-SNE, UMAP, TriMAP, and PaCMAP for data visualization.
#' *J Mach. Learn. Res*, *22*, 1-73.
#' @seealso the [PaCMAP homepage](https://github.com/YingfanWang/PaCMAP).
#' @examples
#' set.seed(42)
#' curve <- curve2d()
#' with(curve, plot(x, y, col = color, pch = 16, asp = 1))
#' @export
curve2d <- function() {
  x <- seq(from = -5.5, to = 9, by = 0.01)
  # don't include value at 9 to be consistent with numpy arange
  x <- x[-length(x)]
  y <- 0.01 * (x + 5) * (x + 2) * (x - 2) * (x - 6) * (x - 8)
  y <- y + stats::rnorm(n = length(x)) * 0.01
  data.frame(x, y, color = linear_color_map(x), stringsAsFactors = FALSE)
}

# A matrix of `n` points randomly sampled from a `d`-sphere of radius `r`.
# The matrix has `d + 1` columns because a `d`-sphere is embedded in a `d+1`
# Euclidean space.
# Based on the `dsphere` Python function from
# <https://github.com/BorgwardtLab/topological-autoencoders>
dsphere <- function(n = 100, d = 2, r = 1) {
  n <- positive_integer_scalar(n, "n")
  d <- positive_integer_scalar(d, "d")
  r <- positive_finite_scalar(r, "r")
  nc <- d + 1
  m <- matrix(stats::rnorm(n = n * nc), nrow = n, ncol = nc)
  r * m / sqrt(rowSums(m * m))
}

#' High Dimensional Spheres Dataset
#'
#' Samples points on small d-spheres of radius `r` and on a larger d-sphere
#' of radius `5 * r` centered at the origin. Each coordinate of a small
#' sphere's center is drawn independently from a normal distribution with
#' mean zero and standard deviation `10 / sqrt(d)`. These shifts are
#' unbounded, so some or all small spheres may extend outside the large
#' sphere, especially for small `r`.
#'
#' This dataset was used by Moor and co-workers in their "Topological
#' Autoencoders" paper and this function is based on the Python code in the
#' GitHub repo for the paper.
#'
#' @param n_samples Number of points to sample from each of the `n_spheres`
#'   d-spheres. The larger d-sphere has `10 * n_samples` points.
#' @param d The dimensionality of each sphere. The returned dataframe will have
#'   the `d + 1` dimensions of the Euclidean space in which the sphere is
#'   embedded.
#' @param n_spheres Number of spheres to return. There will be
#'   `n_spheres - 1` small spheres and 1 larger sphere.
#' @param r The radius of each of the smaller spheres. The larger sphere has
#'   radius `5 * r`.
#' @return Data frame with `d + 1` numerical columns containing the
#'   coordinates of the d-spheres and a `labels` factor column giving the
#'   identity of each d-sphere: levels `0 .. n_spheres - 2` are the smaller
#'   d-spheres. Level `n_spheres - 1` is the label for the big d-sphere.
#' @references
#' Moor, M., Horn, M., Rieck, B., & Borgwardt, K. (2020).
#' Topological Autoencoders.
#' In *Proceedings of the 37th International Conference on Machine Learning (ICML)*
#' (pp. 7045–7054). PMLR.
#'
#' <https://proceedings.mlr.press/v119/moor20a.html>
#'
#' <https://github.com/BorgwardtLab/topological-autoencoders>
#'
#' @examples
#' # For d = 1 the spheres are circles in the plane.
#' set.seed(42)
#' circles <- taspheres(n_samples = 50, d = 1, n_spheres = 4)
#' plot(circles[, 1:2], col = circles$labels, pch = 16, asp = 1)
#' @export
taspheres <- function(n_samples = 500, d = 100, n_spheres = 11, r = 5) {
  n_samples <- positive_integer_scalar(n_samples, "n_samples")
  d <- positive_integer_scalar(d, "d")
  n_spheres <- positive_integer_scalar(n_spheres, "n_spheres")
  if (n_spheres < 2L) {
    stop(
      "n_spheres must be an integer greater than or equal to 2",
      call. = FALSE
    )
  }
  r <- positive_finite_scalar(r, "r")

  norm_scale <- 10 / sqrt(d)
  d1 <- d + 1

  # Create n_spheres - 1 smaller spheres each translated by a small amount
  # (that's what the sweep part is doing)
  small_spheres <-
    replicate(
      n_spheres - 1,
      sweep(
        dsphere(n = n_samples, d = d, r = r),
        2,
        stats::rnorm(n = d1, sd = norm_scale),
        `+`
      ),
      simplify = FALSE
    )

  # The larger sphere
  n_big_samples <- 10 * n_samples
  big_sphere <- dsphere(n = n_big_samples, d = d, r = r * 5)

  x <- rbind(do.call(rbind, small_spheres), big_sphere)
  labels <- factor(c(
    rep(0:(n_spheres - 2), each = n_samples),
    rep.int(n_spheres - 1, n_big_samples)
  ))
  data.frame(x, labels)
}
