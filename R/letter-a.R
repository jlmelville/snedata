#' Rotating and resizing the letter A
#'
#' Can you recover the angle and size of a capital A from its pixels?
#' `letter_a()` draws the same three strokes at 37 angles and 24 sizes.
#' It uses no fonts, downloads or random numbers.
#'
#' Each image is 120 by 120 pixels. The letter rotates about the center of
#' the canvas from -36 to 36 degrees in steps of 2. Positive angles turn
#' the letter counterclockwise. At each angle, the shape and stroke width
#' scale together from 0.425 to 1 in steps of 0.025.
#'
#' This reconstruction uses the image count and resolution from Figure 4
#' of Budninskiy et al. (2018). The glyph, grid and rectangular hole are
#' choices made here. Equal changes in angle or scale need not give equal
#' distances between images.
#'
#' With `hole = TRUE`, the remaining images have the same pixels and IDs
#' as in the full set. To make a different hole, use [subset_images()]
#' on the full set.
#'
#' @param hole If `TRUE`, omit the 117 poses with angles from -12 to 12
#'   degrees and scales from 0.6 to 0.8, including both endpoints of
#'   each range. The default (`FALSE`) keeps the full grid.
#' @return A [canonical image result][image-results] with 888 observations
#'   by default or 771 with `hole = TRUE`.
#'   * `data` has 14,400 integer pixel values per row, from black (0)
#'     to white (255).
#'     Pixels run down each column from the top left, then across to the
#'     right. Use `matrix(a$data[i, ], nrow = 120)` to see the pixel grid.
#'   * `meta` contains the original row `id`, `angle` in degrees and relative
#'     `scale`. Angle varies fastest.
#'   * `image_dim` gives the height and width. `channel_order` is `"gray"`.
#'   * `source` records the dataset name, the paper URL and the pixel order.
#' @references
#' Budninskiy, M., Yin, G., Feng, L., Tong, Y., & Desbrun, M. (2018).
#' [Parallel Transport Unfolding: A Connection-based Manifold Learning Approach](https://arxiv.org/abs/1806.09039).
#' Figure 4 and Section 4.3.
#' @examples
#' a <- letter_a()
#' partial <- letter_a(hole = TRUE)
#'
#' # Match a pose by its original ID.
#' id <- partial$meta$id[272]
#' identical(
#'   partial$data[272, ],
#'   a$data[id, ]
#' )
#'
#' # Display the last pose.
#' pixels <- matrix(a$data[888, ], 120)
#' plot(as.raster(pixels, max = 255))
#' @export
letter_a <- function(hole = FALSE) {
  if (!is.vector(hole, "logical") || length(hole) != 1L || is.na(hole)) {
    stop("hole must be TRUE or FALSE", call. = FALSE)
  }
  poses <- expand.grid(
    angle = seq(-36, 36, by = 2),
    scale = (17:40) / 40,
    KEEP.OUT.ATTRS = FALSE
  )
  meta <- data.frame(id = seq_len(nrow(poses)), poses)
  if (hole) {
    inside <- abs(meta$angle) <= 12 & meta$scale >= 0.6 & meta$scale <= 0.8
    meta <- meta[!inside, ]
  }

  side <- 120L
  pixel <- seq_len(side) - (side + 1) / 2
  x <- rep(pixel, each = side)
  y <- rep(-pixel, times = side)
  data <- matrix(0L, nrow = nrow(meta), ncol = side^2)
  for (i in seq_len(nrow(meta))) {
    data[i, ] <- draw_letter_a(x, y, meta$angle[i], meta$scale[i])
  }
  new_image_result(
    data = data,
    meta = meta,
    image_dim = c(height = side, width = side),
    channel_order = "gray",
    source = list(
      dataset = "Letter A (generated)",
      url = "https://arxiv.org/abs/1806.09039",
      pixel_order = "column-major"
    )
  )
}

draw_letter_a <- function(x, y, angle, scale) {
  # Undo the pose at each pixel center. Reflect the left leg onto the right.
  theta <- angle * pi / 180
  u <- abs(x * cos(theta) + y * sin(theta)) / scale
  v <- (y * cos(theta) - x * sin(theta)) / scale

  # Squared distances to the leg from (0, 36) to (30, -36) and the
  # half-crossbar from (0, -12) to (20, -12).
  t <- (30 * u + 72 * (36 - v)) / (30^2 + 72^2)
  t <- pmin(1, pmax(0, t))
  leg <- (u - 30 * t)^2 + (v - 36 + 72 * t)^2
  bar <- pmax(0, u - 20)^2 + (v + 12)^2

  # Five-unit stroke radius with a one-pixel transition at the edge.
  edge <- (sqrt(pmin(leg, bar)) - 5) * scale
  as.integer(round(255 * pmin(1, pmax(0, edge + 0.5))))
}
