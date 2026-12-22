#' Canonical image-dataset results
#'
#' Image downloaders accept `as = "list"` to return one shared, shallow
#' structure. It has `data`, a matrix with one observation per row (an image
#' item or multi-camera observation); `meta`, a data frame with matching rows;
#' `image_dim`, named image dimensions; `channel_order`; and `source`, a list
#' containing the dataset name and acquisition URL.
#'
#' The list has class `snedata_image`. Printing it shows the dataset name,
#' matrix dimensions (observations by features), image dimensions, channel
#' order, split counts when available, and metadata columns. For a result
#' `x`, use `x$data` to access the pixels and `x$meta` for the matching metadata.
#' Ordinary list indexing applies, so `x[1]` selects the first component.
#' Use [subset_images()] to select observations and their metadata together.
#'
#' Metadata names are lower case: `label`, `description`, `split`, `id`,
#' `object`, and `pose` are used when applicable. Dataset-specific source fields
#' remain in `meta`. `split` records train/test identity explicitly. The legacy
#' data-frame result remains available with `as = "data.frame"` and retains its
#' historical column names.
#'
#' @name image-results
#' @aliases snedata_image print.snedata_image
#' @keywords datasets
NULL

#' Select observations from an image dataset
#'
#' Select the same rows of the pixel matrix and its metadata. Each row
#' contains a complete observation, including both cameras for Small NORB.
#'
#' @param x A [canonical image result][image-results] of class `snedata_image`
#'   returned by an image downloader with `as = "list"`.
#' @param rows A vector of distinct positive integer row positions in `x`,
#'   or a logical vector with one `TRUE` or `FALSE` per observation. Missing
#'   values are not allowed. Use `integer(0)` to select no observations.
#' @return A `snedata_image` with the selected rows in the requested order.
#'   The original IDs, split assignments, image dimensions, channel order
#'   and source are preserved. A single row still has a matrix in `data`.
#' @examples
#' \dontrun{
#' mnist <- download_mnist(as = "list", split = "testing")
#' digits <- subset_images(mnist, mnist$meta$label %in% c("3", "8"))
#' pair <- subset_images(digits, c(2, 1))
#' pair$meta
#' show_mnist_digit(pair, 1)
#' }
#' @export
subset_images <- function(x, rows) {
  if (!inherits(x, "snedata_image")) {
    stop("`x` must be a snedata_image object", call. = FALSE)
  }
  n <- nrow(x$data)
  if (is.vector(rows, "logical")) {
    if (length(rows) != n || anyNA(rows)) {
      stop("`rows` must have one TRUE or FALSE per observation", call. = FALSE)
    }
  } else {
    if (
      !is.vector(rows, "numeric") ||
        (length(rows) > 0L && !is_positive_integer_vector(rows))
    ) {
      stop(
        "`rows` must be a vector of positive integers or logicals",
        call. = FALSE
      )
    }
    if (any(rows > n)) {
      stop("Row position out of range for ", n, " observations", call. = FALSE)
    }
    if (anyDuplicated(rows)) {
      stop("`rows` must not contain duplicate positions", call. = FALSE)
    }
  }

  x$data <- x$data[rows, , drop = FALSE]
  x$meta <- x$meta[rows, , drop = FALSE]
  x
}

# Canonical image-dataset result helpers.

image_result_as <- function(as) {
  match.arg(as, c("data.frame", "list"))
}

new_image_result <- function(data, meta, image_dim, channel_order, source) {
  if (!is.matrix(data) || !is.numeric(data)) {
    stop("`data` must be a numeric matrix", call. = FALSE)
  }
  if (!is.data.frame(meta) || nrow(meta) != nrow(data)) {
    stop(
      "`meta` must be a data frame with one row per observation",
      call. = FALSE
    )
  }
  if (length(image_dim) < 2L || !is_positive_integer_vector(image_dim)) {
    stop(
      "`image_dim` must contain positive integer image dimensions",
      call. = FALSE
    )
  }
  image_dim_names <- names(image_dim)
  if (
    is.null(image_dim_names) ||
      anyNA(image_dim_names) ||
      any(!nzchar(image_dim_names)) ||
      anyDuplicated(image_dim_names)
  ) {
    stop(
      "`image_dim` must have unique, nonempty dimension names",
      call. = FALSE
    )
  }
  image_dim <- structure(as.integer(image_dim), names = image_dim_names)
  n_pixels <- prod(image_dim)
  if (n_pixels > .Machine$integer.max) {
    stop(
      "`image_dim` describes more than ",
      .Machine$integer.max,
      " matrix columns",
      call. = FALSE
    )
  }
  if (n_pixels != ncol(data)) {
    stop(
      "`image_dim` describes ",
      n_pixels,
      " pixels but `data` has ",
      ncol(data),
      " columns",
      call. = FALSE
    )
  }
  if (
    !is.character(channel_order) ||
      length(channel_order) < 1L ||
      anyNA(channel_order) ||
      any(!nzchar(channel_order)) ||
      anyDuplicated(channel_order)
  ) {
    stop(
      "`channel_order` must contain unique, nonempty channel names",
      call. = FALSE
    )
  }
  channel_dimension <- intersect(c("channels", "cameras"), image_dim_names)
  if (length(channel_dimension) > 1L) {
    stop(
      "`image_dim` cannot declare both `channels` and `cameras`",
      call. = FALSE
    )
  }
  expected_channels <- if (length(channel_dimension) == 1L) {
    image_dim[[channel_dimension]]
  } else {
    1L
  }
  if (length(channel_order) != expected_channels) {
    stop(
      "`channel_order` has ",
      length(channel_order),
      " names but `image_dim` declares ",
      expected_channels,
      " channels or cameras",
      call. = FALSE
    )
  }
  validate_image_source(source)

  structure(
    list(
      data = data,
      meta = meta,
      image_dim = image_dim,
      channel_order = channel_order,
      source = source
    ),
    class = "snedata_image"
  )
}

#' @export
print.snedata_image <- function(x, ...) {
  counts <- function(n) {
    format(n, big.mark = ",", decimal.mark = ".", trim = TRUE)
  }
  field <- function(name, value) {
    prefix <- sprintf("  %-10s ", name)
    lines <- strwrap(value, width = getOption("width") - nchar(prefix))
    indent <- paste0("\n", strrep(" ", nchar(prefix)))
    writeLines(paste0(prefix, paste(lines, collapse = indent)))
  }
  writeLines(x$source$dataset)
  field("data", paste(counts(dim(x$data)), collapse = " x "))
  size <- paste(x$image_dim, collapse = " x ")
  channels <- paste(x$channel_order, collapse = ", ")
  field("image_dim", sprintf("%s (%s)", size, channels))
  if (nrow(x$data) > 0L && !is.null(x$meta$split)) {
    totals <- table(x$meta$split)
    totals <- totals[totals > 0L]
    sizes <- paste(counts(as.integer(totals)), names(totals), collapse = ", ")
    field("split", sizes)
  }
  field("meta", paste(names(x$meta), collapse = ", "))
  invisible(x)
}

validate_image_source <- function(source) {
  if (!is.list(source)) {
    stop(
      "`source` must be a list containing `dataset` and `url`",
      call. = FALSE
    )
  }
  for (field in c("dataset", "url")) {
    value <- source[[field]]
    if (
      !is.character(value) ||
        length(value) != 1L ||
        is.na(value) ||
        !nzchar(value)
    ) {
      stop(
        "`source$",
        field,
        "` must be a nonempty character scalar",
        call. = FALSE
      )
    }
  }
  invisible(source)
}

stop_dataset_field <- function(dataset, split, field, allowed, observed) {
  if (length(observed) == 0L) {
    observed <- "<none>"
  }
  stop(
    dataset,
    " ",
    split,
    " field '",
    field,
    "' is invalid: allowed ",
    paste(allowed, collapse = ", "),
    "; observed ",
    paste(observed, collapse = ", "),
    call. = FALSE
  )
}

validate_dataset_values <- function(values, allowed, dataset, split, field) {
  values_character <- as.character(values)
  allowed_character <- as.character(allowed)
  invalid <- is.na(values_character) |
    !(values_character %in% allowed_character)
  if (any(invalid)) {
    observed <- unique(values_character[invalid])
    observed[is.na(observed)] <- "<NA>"
    stop_dataset_field(
      dataset,
      split,
      field,
      allowed = allowed_character,
      observed = observed
    )
  }
  invisible(values)
}

validate_image_result_compatibility <- function(train, test) {
  if (ncol(train$data) != ncol(test$data)) {
    stop("Training and testing image column counts must match", call. = FALSE)
  }
  if (!identical(train$image_dim, test$image_dim)) {
    stop("Training and testing `image_dim` values must match", call. = FALSE)
  }
  if (!identical(train$channel_order, test$channel_order)) {
    stop(
      "Training and testing `channel_order` values must match",
      call. = FALSE
    )
  }
  if (!identical(train$source$dataset, test$source$dataset)) {
    stop("Training and testing source datasets must match", call. = FALSE)
  }
  invisible(NULL)
}

validate_image_index <- function(n, size, name = "n") {
  if (
    !is.numeric(n) ||
      length(n) != 1 ||
      !is.finite(n) ||
      n < 1 ||
      n > size ||
      n != floor(n)
  ) {
    stop(name, " must be an integer between 1 and ", size, call. = FALSE)
  }
}

image_result_data <- function(x) {
  if (is.list(x) && !is.null(x$data) && !is.null(x$meta)) {
    return(x$data)
  }
  if (is.data.frame(x) || is.matrix(x)) {
    return(x)
  }
  stop(
    "`x` must be a canonical image result, data frame, or matrix",
    call. = FALSE
  )
}

image_result_meta <- function(x) {
  if (is.list(x) && !is.null(x$data) && !is.null(x$meta)) {
    return(x$meta)
  }
  NULL
}

draw_raster <- function(img, interpolate) {
  x <- c(100, 250)
  y <- c(300, 450)
  graphics::plot(
    x,
    y,
    type = "n",
    xlab = "",
    ylab = "",
    axes = FALSE
  )
  graphics::rasterImage(img, x[1], y[1], x[2], y[2], interpolate = interpolate)
}
