test_that("face viewers use a linear grayscale and preserve pixel geometry", {
  seen <- NULL
  local_mocked_bindings(
    image = function(x, y, z, col, ...) {
      seen <<- list(x = x, y = y, pixels = z, col = col, args = list(...))
    },
    .package = "graphics"
  )
  check_display <- function(width, height) {
    expect_equal(seen$x, seq_len(width))
    expect_equal(seen$y, seq_len(height))
    expect_equal(seen$args$asp, 1)
    expect_false(seen$args$axes)
    expect_equal(
      unname(grDevices::col2rgb(seen$col)),
      rbind(0:255, 0:255, 0:255)
    )
  }

  frey <- numeric(560)
  frey[c(1, 2, 21, 560)] <- c(11, 22, 33, 44)
  frey <- as.data.frame(matrix(frey, nrow = 1))
  show_frey_face(frey, 1)
  check_display(20, 28)
  expect_equal(
    seen$pixels[cbind(c(20, 19, 20, 1), c(28, 28, 27, 1))],
    c(11, 22, 33, 44)
  )

  olivetti <- numeric(4096)
  olivetti[c(1, 2, 65, 4096)] <- c(11, 22, 33, 44)
  olivetti <- as.data.frame(matrix(olivetti, nrow = 1), row.names = "1_1")
  show_olivetti_face(olivetti, 1, 1)
  check_display(64, 64)
  expect_equal(
    seen$pixels[cbind(c(64, 64, 63, 1), c(64, 63, 64, 1))],
    c(11, 22, 33, 44)
  )

  custom <- c("white", "black")
  show_frey_face(frey, 1, col = custom)
  expect_identical(seen$col, custom)
  show_olivetti_face(olivetti, 1, 1, col = custom)
  expect_identical(seen$col, custom)
})

test_that("Isomap passes plotting controls and preserves pixel orientation", {
  observed <- NULL
  local_mocked_bindings(
    image = function(x, ...) observed <<- list(x = x, args = list(...)),
    .package = "graphics"
  )
  pixels <- numeric(4096L)
  pixels[c(1L, 2L, 65L, 4096L)] <- c(11, 22, 33, 44)
  df <- as.data.frame(matrix(pixels, nrow = 1L))
  show_isomap_face(df, 1L, axes = TRUE, xlab = "horizontal", ylab = "vertical")
  expect_identical(observed$args$axes, TRUE)
  expect_identical(observed$args$xlab, "horizontal")
  expect_identical(observed$args$ylab, "vertical")
  expected <- matrix(0, 64L, 64L)
  expected[1L, 64L] <- 11
  expected[1L, 63L] <- 22
  expected[2L, 64L] <- 33
  expected[64L, 1L] <- 44
  expect_identical(observed$x, expected)
  show_isomap_face(list(data = as.matrix(df), meta = data.frame(id = 1)), 1L)
  expect_identical(observed$x, expected)
  expect_identical(observed$args$axes, FALSE)
  expect_identical(observed$args$xlab, "")
})

test_that("MNIST preserves asymmetric pixels in both result formats", {
  observed <- NULL
  local_mocked_bindings(
    image = function(x, ...) observed <<- x,
    .package = "graphics"
  )
  pixels <- matrix(0, nrow = 1L, ncol = 784L)
  pixels[1L, c(1L, 2L, 29L, 784L)] <- c(11, 22, 33, 44)
  expected <- matrix(0, 28L, 28L)
  expected[1L, 28L] <- 11
  expected[2L, 28L] <- 22
  expected[1L, 27L] <- 33
  expected[28L, 1L] <- 44
  canonical <- snedata:::new_image_result(
    pixels,
    data.frame(id = 1L),
    c(height = 28L, width = 28L),
    "gray",
    list(dataset = "MNIST", url = "local")
  )
  for (df in list(as.data.frame(pixels), canonical)) {
    show_mnist_digit(df, 1L)
    expect_identical(observed, expected)
  }
})

test_that("CIFAR preserves channel order and asymmetric pixel positions", {
  observed <- NULL
  local_mocked_bindings(
    rasterImage = function(image, ..., interpolate) {
      observed <<- list(image = image, interpolate = interpolate)
    },
    .package = "graphics"
  )
  path <- tempfile(fileext = ".pdf")
  grDevices::pdf(path)
  on.exit(
    {
      grDevices::dev.off()
      unlink(path)
    },
    add = TRUE
  )
  pixels <- matrix(0, nrow = 1L, ncol = 3072L)
  pixels[1L, c(1L, 1026L, 2081L)] <- 255
  expected <- matrix("#000000", 32L, 32L)
  expected[1L, 1L] <- "#FF0000"
  expected[1L, 2L] <- "#00FF00"
  expected[2L, 1L] <- "#0000FF"
  canonical <- snedata:::format_cifar_result(pixels, 0L, as = "list")
  for (df in list(as.data.frame(pixels), canonical)) {
    for (smooth in c(FALSE, TRUE)) {
      show_cifar(df, 1L, interpolate = smooth)
      expect_identical(observed$image, expected)
      expect_identical(observed$interpolate, smooth)
    }
  }
})

test_that("viewers require one integer index in range", {
  for (show in list(
    show_mnist_digit,
    show_cifar,
    show_frey_face,
    show_isomap_face
  )) {
    for (n in list(0, -1, 1.6, 3, c(1, 2), NA_real_, Inf, "1")) {
      expect_error(show(matrix(0, 2, 4096), n), "integer between 1 and 2")
    }
  }
})
