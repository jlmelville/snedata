test_that("letter A poses cover the grid and fit inside the canvas", {
  set.seed(42)
  seed <- .Random.seed
  a <- letter_a()
  expect_identical(.Random.seed, seed)
  expect_s3_class(a, "snedata_image")
  expect_identical(dim(a$data), c(888L, 14400L))
  expect_identical(a$image_dim, c(height = 120L, width = 120L))
  expect_identical(a$channel_order, "gray")
  expect_identical(a$source$pixel_order, "column-major")
  expect_identical(a$meta$id, 1:888)
  expect_equal(a$meta$angle, rep(seq(-36, 36, 2), 24))
  expect_equal(a$meta$scale, rep(seq(0.425, 1, 0.025), each = 37))
  expect_identical(range(a$data), c(0L, 255L))

  edge <- matrix(FALSE, 120, 120)
  edge[c(1, 120), ] <- TRUE
  edge[, c(1, 120)] <- TRUE
  expect_true(all(a$data[, as.vector(edge)] == 255L))

  # At positive angles the apex moves to the left of the upright A.
  left <- matrix(a$data[888, ], nrow = 120)
  right <- matrix(a$data[852, ], nrow = 120)
  expect_identical(left, right[, 120:1])
  expect_equal(left[31, c(39, 82)], c(0, 255))
  upright <- a$data[a$meta$angle == 0, ]
  expect_true(all(diff(rowSums(upright < 128)) > 0))
  large <- matrix(upright[24, ], nrow = 120)
  # Down the center column, pass through the apex, opening, bar and gap.
  expect_equal(large[c(25, 48, 72, 96), 60], c(0, 255, 0, 255))
})

test_that("the letter A hole matches subsetting the full grid exactly", {
  a <- letter_a()
  hole <- with(a$meta, abs(angle) <= 12 & scale >= 0.6 & scale <= 0.8)
  set.seed(42)
  seed <- .Random.seed
  partial <- letter_a(hole = TRUE)
  expect_identical(.Random.seed, seed)
  expect_identical(dim(partial$data), c(771L, 14400L))
  expect_identical(partial$meta$id, which(!hole))
  expect_identical(partial, subset_images(a, !hole))
})

test_that("letter A requires a single logical value for hole", {
  for (bad in list(NA, 1, "TRUE", logical(0), c(TRUE, FALSE))) {
    expect_error(letter_a(hole = bad), "hole.*TRUE or FALSE")
  }
})
