test_that("changing the bend preserves the sampled strip and noise", {
  set.seed(42)
  wide <- hairpin(as = "list")
  set.seed(42)
  tight <- hairpin(radius = 0.014, as = "list")
  set.seed(42)
  sharp <- hairpin(radius = 0.014, separation = 0.180, as = "list")

  set.seed(42)
  flat <- cbind(t = runif(4000, -0.65, 0.65), y = runif(4000, 0, 0.32))
  noise <- matrix(rnorm(3 * 4000, sd = 0.003), ncol = 3)
  expect_equal(wide$intrinsic, flat)
  expect_identical(wide$intrinsic, as.matrix(wide$meta[c("t", "y")]))
  for (bend in list(wide, tight, sharp)) {
    expect_identical(bend$intrinsic, wide$intrinsic)
    expect_identical(bend$meta, wide$meta)
    expect_identical(bend$noiseless[, "y"], flat[, "y"])
    expect_equal(bend$data, bend$noiseless + noise)
  }
})

test_that("a hairpin without a straight section has a semicircular turn", {
  set.seed(42)
  bend <- hairpin(500, radius = 0.1, noise = 0, as = "list")
  seed <- .Random.seed
  set.seed(42)
  df <- hairpin(500, radius = 0.1, separation = 0.2, noise = 0)
  expect_identical(.Random.seed, seed)
  expect_identical(as.matrix(df[1:3]), bend$data)
  expect_identical(df$color, bend$meta$color)
  expect_identical(bend$data, bend$noiseless)

  turn <- abs(bend$meta$t) < 0.1 * pi / 2
  expect_equal(sqrt(df$x[turn]^2 + df$z[turn]^2), rep(0.1, sum(turn)))
  expect_equal(df$z[!turn], 0.1 * sign(bend$meta$t[!turn]))
})

test_that("the wide, sharp bend preserves distance along each part of the turn", {
  set.seed(42)
  bend <- hairpin(radius = 0.014, separation = 0.180, noise = 0, as = "list")
  x <- bend$data[, "x"]
  z <- bend$data[, "z"]
  t <- bend$meta$t
  straight <- abs(t) <= 0.076
  face <- abs(t) >= 0.076 + 0.014 * pi / 2
  arc <- !straight & !face

  expect_equal(x[straight], rep(0.014, sum(straight)))
  expect_equal(z[straight], t[straight])
  dz <- abs(z[arc]) - 0.076
  expect_equal(sqrt(x[arc]^2 + dz^2), rep(0.014, sum(arc)))
  expect_equal(atan2(dz, x[arc]) * 0.014, abs(t[arc]) - 0.076)
  expect_equal(sign(z[arc]), sign(t[arc]))
  expect_equal(z[face], 0.090 * sign(t[face]))
  expect_equal(abs(t[face]) + x[face], rep(0.076 + 0.014 * pi / 2, sum(face)))
})

test_that("hairpins require a feasible turn and two flat faces", {
  expect_error(hairpin(0), "n must be a positive integer")
  expect_error(hairpin(radius = 0), "radius must be a positive")
  expect_error(hairpin(separation = Inf), "separation must be a positive")
  expect_error(hairpin(separation = 0.17), "at least twice")
  expect_error(hairpin(radius = 1.3 / pi), "flat faces")
  expect_error(hairpin(separation = 1.2), "flat faces")
  expect_error(hairpin(noise = -1), "noise must be a nonnegative")
  expect_error(hairpin(as = "matrix"), "arg")
})
