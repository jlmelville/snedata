test_that("list results preserve coordinates, colors and the random stream", {
  for (generate in list(swiss_roll, s_curve, s_curve_hole)) {
    set.seed(42)
    df <- generate(50)
    seed <- .Random.seed
    set.seed(42)
    result <- generate(50, as = "list")
    expect_identical(.Random.seed, seed)
    expect_identical(result$data, as.matrix(df[1:3]))
    expect_identical(result$meta$color, df$color)
    expect_identical(result$noiseless, result$data)
    expect_error(generate(as = "matrix"), "arg")
  }
})

test_that("Swiss roll intrinsic distances use arc length and height", {
  set.seed(42)
  roll <- swiss_roll(5, min_phi = 1, max_phi = 6, max_z = 2, as = "list")
  phi <- roll$meta$phi
  arc <- vapply(
    phi,
    function(t) {
      integrate(function(x) sqrt(1 + x^2), 0, t, rel.tol = 1e-12)$value
    },
    numeric(1)
  )
  expect_equal(roll$intrinsic, cbind(arc_length = arc, z = roll$meta$z))
  expect_equal(
    roll$data,
    cbind(x = phi * cos(phi), y = phi * sin(phi), z = roll$meta$z)
  )
})

test_that("the S-curve retains latent values and masks by observed position", {
  set.seed(25)
  curve <- s_curve(500, noise = 0.2, as = "list")
  set.seed(25)
  clean <- s_curve(500, as = "list")
  expect_identical(curve$noiseless, clean$data)
  expect_identical(curve$intrinsic, as.matrix(curve$meta[c("t", "y")]))
  t <- curve$meta$t
  expect_equal(
    curve$noiseless,
    cbind(x = sin(t), y = curve$meta$y, z = sign(t) * (cos(t) - 1))
  )
  outside <- function(x) x[, 1]^2 + (x[, 2] - 1)^2 + x[, 3]^2 > 0.3
  keep <- outside(curve$data)
  expect_true(any(!keep) && any(keep != outside(clean$data)))
  set.seed(25)
  hole <- s_curve_hole(500, noise = 0.2, as = "list")
  for (name in names(curve)) {
    expected <- curve[[name]][keep, , drop = FALSE]
    rownames(expected) <- NULL
    expect_identical(hole[[name]], expected)
  }
})
