test_that("Distill circles and the trefoil use a fixed angle scale", {
  # A full turn spans 300 degrees of hue. The endpoint is excluded.
  expected <- c(
    "#BF4040",
    "#BF8E40",
    "#9FBF40",
    "#51BF40",
    "#40BF80",
    "#40B0BF",
    "#4060BF",
    "#6F40BF"
  )
  expect_identical(circle_data(1)$color, expected[1])
  expect_identical(circle_data(8)$color, expected)
  # Distill rounds this angle down to hue 89 before converting it to RGB.
  expect_identical(circle_data(50)$color[16], "#82BF40")
  expect_identical(trefoil_data(8)$color, expected)
  expect_identical(
    random_circle_cluster_data(8)$color,
    rep(expected, each = 20)
  )

  set.seed(42)
  first <- random_circle_data(2)
  set.seed(42)
  more <- random_circle_data(20)
  expect_identical(first$color, more$color[1:2])
})

test_that("Distill step sequences cover only three quarters of the hue scale", {
  set.seed(42)
  for (df in list(ortho_curve(100), random_walk(100, 2), random_jump(100, 2))) {
    expect_identical(df$color[c(1, 100)], c("#BF4040", "#4066BF"))
  }
})

test_that("linear_map maps constant finite input to the midpoint", {
  expect_equal(snedata:::linear_map(rep(1, 3)), rep(0.5, 3))
  expect_equal(snedata:::linear_map(rep(1, 3), from = -2, to = 4), rep(1, 3))
})

test_that("linear_map rejects non-finite input clearly", {
  expect_error(snedata:::linear_map(c(1, NA)), "finite")
  expect_error(snedata:::linear_map(c(1, Inf)), "finite")
})

test_that("color mapping preserves repeated hues, order and names", {
  for (x in list(numeric(), c(a = 2, b = 2), c(x = 5, y = 0, z = 5, w = 2))) {
    expected <- vapply(
      linear_map(x),
      function(v) hsl_to_rgb(floor(270 * v), 60, 40),
      ""
    )
    expect_identical(linear_color_map(x, 270, 60, 40), expected)
  }
})
