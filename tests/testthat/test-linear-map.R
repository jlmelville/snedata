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
