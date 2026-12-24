# Rotating and resizing the letter A

Can you recover the angle and size of a capital A from its pixels?
`letter_a()` draws the same three strokes at 37 angles and 24 sizes. It
uses no fonts, downloads or random numbers.

## Usage

``` r
letter_a(hole = FALSE)
```

## Arguments

- hole:

  If `TRUE`, omit the 117 poses with angles from -12 to 12 degrees and
  scales from 0.6 to 0.8, including both endpoints of each range. The
  default (`FALSE`) keeps the full grid.

## Value

A [canonical image
result](https://jlmelville.github.io/snedata/reference/image-results.md)
with 888 observations by default or 771 with `hole = TRUE`.

- `data` has 14,400 integer pixel values per row, from black (0) to
  white (255). Pixels run down each column from the top left, then
  across to the right. Use `matrix(a$data[i, ], nrow = 120)` to see the
  pixel grid.

- `meta` contains the original row `id`, `angle` in degrees and relative
  `scale`. Angle varies fastest.

- `image_dim` gives the height and width. `channel_order` is `"gray"`.

- `source` records the dataset name, the paper URL and the pixel order.

## Details

Each image is 120 by 120 pixels. The letter rotates about the center of
the canvas from -36 to 36 degrees in steps of 2. Positive angles turn
the letter counterclockwise. At each angle, the shape and stroke width
scale together from 0.425 to 1 in steps of 0.025.

This reconstruction uses the image count and resolution from Figure 4 of
Budninskiy et al. (2018). The glyph, grid and rectangular hole are
choices made here. Equal changes in angle or scale need not give equal
distances between images.

With `hole = TRUE`, the remaining images have the same pixels and IDs as
in the full set. To make a different hole, use
[`subset_images()`](https://jlmelville.github.io/snedata/reference/subset_images.md)
on the full set.

## References

Budninskiy, M., Yin, G., Feng, L., Tong, Y., & Desbrun, M. (2018).
[Parallel Transport Unfolding: A Connection-based Manifold Learning
Approach](https://arxiv.org/abs/1806.09039). Figure 4 and Section 4.3.

## Examples

``` r
a <- letter_a()
partial <- letter_a(hole = TRUE)

# Match a pose by its original ID.
id <- partial$meta$id[272]
identical(
  partial$data[272, ],
  a$data[id, ]
)
#> [1] TRUE

# Display the last pose.
pixels <- matrix(a$data[888, ], 120)
plot(as.raster(pixels, max = 255))
```
