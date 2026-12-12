# Visualize Isomap face.

Display an image from the Isomap face-pose dataset.

## Usage

``` r
show_isomap_face(df, n, col = grDevices::gray(1:255/255), ...)
```

## Arguments

- df:

  A data frame or canonical list returned by
  [`download_isomap_faces()`](https://jlmelville.github.io/snedata/reference/download_isomap_faces.md).

- n:

  A single integer row index, starting at 1.

- col:

  List of colors to use in the display.

- ...:

  Other arguments passed onto the
  [`graphics::image()`](https://rdrr.io/r/graphics/image.html) function.
