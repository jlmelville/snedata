# Select observations from an image dataset

Select the same rows of the pixel matrix and its metadata. Each row
contains a complete observation, including both cameras for Small NORB.

## Usage

``` r
subset_images(x, rows)
```

## Arguments

- x:

  A [canonical image
  result](https://jlmelville.github.io/snedata/reference/image-results.md)
  of class `snedata_image` returned by
  [`letter_a()`](https://jlmelville.github.io/snedata/reference/letter_a.md)
  or an image downloader with `as = "list"`.

- rows:

  A vector of distinct positive integer row positions in `x`, or a
  logical vector with one `TRUE` or `FALSE` per observation. Missing
  values are not allowed. Use `integer(0)` to select no observations.

## Value

A `snedata_image` with the selected rows in the requested order. The
original IDs, split assignments, image dimensions, channel order and
source are preserved. A single row still has a matrix in `data`.

## Examples

``` r
if (FALSE) { # \dontrun{
mnist <- download_mnist(as = "list", split = "testing")
digits <- subset_images(mnist, mnist$meta$label %in% c("3", "8"))
pair <- subset_images(digits, c(2, 1))
pair$meta
show_mnist_digit(pair, 1)
} # }
```
