# Download QMNIST

QMNIST reconstructs handwritten digits from NIST and extends the test
set to 60,000 images. The training set and first 10,000 test images
correspond to the MNIST examples in the same order. Their pixel values
can differ, which can change nearest neighbors.

## Usage

``` r
download_qmnist(
  base_url = qmnist_url,
  verbose = FALSE,
  as = c("data.frame", "list"),
  timeout = 1800,
  split = c("all", "training", "testing")
)
```

## Format

A data frame with 785 variables:

- `px1`, `px2`, `px3` ... `px784`: Integer pixel intensity from 0
  to 255. The default palette in
  [`show_mnist_digit()`](https://jlmelville.github.io/snedata/reference/show_mnist_digit.md)
  displays low values as dark and high values as light.

- `Label`: The digit represented by the image, in the range 0-9.

Pixels are organized row-wise. The `Label` variable is stored as a
factor.

There are 120,000 digits in the data set. The first 60,000 are the
training set, as found in the `qmnist-train-images-idx3-ubyte.gz` file.
The remaining 60,000 are the test set, from the
`qmnist-test-images-idx3-ubyte.gz` file.

Items in the dataset can be visualized with
[`show_mnist_digit()`](https://jlmelville.github.io/snedata/reference/show_mnist_digit.md).

For more information see <https://github.com/facebookresearch/qmnist>.

## Arguments

- base_url:

  Base URL that the QMNIST files are located at.

- verbose:

  If `TRUE`, then download progress will be logged as a message.

- as:

  Return format. Use `"data.frame"` for the original data frame shape,
  or `"list"` for the canonical image result described in
  [`download_mnist()`](https://jlmelville.github.io/snedata/reference/download_mnist.md).

- timeout:

  Minimum download timeout in seconds. The default is 30 minutes; a
  larger existing global R timeout is preserved.

- split:

  Download both splits in training-then-testing order (`"all"`), or just
  the image and label files for `"training"` or `"testing"`. In list
  results, `meta$id` counts rows from 1 within the returned dataset,
  including when only the testing split is requested.

## Value

If `as = "data.frame"`, a data frame containing the QMNIST digits. If
`as = "list"`, a canonical image result. Its `meta` includes all eight
QMNIST extended-label fields in addition to `id`, `split`, and `label`.

## Details

Downloads the image and label files for the requested splits from
<https://github.com/facebookresearch/qmnist> and converts them to a data
frame or canonical list result.

## References

Yadav, C., & Bottou, L. (2019, May). Cold Case: The Lost MNIST Digits
*arXiv preprint* *arXiv:1905.10498*.
<https://github.com/facebookresearch/qmnist>

## Examples

``` r
if (FALSE) { # \dontrun{
# download the QMNIST data set
qmnist <- download_qmnist()

# first 60,000 instances are the training set
qmnist_train <- head(qmnist, 60000)
# the remaining 60,000 are the test set
qmnist_test <- tail(qmnist, 60000)
} # }
```
