# Changelog

## snedata 0.1.0.9000 (development version)

- [`download_1000_genomes()`](https://jlmelville.github.io/snedata/reference/download_1000_genomes.md)
  returns genotype counts for 3,450 samples at 868 variants. Missing
  calls are `NA`. Use `as = "list"` to keep the genotype matrix separate
  from the sample IDs and population labels.
- [`letter_a()`](https://jlmelville.github.io/snedata/reference/letter_a.md)
  draws 888 images of a rotating and resizing capital A. Use
  `letter_a(hole = TRUE)` to leave out 117 nearly upright, medium-sized
  letters while keeping the original IDs of the remaining images. Embed
  the pixels, then use the known angles and sizes to check the map.
- With
  [`hairpin()`](https://jlmelville.github.io/snedata/reference/hairpin.md),
  fold the same strip into a wide or tight bend. Set `separation` to
  widen the gap between the faces while keeping the bend radius fixed.
  Use `as = "list"` to get the unrolled coordinates.

## snedata 0.1.0

### Highlights

- How well did your embedding unroll the Swiss roll? With
  `roll <- swiss_roll(as = "list")`, give your method `roll$data` and
  compare the result with the flat sheet in `roll$intrinsic`.
  [`s_curve()`](https://jlmelville.github.io/snedata/reference/s_curve.md)
  and
  [`s_curve_hole()`](https://jlmelville.github.io/snedata/reference/s_curve_hole.md)
  also return intrinsic coordinates with `as = "list"`.
- Try the examples from *How to Use t-SNE Effectively*. For instance,
  with `x <- two_clusters_data(50, as = "list")`, `x$meta$cluster` tells
  you which Gaussian generated each point, even if the clusters overlap.
- Download images from MNIST or CIFAR-10, or try 20 Newsgroups for text.
  With `download_mnist(as = "list")` you can use
  [`subset_images()`](https://jlmelville.github.io/snedata/reference/subset_images.md)
  to select just the threes and eights, keeping the labels with the
  pixels. Use
  [`show_mnist_digit()`](https://jlmelville.github.io/snedata/reference/show_mnist_digit.md)
  to see an individual digit.
- The [datasets
  guide](https://jlmelville.github.io/snedata/articles/datasets.html)
  compares dataset sizes, lists optional packages and shows how to use
  the results.

### Updating from a development version

- If you used `as = "matrix"` in 0.0.0.9002, use `as = "list"` and
  extract the matrix with `x$data`, where `x` is the returned list.
- Image lists now have class `snedata_image` and print a short summary.
  You can still use `x$data` and `x$meta` in older saved lists. To use
  [`subset_images()`](https://jlmelville.github.io/snedata/reference/subset_images.md)
  with those datasets, download them again with `as = "list"`. As
  before, `x[1]` selects the first list component.
- The Distill circles, trefoil, orthogonal steps, random walks and
  random jumps use the original color scale. If you recreate a plot with
  the same seed, the colors can change but the coordinates stay the
  same.
- [`random_circle_cluster_data()`](https://jlmelville.github.io/snedata/reference/random_circle_cluster_data.md)
  and
  [`download_twenty_newsgroups()`](https://jlmelville.github.io/snedata/reference/download_twenty_newsgroups.md)
  now use consecutive row names. Use `Id` to match Newsgroups documents
  across subsets.

## snedata 0.0.0.9005

*December 22 2026*

- [`two_clusters_data()`](https://jlmelville.github.io/snedata/reference/two_clusters_data.md),
  [`two_different_clusters_data()`](https://jlmelville.github.io/snedata/reference/two_different_clusters_data.md),
  [`three_clusters_data()`](https://jlmelville.github.io/snedata/reference/three_clusters_data.md)
  and
  [`subset_clusters_data()`](https://jlmelville.github.io/snedata/reference/subset_clusters_data.md)
  now accept `as = "list"`. Use `data` for the coordinates and
  `meta$cluster` to identify which Gaussian generated each point.
- Image datasets returned with `as = "list"` now have class
  `snedata_image` and print a compact summary. The list fields and
  indexing are unchanged.
- [`subset_images()`](https://jlmelville.github.io/snedata/reference/subset_images.md)
  selects or reorders observations in an image dataset, keeping the
  pixels, labels and original IDs together.
- [`show_frey_face()`](https://jlmelville.github.io/snedata/reference/show_frey_face.md)
  and
  [`show_olivetti_face()`](https://jlmelville.github.io/snedata/reference/show_olivetti_face.md)
  now display faces with square pixels, no axes and a linear grayscale
  palette by default.
- The Distill circle, trefoil, orthogonal step, random walk and random
  jump generators now use the original fixed color scale. This changes
  the `color` column while preserving coordinates for a given seed.
- [`download_twenty_newsgroups()`](https://jlmelville.github.io/snedata/reference/download_twenty_newsgroups.md)
  and
  [`random_circle_cluster_data()`](https://jlmelville.github.io/snedata/reference/random_circle_cluster_data.md)
  now number rows consecutively. Use `Id` to identify a Newsgroups
  document across subsets.

*December 11 2026*

- Fixed archive cleanup in the CIFAR-10, COIL and 20 Newsgroups
  downloaders. Paths containing wildcard characters could cause
  unrelated files and directories to be deleted.
- [`swiss_roll()`](https://jlmelville.github.io/snedata/reference/swiss_roll.md),
  [`s_curve()`](https://jlmelville.github.io/snedata/reference/s_curve.md)
  and
  [`s_curve_hole()`](https://jlmelville.github.io/snedata/reference/s_curve_hole.md)
  now offer `as = "list"` with observed, noiseless and intrinsic
  coordinates and sampling metadata.
- Fixed
  [`two_clusters_data()`](https://jlmelville.github.io/snedata/reference/two_clusters_data.md)
  when only one cluster has a single dimension. Single-coordinate
  generators now consistently name that column `X1`. Gaussian, cube and
  simplex generators accept one color or one per point.
- The four MNIST-family downloaders accept `split = "training"` or
  `split = "testing"` to download only that split. IDs start at 1 in
  each returned result.
- `download_isomap_faces(as = "list")` keeps poses and lighting separate
  from the pixels.
  [`show_isomap_face()`](https://jlmelville.github.io/snedata/reference/show_isomap_face.md)
  accepts either return format.
- MNIST-family and Small NORB downloads check the expected dimensions
  and split sizes before reading the data. 20 Newsgroups now uses HTTPS
  and checks the archive’s SHA-256 digest on R 4.5 and later.
- `download_isomap_faces(compression = "none")` now selects the
  uncompressed mirror when `url` is omitted. Isomap downloads reject
  empty, nonnumeric or nonfinite matrices.
- Small NORB loads images in blocks to reduce peak memory use.
- COIL archives extract faster and list results identify the ZIP URL.
  Generators reuse colors for points with the same hue.
- MNIST, CIFAR and Frey viewers require a single integer row index in
  range.

## snedata 0.0.0.9004

*October 29 2026*:

- [`download_isomap_faces()`](https://jlmelville.github.io/snedata/reference/download_isomap_faces.md)
  now uses a commit-pinned uncompressed mirror when both `url` and
  `compression` are omitted, so the default no longer requires an
  external decompressor. A supplied URL still defaults to `"compress"`,
  and supplying only `compression` still selects the archived Stanford
  file.

*October 12 2026*:

- [`download_isomap_faces()`](https://jlmelville.github.io/snedata/reference/download_isomap_faces.md)
  now accepts `compression = "none"` for uncompressed MAT files. Its
  help includes a commit-pinned mirror fallback.

*September 5 2026*:

- CIFAR-10 and COIL downloaders now protect existing files and
  directories from being overwritten or removed during cleanup.
- `download_twenty_newsgroups(cleanup = FALSE)` now keeps the archive
  alongside extracted files, even if extraction fails.
- Improved checks for malformed Small NORB files and inconsistent or
  duplicate observation metadata.
- Reduced the number of file reads needed to validate CIFAR-10 and
  Newsgroups archives.
- [`show_isomap_face()`](https://jlmelville.github.io/snedata/reference/show_isomap_face.md)
  now allows custom axes and labels via `axes`, `xlab`, and `ylab`.

*August 26 2026*:

- [`download_cifar10()`](https://jlmelville.github.io/snedata/reference/download_cifar10.md)
  now defaults to a one-hour download timeout.

*August 22 2026*:

- [`download_coil20()`](https://jlmelville.github.io/snedata/reference/download_coil20.md)
  and
  [`download_coil100()`](https://jlmelville.github.io/snedata/reference/download_coil100.md)
  now return downloaded images correctly for both `as = "list"` and
  `as = "data.frame"`.

## snedata 0.0.0.9003

*July 16 2026*:

- New functions:
  [`download_coil20()`](https://jlmelville.github.io/snedata/reference/download_coil20.md),
  [`download_coil100()`](https://jlmelville.github.io/snedata/reference/download_coil100.md),
  and
  [`show_coil_object()`](https://jlmelville.github.io/snedata/reference/show_coil_object.md)
  for the COIL-20 and COIL-100 image datasets. Downloading the data
  requires installing the optional `png` package. This functionality
  formerly lived in the [coil20](https://github.com/jlmelville/coil20)
  repo.
- Improved validation and cleanup of downloaded binary data and
  archives.
- Improved validation of synthetic data generators.
- Fixed QMNIST broken links due to project being archived.
- [`download_mammoth10k()`](https://jlmelville.github.io/snedata/reference/download_mammoth10k.md)
  and
  [`download_mammoth50k()`](https://jlmelville.github.io/snedata/reference/download_mammoth50k.md)
  now both return coordinates in `X`, `Y`, `Z` column order. Code that
  selected Mammoth coordinates by position should be updated to use the
  canonical order.
- All network dataset downloaders now have a configurable `timeout`
  argument, defaulting to 30 minutes. Their downloads preserve an
  already-larger global R timeout and restore it afterward.
- `as = "matrix"` from 0.0.0.9002 has been changed to `as = "list"` and
  used by all relevant dataset functions.
- [`synthetic_hierarchical_data()`](https://jlmelville.github.io/snedata/reference/synthetic_hierarchical_data.md)
  adds `colors = "macro"`, and `colors = "none"` arguments, which do not
  require the `colorspace` dependency to be installed.
- `synthetic_hierarchical_data(colors = "full")` and COIL downloaders
  now fail fast if optional dependencies are not installed, before
  generating data or starting a download.
- Fixed non-unique document identifiers returned by
  [`download_twenty_newsgroups()`](https://jlmelville.github.io/snedata/reference/download_twenty_newsgroups.md).
  `Id` now has the form `subset/newsgroup/filename`, while `FileId`
  preserves the original character filename.
- `helix(nwinds)` now requires a positive integer so it always forms a
  closed curve as documented.

## snedata 0.0.0.9002

*July 2 2026*

- a lot of tidying up, especially around cleaning up temp files and
  network connections.
- instead of a dataframe, for some larger datasets, you can now return a
  list containing the matrix of the numeric data and any labels
  separately. Supply `as = "matrix"`.
- “new” datasets: The swiss roll and faces dataset from the [Isomap
  paper](https://www.science.org/doi/10.1126/science.290.5500.2319), via
  `download_isomap_swiss_roll` and `download_isomap_faces`,
  respectively. Also, a function to view items in the faces dataset via
  `show_isomap_face`. Probably of historical interest only, but I think
  we should preserve this history. Now vanished from the MIT webpage,
  one must rummage through the Internet Archive, and have the optional
  [R.matlab](https://cran.r-project.org/package=R.matlab) package
  installed. The faces dataset is stored as a Unix `compress` file, so
  you also need an external `gzip` or `uncompress` command (I tried and
  failed to get this to work with the `archive` package). Based on a
  [gist](https://gist.github.com/jlmelville/339dfeb80c3e836e887d70a37679b244)
  I wrote a few years ago.
- new(er) dataset:
  [`synthetic_hierarchical_data()`](https://jlmelville.github.io/snedata/reference/synthetic_hierarchical_data.md)
  generates the 5 x 5 x 5 hierarchical Gaussian cluster data set used in
  the PaCMAP paper.

## snedata 0.0.0.9001 and earlier

*March 2 2025* New link to download the MNIST digits. The original pages
on Yann LeCun’s website seem to have gone kaput. Fortunately
<https://github.com/fgnt/mnist> maintained a mirror.

*November 25 2023* Added the [20
Newsgroups](http://qwone.com/~jason/20Newsgroups/) text dataset. You’ll
need to look at packages like
[tm](https://cran.r-project.org/package=tm) or
[tidytext](https://cran.r-project.org/package=tidytext) to process this
into a form suitable for embedding.

*May 14 2022* Added the `taspheres` function to generate the “spheres”
dataset of high dimensional spheres nested inside a larger sphere, as
used in the [Topological Autoencoders](https://arxiv.org/abs/1906.00722)
paper.

*December 24 2021*. Added the S-curve with a hole and 2D curve datasets
used in the [PaCMAP](https://arxiv.org/abs/2012.04456) paper.

*December 21 2021*. Added the mammoth datasets from [Understanding
UMAP](https://pair-code.github.io/understanding-umap/).

*June 29 2019*. Added
[QMNIST](https://github.com/facebookresearch/qmnist).

*March 6 2019*. Added
[CIFAR-10](https://cave.cs.toronto.edu/kriz/cifar.html).

*February 23 2019*. Added [Small
NORB](https://cs.nyu.edu/~yann/data/norb-v1.0-small/).

*December 14 2018*. Added
[Kuzushiji-MNIST](https://github.com/rois-codh/kmnist).
