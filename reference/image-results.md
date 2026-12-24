# Canonical image-dataset results

[`letter_a()`](https://jlmelville.github.io/snedata/reference/letter_a.md)
and image downloaders called with `as = "list"` share one structure. It
has `data`, a matrix with one observation per row (an image item or
multi-camera observation); `meta`, a data frame with matching rows;
`image_dim`, named image dimensions; `channel_order`; and `source`, a
list containing the dataset name and a URL for the download or
reference.

## Details

The list has class `snedata_image`. Printing it shows the dataset name,
matrix dimensions (observations by features), image dimensions, channel
order, split counts when available, and metadata columns. For a result
`x`, use `x$data` to access the pixels and `x$meta` for the matching
metadata. Ordinary list indexing applies, so `x[1]` selects the first
component. Use
[`subset_images()`](https://jlmelville.github.io/snedata/reference/subset_images.md)
to select observations and their metadata together.

Metadata names are lower case: `label`, `description`, `split`, `id`,
`object`, and `pose` are used when applicable. Dataset-specific source
fields remain in `meta`. `split` records train/test identity explicitly.
The downloaders also offer the legacy data frame with
`as = "data.frame"`.
