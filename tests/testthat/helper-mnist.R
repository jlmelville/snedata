# Keep the real filenames, parsers and validation for two 2 x 2 images per split.
tiny_mnist_spec <- local({
  original <- snedata:::mnist_spec
  function(dataset) {
    spec <- original(dataset)
    spec$counts[] <- 2L
    spec$image_dim[] <- 2L
    spec
  }
})
