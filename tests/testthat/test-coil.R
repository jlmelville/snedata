write_gray_png <- function(path, values = c(0, 0.25, 0.5, 1), size = 2) {
  png::writePNG(matrix(values, nrow = size), target = path)
}

write_rgb_png <- function(path, values = seq(0, 1, length.out = 12)) {
  png::writePNG(array(values, dim = c(2, 2, 3)), target = path)
}

file_url <- function(path) {
  paste0("file://", normalizePath(path, winslash = "/", mustWork = TRUE))
}

zip_is_available <- function() {
  nzchar(Sys.which("zip"))
}

with_temp_wd <- function(dir, code) {
  oldwd <- setwd(dir)
  on.exit(setwd(oldwd), add = TRUE)
  force(code)
}

make_png_zip <- function(zipfile, files = "obj1__0.png") {
  srcdir <- tempfile()
  dir.create(srcdir)
  write_gray_png(file.path(srcdir, "obj1__0.png"))
  with_temp_wd(srcdir, utils::zip(zipfile, files = files, flags = "-q"))
}

test_that("COIL filename parser reads object and pose ids", {
  parsed <- parse_coil_filename("obj5__150.png", coil100_spec())

  expect_equal(parsed$object, 5L)
  expect_equal(parsed$pose, 150L)
  expect_error(
    parse_coil_filename("not-a-coil-file.png", coil20_spec()),
    "must match"
  )
  expect_error(parse_coil_filename("obj0__0.png", coil20_spec()), "Invalid")
  expect_error(parse_coil_filename("obj1__72.png", coil20_spec()), "Invalid")
  expect_error(parse_coil_filename("obj1__4.png", coil100_spec()), "Invalid")
})

test_that("pixel name helpers match documented order", {
  expect_equal(
    coil20_pixel_names(width = 2, height = 3),
    c("x1_y1", "x1_y2", "x1_y3", "x2_y1", "x2_y2", "x2_y3")
  )
  expect_equal(
    coil100_pixel_names(width = 2, height = 2),
    c(
      "r_x1_y1",
      "r_x1_y2",
      "r_x2_y1",
      "r_x2_y2",
      "g_x1_y1",
      "g_x1_y2",
      "g_x2_y1",
      "g_x2_y2",
      "b_x1_y1",
      "b_x1_y2",
      "b_x2_y1",
      "b_x2_y2"
    )
  )
})

test_that("COIL specifications produce canonical dimensions in both formats", {
  cases <- list(
    list(
      spec = coil20_spec(),
      raw_dim = c(height = 128L, width = 128L),
      image_dim = c(height = 128L, width = 128L, channels = 1L),
      channel_order = "gray"
    ),
    list(
      spec = coil100_spec(),
      raw_dim = c(height = 128L, width = 128L, channels = 3L),
      image_dim = c(height = 128L, width = 128L, channels = 3L),
      channel_order = c("red", "green", "blue")
    )
  )

  for (case in cases) {
    expect_identical(case$spec$dim, case$raw_dim)
    images <- matrix(0, nrow = 1L, ncol = prod(case$spec$dim))

    for (output in c("list", "data.frame")) {
      result <- format_coil_result(
        images,
        objects = 1L,
        poses = 0L,
        spec = case$spec,
        as = output
      )

      if (output == "list") {
        expect_identical(result$image_dim, case$image_dim)
        expect_identical(result$channel_order, case$channel_order)
      } else {
        expect_s3_class(result, "data.frame")
        expect_identical(ncol(result), ncol(images) + 1L)
      }
    }
  }
})

test_that("PNG shape checks ignore names on specification dimensions", {
  skip_if_not_installed("png")

  cases <- list(
    list(
      spec = coil20_spec(),
      image = matrix(0, nrow = 128L, ncol = 128L)
    ),
    list(
      spec = coil100_spec(),
      image = array(0, dim = c(128L, 128L, 3L))
    )
  )

  for (case in cases) {
    path <- tempfile(fileext = ".png")
    expected_dim <- unname(case$spec$dim)
    png::writePNG(case$image, target = path)

    expect_identical(dim(read_coil_png(path, spec = case$spec)), expected_dim)
  }
})

mini_coil_spec <- function(spec) {
  spec$dim[1:2] <- 2L
  spec$object_range <- 1L
  spec$pose_range <- 0L
  pixel_names <- spec$pixel_names
  spec$pixel_names <- function() pixel_names(width = 2L, height = 2L)
  spec
}

test_that("complete miniature COIL specifications reach result formatting", {
  skip_if_not_installed("png")

  gray_spec <- mini_coil_spec(coil20_spec())
  rgb_spec <- mini_coil_spec(coil100_spec())

  cases <- list(
    list(
      spec = gray_spec,
      image = matrix(seq(0, 1, length.out = 4L), nrow = 2L),
      image_dim = c(height = 2L, width = 2L, channels = 1L)
    ),
    list(
      spec = rgb_spec,
      image = array(seq(0, 1, length.out = 12L), dim = c(2L, 2L, 3L)),
      image_dim = c(height = 2L, width = 2L, channels = 3L)
    )
  )

  for (case in cases) {
    dir <- tempfile()
    dir.create(dir)
    png::writePNG(case$image, target = file.path(dir, "obj1__0.png"))

    canonical <- read_coil_dir(
      dir,
      as = "list",
      spec = case$spec
    )
    legacy <- read_coil_dir(
      dir,
      as = "data.frame",
      spec = case$spec
    )

    expect_identical(canonical$image_dim, case$image_dim)
    expect_identical(canonical$meta$id, "1_0")
    expect_identical(canonical$source$url, case$spec$url)
    expect_match(canonical$source$url, "[.]zip$")
    expect_identical(ncol(legacy), as.integer(prod(case$spec$dim) + 1L))
    expect_identical(rownames(legacy), "1_0")
  }
})

test_that("read_coil_dir returns sorted data frames and canonical lists", {
  skip_if_not_installed("png")

  tmpdir <- tempfile()
  dir.create(tmpdir)
  write_gray_png(file.path(tmpdir, "obj10__0.png"), values = c(1, 0.5, 0.25, 0))
  write_gray_png(file.path(tmpdir, "obj2__0.png"), values = c(0, 0.25, 0.5, 1))
  spec <- mini_coil_spec(coil20_spec())
  spec$object_range <- c(2L, 10L)
  df <- read_coil_dir(tmpdir, spec)
  mat <- read_coil_dir(tmpdir, spec, as = "list")

  expect_s3_class(df, "data.frame")
  expect_equal(rownames(df), c("2_0", "10_0"))
  expect_equal(names(df), c("x1_y1", "x1_y2", "x2_y1", "x2_y2", "Label"))
  expect_equal(as.character(df$Label), c("2", "10"))
  expect_named(mat, c("data", "meta", "image_dim", "channel_order", "source"))
  expect_equal(dim(mat$data), c(2L, 4L))
  expect_equal(unname(mat$data[, 1]), c(0, 1))
  expect_equal(mat$meta$id, c("2_0", "10_0"))
  expect_equal(as.character(mat$meta$label), c("2", "10"))
})

test_that("RGB PNGs can be read into documented channel order", {
  skip_if_not_installed("png")

  tmpdir <- tempfile()
  dir.create(tmpdir)
  write_rgb_png(file.path(tmpdir, "obj1__0.png"))

  df <- read_coil_dir(tmpdir, mini_coil_spec(coil100_spec()))

  expect_equal(names(df)[1:12], coil100_pixel_names(width = 2, height = 2))
  expect_equal(rownames(df), "1_0")
  expect_equal(as.character(df$Label), "1")
})

test_that("COIL readers report missing files, duplicate ids, and wrong shapes", {
  skip_if_not_installed("png")

  tmpdir <- tempfile()
  dir.create(tmpdir)
  expect_error(read_coil_dir(tmpdir, coil20_spec()), "No PNG files")

  nested <- file.path(tmpdir, "nested")
  dir.create(nested)
  write_gray_png(file.path(tmpdir, "obj1__0.png"), size = 128)
  write_gray_png(file.path(nested, "obj1__0.png"), size = 128)
  expect_error(
    read_coil_dir(tmpdir, coil20_spec()),
    "Duplicate COIL"
  )

  wrong_shape <- tempfile()
  dir.create(wrong_shape)
  write_gray_png(file.path(wrong_shape, "obj1__0.png"), size = 2)
  expect_error(
    read_coil_png(file.path(wrong_shape, "obj1__0.png"), coil20_spec()),
    "Expected COIL-20 image"
  )
})

test_that("complete COIL dataset validation is enforced at dataset layer", {
  metadata <- data.frame(
    file = "obj1__0.png",
    object = 1L,
    pose = 0L
  )
  expect_error(
    validate_coil_metadata(metadata, spec = coil20_spec()),
    "exactly 1440 images"
  )
  expect_error(
    validate_coil_metadata(metadata, spec = coil100_spec()),
    "exactly 7200 images"
  )
})

test_that("zip entry validation rejects unsafe and duplicate normalized paths", {
  expect_silent(validate_zip_entries(c("coil/obj1__0.png")))
  expect_error(validate_zip_entries(c("../obj1__0.png")), "unsafe")
  expect_error(validate_zip_entries(c("/tmp/obj1__0.png")), "unsafe")
  expect_error(validate_zip_entries(c("C:/tmp/obj1__0.png")), "unsafe")
  expect_error(
    validate_zip_entries(c("coil/obj1__0.png", "coil\\\\obj1__0.png")),
    "duplicate"
  )
})

test_that("download_coil cleans an explicit destination file after reader errors", {
  skip_if_not_installed("png")
  skip_if_not(zip_is_available(), "zip command is not available")

  zipfile <- tempfile(fileext = ".zip")
  make_png_zip(zipfile)
  destfile <- tempfile()

  spec <- coil20_spec()
  spec$url <- file_url(zipfile)
  expect_error(
    download_coil(spec, file = destfile, cleanup = TRUE),
    "exactly 1440 images"
  )
  expect_false(file.exists(paste0(destfile, ".zip")))
  extract_dirs <- list.dirs(
    dirname(destfile),
    recursive = FALSE,
    full.names = TRUE
  )
  expect_false(any(grepl("^coil-extract-", basename(extract_dirs))))
})

test_that("show_coil_object plots data frames and matrix-list results", {
  images <- matrix(seq(0, 1, length.out = 128 * 128), nrow = 1)
  df <- format_coil_result(
    images,
    objects = 1L,
    poses = 0L,
    spec = coil20_spec()
  )
  mat <- format_coil_result(
    images,
    objects = 1L,
    poses = 0L,
    spec = coil20_spec(),
    as = "list"
  )

  path <- tempfile(fileext = ".pdf")
  grDevices::pdf(path)
  on.exit(grDevices::dev.off(), add = TRUE)

  expect_silent(show_coil_object(df, object = 1, pose = 0))
  expect_silent(show_coil_object(mat, object = 1, pose = 0))
  expect_error(show_coil_object(df, object = 1, pose = 1), "No row")
})

test_that("COIL data-frame viewers select named pixels without labels", {
  images <- matrix(seq(0, 1, length.out = 128 * 128), nrow = 1)
  df <- format_coil_result(
    images,
    objects = 1L,
    poses = 0L,
    spec = coil20_spec()
  )
  df$Source <- "legacy metadata"
  df <- df[c("Label", "Source", coil20_pixel_names())]
  label_free <- df[, setdiff(names(df), "Label"), drop = FALSE]

  expect_equal(unname(as.matrix(coil_feature_data(df))), images)
  expect_equal(unname(as.matrix(coil_feature_data(label_free))), images)

  path <- tempfile(fileext = ".pdf")
  grDevices::pdf(path)
  on.exit(grDevices::dev.off(), add = TRUE)

  expect_silent(show_coil_object(df, object = 1, pose = 0))
  expect_silent(show_coil_object(label_free, object = 1, pose = 0))
})

test_that("show_coil_object explains COIL-100 poses are angles", {
  images <- matrix(seq(0, 1, length.out = 128 * 128 * 3), nrow = 1)
  df <- format_coil_result(
    images,
    objects = 1L,
    poses = 0L,
    spec = coil100_spec()
  )

  path <- tempfile(fileext = ".pdf")
  grDevices::pdf(path)
  on.exit(grDevices::dev.off(), add = TRUE)

  expect_silent(show_coil_object(df, object = 1, pose = 0))
  expect_error(
    show_coil_object(df, object = 1, pose = 1),
    "COIL-100 uses viewing angles"
  )
})

test_that("COIL download checks for png before download work", {
  download_called <- FALSE

  with_mocked_bindings(
    is_installed = function(pkgname) FALSE,
    download_asset = function(...) {
      download_called <<- TRUE
    },
    expect_error(
      download_coil20(),
      "Please install the 'png' package"
    ),
    .package = "snedata"
  )

  expect_false(download_called)
})
