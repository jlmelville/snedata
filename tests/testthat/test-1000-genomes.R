genomes_fixture <- function(root, gt = "./.", sample_id = "s1", group = "B") {
  spec <- snedata:::genomes_spec()
  spec$samples <- 3L
  spec$variants <- 2L
  paths <- file.path(root, basename(spec$urls))
  names(paths) <- names(spec$urls)
  writeLines(
    c("sample\tpop", paste(sample_id, "A", sep = "\t"), "s2\tB", "s3\tA"),
    paths[["panel"]]
  )
  writeLines(
    c(
      "Population Description\tPopulation Code\tSuper Population",
      paste("Beta", group, "Y", sep = "\t"),
      "Alpha\tA\tZ",
      "Total\t\t",
      "\t\t"
    ),
    paths[["populations"]]
  )

  # Off-by-one sampling or filtering before counting lines picks the filler.
  lines <- rep("1\t9\t.\tA\tG\t.\t.\t.\tGT\t0/0\t0/0\t0/0", 5001L)
  lines[1:2] <- c(
    "##fileformat=VCFv4.1",
    "#CHROM\tPOS\tID\tREF\tALT\tQUAL\tFILTER\tINFO\tFORMAT\ts3\ts1\ts2"
  )
  lines[1000] <- paste0("1\t10\t.\tT\tC\t.\t.\t.\tGT\t0/0\t", gt, "\t1/1")
  lines[2000] <- "X\t12\t.\tT\tC\t.\t.\t.\tGT\t0/0\t0/0\t1/1"
  lines[3000] <- "2\t13\t.\tA\tCG\t.\t.\t.\tGT\t0/0\t0/0\t1/1"
  lines[4000] <- "2\t14\t.\tT\tA\t.\tLowQual\t.\tGT\t0/0\t0/0\t1/1"
  lines[5000] <- "22\t15\trs5\tT\tG\t.\tPASS\t.\tGT\t1/0\t0/1\t./."
  con <- gzfile(paths[["vcf"]], "wt")
  writeLines(lines, con)
  close(con)
  spec$urls[] <- paste0("file://", normalizePath(paths, winslash = "/"))
  if ("sha256sum" %in% getNamespaceExports("tools")) {
    sha256sum <- getExportedValue("tools", "sha256sum")
    spec$hashes[] <- sha256sum(paths)
  }
  spec
}

test_that("1000 Genomes retains integer missing calls and matches labels by ID", {
  root <- tempfile()
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  spec <- genomes_fixture(root)
  local_mocked_bindings(genomes_spec = function() spec, .package = "snedata")
  expect_silent(x <- download_1000_genomes(as = "list"))
  expected <- cbind(
    chr1_10 = c(0L, NA_integer_, 2L),
    chr22_15 = c(1L, 1L, NA_integer_)
  )
  expect_identical(x$data, expected)
  expect_identical(x$meta$id, c("s3", "s1", "s2"))
  expect_identical(x$meta$population, factor(c("A", "A", "B")))
  expect_identical(x$meta$population_name, c("Alpha", "Alpha", "Beta"))
  expect_identical(x$meta$superpopulation, factor(c("Z", "Z", "Y")))
  expect_identical(download_1000_genomes(), data.frame(expected, x$meta))
  if ("sha256sum" %in% getNamespaceExports("tools")) {
    writeLines("changed", file.path(root, basename(spec$urls[["panel"]])))
    expect_error(download_1000_genomes(), "panel failed SHA-256 verification")
  }
})

test_that("1000 Genomes rejects invalid calls and unmatched labels", {
  root <- tempfile()
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  load_fixture <- function(...) {
    spec <- genomes_fixture(root, ...)
    with_mocked_bindings(
      download_1000_genomes(),
      genomes_spec = function() spec,
      .package = "snedata"
    )
  }
  expect_error(load_fixture(gt = "0/2"), "Invalid 1000 Genomes genotype")
  expect_error(load_fixture(gt = "0/1\t0/0"), "genotype dimensions")
  expect_error(load_fixture(sample_id = "s4"), "panel does not match")
  expect_error(load_fixture(group = "C"), "population codes")
})

test_that("1000 Genomes cleans up an interrupted download", {
  partial <- NULL
  local_mocked_bindings(
    download_asset = function(url, destfile, ...) {
      partial <<- destfile
      writeLines("partial", destfile)
      stop("interrupted")
    },
    .package = "snedata"
  )
  expect_error(download_1000_genomes(), "interrupted")
  expect_false(dir.exists(dirname(partial)))
})
