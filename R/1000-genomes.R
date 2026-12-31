#' Download a subset of the 1000 Genomes Project
#'
#' Get genotype counts for 3,450 samples at 868 genetic variants, along
#' with the population labels used in the 1000 Genomes Project.
#'
#' This is the Affymetrix 6.0 subset used in the
#' [dimensionality reduction example](https://github.com/diazale/1KGP_dimred)
#' by Diaz-Papkovich and Gravel. The example takes every 1,000th line of
#' the genotype file, counting the header lines, then keeps single nucleotide
#' variants on chromosomes 1 to 22 with a filter of `PASS` or `.`.
#'
#' Each entry counts the copies of the alternate allele (0, 1 or 2).
#' Missing genotypes are integer `NA` values. If your embedding method
#' needs complete data, choose how to handle them before fitting the map.
#' Some samples come from the same family, so close relatives can also be
#' close neighbors.
#'
#' The download is about 747 MiB. The function reads the compressed file in
#' blocks and removes the temporary files when it finishes. On R 4.5 and
#' later it verifies the SHA-256 checksum of each download. Use [saveRDS()]
#' to keep the result for another session.
#'
#' @param as Return a data frame (the default) or a list.
#' @param verbose If `TRUE`, report download and processing progress.
#' @param timeout Minimum download timeout in seconds for each file.
#'   The default is 30 minutes. A longer R timeout is preserved.
#' @return A data frame with one row per sample in source order. The first
#'   868 columns are integer genotype counts, named by chromosome and
#'   position on the b37 reference genome (e.g. `chr1_4724013`).
#'   Four sample columns follow.
#'
#'   * `id` is the sample identifier.
#'   * `population` is a factor with the 26 population codes.
#'   * `population_name` gives the full population description.
#'   * `superpopulation` is a factor with the five broader group codes.
#'
#'   With `as = "list"`, `data` is the integer genotype matrix and `meta`
#'   is a data frame with the four matching sample columns.
#' @references
#' The 1000 Genomes Project Consortium (2015).
#' [A global reference for human genetic variation](https://doi.org/10.1038/nature15393).
#' See the [International Genome Sample Resource](https://www.internationalgenome.org/)
#' for [data use and citation](https://www.internationalgenome.org/IGSR_disclaimer/).
#'
#' Diaz-Papkovich, A., Anderson-Trocmé, L., Ben-Eghan, C. & Gravel, S. (2019).
#' [UMAP reveals cryptic population structure and phenotype heterogeneity in large genomic cohorts](https://doi.org/10.1371/journal.pgen.1008432).
#' @examples
#' \dontrun{
#' genomes <- download_1000_genomes(
#'   as = "list"
#' )
#' dim(genomes$data)
#' sum(is.na(genomes$data))
#' table(genomes$meta$superpopulation)
#' saveRDS(genomes, "genomes.rds")
#' }
#' @export
download_1000_genomes <- function(
  as = c("data.frame", "list"),
  verbose = FALSE,
  timeout = 1800
) {
  as <- match.arg(as)
  spec <- genomes_spec()
  workdir <- tempfile("1000-genomes-")
  if (!dir.create(workdir)) {
    stop("Cannot create work directory: ", workdir, call. = FALSE)
  }
  on.exit(cleanup_owned_path(workdir, verbose, recursive = TRUE), add = TRUE)
  files <- download_genomes_files(spec, workdir, verbose, timeout)
  if (verbose) {
    message("Reading 1000 Genomes genotypes")
  }
  x <- read_genomes_vcf(files[["vcf"]], spec)
  meta <- genomes_metadata(x$ids, files[["panel"]], files[["populations"]])
  if (as == "list") {
    return(list(data = x$data, meta = meta))
  }
  data.frame(x$data, meta, check.names = FALSE)
}

genomes_spec <- function() {
  archive <- "https://ftp.1000genomes.ebi.ac.uk/vol1/ftp"
  chip <- "release/20130502/supporting/hd_genotype_chip"
  urls <- c(
    panel = paste(archive, chip, "affy_samples.20141118.panel", sep = "/"),
    populations = paste0(archive, "/phase3/20131219.populations.tsv"),
    vcf = paste(
      "https://1000genomes.s3.amazonaws.com",
      chip,
      "ALL.wgs.nhgri_coriell_affy_6.20140825.genotypes_has_ped.vcf.gz",
      sep = "/"
    )
  )
  hashes <- c(
    panel = "bd7776dc66af5282c85a3d17269cd08df473874d24ca29b991fe20ad550dafde",
    populations = "420932693a5997e1d47f634b93eab861b87d5e5d23ac141e75163426f8076aaa",
    vcf = "83feb8df086b06351aa004754e26b5cbe227a22e6470d0f1cd93ca8de8e07d3e"
  )
  list(urls = urls, hashes = hashes, samples = 3450L, variants = 868L)
}

download_genomes_files <- function(spec, workdir, verbose, timeout) {
  paths <- file.path(workdir, basename(spec$urls))
  names(paths) <- names(spec$urls)
  for (asset in names(paths)) {
    path <- paths[[asset]]
    download_asset(
      spec$urls[[asset]],
      path,
      verbose = verbose,
      timeout = timeout
    )
    verify_sha256(path, spec$hashes[[asset]], basename(path))
  }
  paths
}

read_genomes_vcf <- function(path, spec) {
  con <- gzfile(path, "rt")
  on.exit(close(con), add = TRUE)
  # The demo counts physical lines, including the header, before filtering.
  stride <- 1000L
  block <- readLines(con, n = stride)
  header <- grep("^#CHROM\t", block, value = TRUE)
  if (length(header) != 1L) {
    stop("Missing or ambiguous 1000 Genomes VCF header", call. = FALSE)
  }
  ids <- strsplit(header, "\t", fixed = TRUE)[[1L]][-(1:9)]
  if (length(ids) != spec$samples || anyDuplicated(ids) || any(!nzchar(ids))) {
    stop("Invalid 1000 Genomes sample IDs", call. = FALSE)
  }

  selected <- character()
  while (length(block) == stride) {
    selected <- c(selected, block[[stride]])
    block <- readLines(con, n = stride)
  }
  rows <- strsplit(selected, "\t", fixed = TRUE)
  autosomes <- as.character(1:22)
  bases <- c("A", "C", "G", "T")
  keep <- vapply(
    rows,
    function(row) {
      row[1] %in%
        autosomes &&
        row[4] %in% bases &&
        row[5] %in% bases &&
        row[7] %in% c("PASS", ".")
    },
    logical(1)
  )
  rows <- rows[keep]
  if (
    length(rows) != spec$variants || any(lengths(rows) != 9L + spec$samples)
  ) {
    stop("Unexpected 1000 Genomes genotype dimensions", call. = FALSE)
  }

  calls <- c(
    "0/0" = 0L,
    "0/1" = 1L,
    "1/0" = 1L,
    "1/1" = 2L,
    "./." = NA_integer_
  )
  data <- vapply(
    rows,
    function(row) {
      gt <- match(row[-(1:9)], names(calls))
      if (row[9] != "GT" || anyNA(gt)) {
        stop("Invalid 1000 Genomes genotype", call. = FALSE)
      }
      unname(calls[gt])
    },
    integer(spec$samples)
  )
  colnames(data) <- vapply(
    rows,
    function(row) {
      paste0("chr", row[1], "_", row[2])
    },
    character(1)
  )
  list(data = data, ids = ids)
}

genomes_metadata <- function(ids, panel_path, populations_path) {
  panel <- utils::read.delim(panel_path, colClasses = "character")
  populations <- utils::read.delim(
    populations_path,
    colClasses = "character",
    quote = ""
  )
  if (anyDuplicated(panel$sample) || !setequal(ids, panel$sample)) {
    stop("1000 Genomes panel does not match the VCF samples", call. = FALSE)
  }
  codes <- panel$pop[match(ids, panel$sample)]
  # The population table ends with a total and blank rows.
  key <- populations$Population.Code
  rows <- match(codes, key)
  if (
    anyNA(codes) ||
      any(!nzchar(codes)) ||
      anyNA(rows) ||
      anyDuplicated(key[nzchar(key)])
  ) {
    stop("Invalid 1000 Genomes population codes", call. = FALSE)
  }
  labels <- populations[rows, c("Population.Description", "Super.Population")]
  if (anyNA(labels) || any(labels == "")) {
    stop("Missing 1000 Genomes population labels", call. = FALSE)
  }
  data.frame(
    id = ids,
    population = factor(codes),
    population_name = labels$Population.Description,
    superpopulation = factor(labels$Super.Population),
    stringsAsFactors = FALSE
  )
}
