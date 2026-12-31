# Download a subset of the 1000 Genomes Project

Get genotype counts for 3,450 samples at 868 genetic variants, along
with the population labels used in the 1000 Genomes Project.

## Usage

``` r
download_1000_genomes(
  as = c("data.frame", "list"),
  verbose = FALSE,
  timeout = 1800
)
```

## Arguments

- as:

  Return a data frame (the default) or a list.

- verbose:

  If `TRUE`, report download and processing progress.

- timeout:

  Minimum download timeout in seconds for each file. The default is 30
  minutes. A longer R timeout is preserved.

## Value

A data frame with one row per sample in source order. The first 868
columns are integer genotype counts, named by chromosome and position on
the b37 reference genome (e.g. `chr1_4724013`). Four sample columns
follow.

- `id` is the sample identifier.

- `population` is a factor with the 26 population codes.

- `population_name` gives the full population description.

- `superpopulation` is a factor with the five broader group codes.

With `as = "list"`, `data` is the integer genotype matrix and `meta` is
a data frame with the four matching sample columns.

## Details

This is the Affymetrix 6.0 subset used in the [dimensionality reduction
example](https://github.com/diazale/1KGP_dimred) by Diaz-Papkovich and
Gravel. The example takes every 1,000th line of the genotype file,
counting the header lines, then keeps single nucleotide variants on
chromosomes 1 to 22 with a filter of `PASS` or `.`.

Each entry counts the copies of the alternate allele (0, 1 or 2).
Missing genotypes are integer `NA` values. If your embedding method
needs complete data, choose how to handle them before fitting the map.
Some samples come from the same family, so close relatives can also be
close neighbors.

The download is about 747 MiB. The function reads the compressed file in
blocks and removes the temporary files when it finishes. On R 4.5 and
later it verifies the SHA-256 checksum of each download. Use
[`saveRDS()`](https://rdrr.io/r/base/readRDS.html) to keep the result
for another session.

## References

The 1000 Genomes Project Consortium (2015). [A global reference for
human genetic variation](https://doi.org/10.1038/nature15393). See the
[International Genome Sample
Resource](https://www.internationalgenome.org/) for [data use and
citation](https://www.internationalgenome.org/IGSR_disclaimer/).

Diaz-Papkovich, A., Anderson-Trocmé, L., Ben-Eghan, C. & Gravel, S.
(2019). [UMAP reveals cryptic population structure and phenotype
heterogeneity in large genomic
cohorts](https://doi.org/10.1371/journal.pgen.1008432).

## Examples

``` r
if (FALSE) { # \dontrun{
genomes <- download_1000_genomes(
  as = "list"
)
dim(genomes$data)
sum(is.na(genomes$data))
table(genomes$meta$superpopulation)
saveRDS(genomes, "genomes.rds")
} # }
```
