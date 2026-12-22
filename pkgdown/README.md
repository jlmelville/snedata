# Maintaining the website

To regenerate the six plots in the package README, run
`Rscript --vanilla pkgdown/plot-datasets.R` from the package root with
`pkgload` and `ragg` installed.

Build the site locally from the package root:

```r
pkgdown::build_site()
```

The site is written to `docs/`. To serve the existing output locally, install
the optional `nanonext` package and run `pkgdown::preview_site()`. Stop the
server with `pkgdown::stop_preview()`.

The site uses pkgdown's release mode, with one set of pages at the site
root. Pushes to `master` and published GitHub releases both update it.
CI builds the site with read-only permissions, then publishes the build
artifact to the `gh-pages` branch.
