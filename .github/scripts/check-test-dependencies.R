mode <- match.arg(commandArgs(trailingOnly = TRUE), c("full", "minimal"))
if (!requireNamespace("testthat", quietly = TRUE)) {
  stop("testthat must be installed to run the package test suite")
}

optional <- c("colorspace", "png", "R.matlab", "rjson", "RnavGraphImageData")
installed <- vapply(optional, requireNamespace, logical(1), quietly = TRUE)
if (mode == "full" && !all(installed)) {
  stop(
    "Missing optional dependencies: ",
    paste(optional[!installed], collapse = ", ")
  )
}
if (mode == "minimal" && any(installed)) {
  stop(
    "Unexpected optional dependencies: ",
    paste(optional[installed], collapse = ", ")
  )
}
