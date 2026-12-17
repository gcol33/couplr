## Paths and the couplr build every benchmark script uses.
##
## A script sets `bench_dir` to its own directory and sources this file.
## Results go to results/ beside the scripts, or to the directory named by the
## environment variable COUPLR_BENCH_RESULTS. When the scripts sit inside the
## couplr source tree (two levels up holds couplr's DESCRIPTION), they time
## that tree, compiled with optimisation; anywhere else, for instance in an
## unpacked replication archive, they time the installed package.

results_dir <- normalizePath(
  Sys.getenv("COUPLR_BENCH_RESULTS", file.path(bench_dir, "results")),
  winslash = "/", mustWork = FALSE)
dir.create(results_dir, recursive = TRUE, showWarnings = FALSE)

repo_root <- local({
  root <- normalizePath(file.path(bench_dir, "..", ".."), winslash = "/",
                        mustWork = FALSE)
  desc <- file.path(root, "DESCRIPTION")
  if (file.exists(desc) && any(readLines(desc, warn = FALSE) == "Package: couplr")) {
    root
  } else {
    NA_character_
  }
})

## Each stage runs at one of two sizes: the full study the article reports, or
## a reduced study that runs every stage at sizes a laptop finishes in about an
## hour. The environment variable COUPLR_BENCH_REDUCED, which
## `run_benchmarks.R --reduced` sets, or `--quick` on a single stage's command
## line selects the reduced study.
bench_reduced <- function() {
  nzchar(Sys.getenv("COUPLR_BENCH_REDUCED")) ||
    any(commandArgs(TRUE) == "--quick")
}

## pkgbuild's default profile compiles the package at -O0, which would time an
## unoptimised couplr against optimised installs of the comparison packages.
options(pkg.build_extra_flags = FALSE)

load_couplr <- function() {
  if (is.na(repo_root)) {
    if (!requireNamespace("couplr", quietly = TRUE)) {
      stop("These benchmarks need the couplr package: R CMD INSTALL the ",
           "couplr tarball, or install.packages(\"couplr\").", call. = FALSE)
    }
    suppressPackageStartupMessages(library(couplr))
  } else {
    pkgload::load_all(repo_root, quiet = TRUE)
  }
  invisible(NULL)
}
