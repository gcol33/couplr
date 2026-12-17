## Release notes (2.1.1)

This is a new version of a package on CRAN (2.0.0, published 2026-11-26).
This version is submitted three weeks after 2.0.0 because the Journal of Statistical Software, which is
screening an article on couplr, requires the version under review to be
the one on CRAN before it sends the article to review; its editors asked
for the class changes below. Version 2.1.0 was not submitted to CRAN, so
this version also carries its changes. The main ones since 2.0.0:

* Each matching class has its own `tidy()` method, and `couplr_result` is
  documented as the virtual parent class of the four matching classes.
* `summary()` of `lap_solve_line_metric()` and `bottleneck_assignment()`
  results has a class named after the result it summarises.
* `cardinality_match()` takes `block_id` to restrict pairs to a group, and
  its moment search keeps to `time_limit`.
* Optimal matchings on costs of large magnitude receive an exact
  certificate, and a requested certificate that could not be given is
  reported as not given.
* Implicit mode stores a pair as a column index and a cost.

## R CMD check results

0 errors | 0 warnings | 1 note

The note is the incoming-feasibility one: "Number of updates in past 6
months: 8".

## Test environments

* win-builder: R-devel (2026-12-16 r91107 ucrt), check time 542 s: Status
  1 NOTE (as above), tests FAIL 0 | PASS 10285.
* win-builder: R 4.6.2, check time 479 s: Status 1 NOTE (as above), tests
  FAIL 0 | PASS 10285.
* local Windows 11, R 4.6.2, R CMD check --as-cran: Status OK.
* R-hub (2026-12-17, tag v2.1.1): clang-asan and clang-ubsan Status OK with
  no sanitizer reports; valgrind Status OK, 0 errors, no definitely or
  possibly lost memory; gcc-asan tests OK with no sanitizer reports (ggraph
  and tidygraph left out of that container, so the `algorithms` vignette
  code stopped there).

## Downstream dependencies

None.
