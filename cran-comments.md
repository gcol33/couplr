## Release notes (2.1.2)

This version replaces the submission of 2.1.1 (2026-12-17), which is
still pending manual inspection. Since that submission I found that
`cardinality_match()` could stop inside a branch-and-bound node when it
reached `node_limit` and then report a weaker bound than the search had
reached; 2.1.2 finishes the node in progress (8 lines in
`src/select/select_bb.h`). Nothing else changed since 2.1.1. As explained
for 2.1.1, the Journal of Statistical Software requires the version under
review to be the one on CRAN, so I would like the article to describe the
corrected version.

The notes for 2.1.1 follow.

### Release notes (2.1.1)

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

* win-builder: R-devel (2026-12-17 r91109 ucrt), check time 330 s: Status
  1 NOTE (as above), tests FAIL 0 | PASS 10285.
* win-builder: R 4.6.2, check time 317 s: Status 1 NOTE (as above), tests
  FAIL 0 | PASS 10285.
* R-hub (2026-12-17, 2.1.1, whose code differs only in
  `src/select/select_bb.h`): clang-asan and clang-ubsan Status OK with no
  sanitizer reports; valgrind Status OK, 0 errors, no definitely or possibly
  lost memory; gcc-asan tests OK with no sanitizer reports.

## Downstream dependencies

None.
