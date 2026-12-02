## Routes that restrict the candidate pairs before solving, against couplr's
## implicit and lazy modes: memory, time, and what the restriction costs.
##
## The problem is the one the memory and scaling stages measure: one-to-one
## Mahalanobis matching on eight covariates, treated:control = 1:2, every
## treated unit to be matched. optmatch, bigmatch, rcbalance and a SciPy
## k-nearest-controls graph each reduce the pairs to a sparse set first and
## solve over that set; couplr's implicit mode solves the complete problem over
## a set it grows until no omitted pair can improve the matching.
##
## Each arm uses its package as the package documents it:
##
##   optmatch_caliper_*  a caliper on the linear propensity score in pooled
##                       standard deviations, `match_on(glm, caliper = w)`,
##                       passed as `within` to the Mahalanobis `match_on()` and
##                       solved by `pairmatch()`. Widths 0.2 (?match_on,
##                       Rosenbaum and Rubin 1985), 1 (?caliper) and 2
##                       (?pairmatch, "Pair matching within a propensity score
##                       caliper").
##   bigmatch            the examples of ?nfmatch: `optcal()` for the smallest
##                       caliper on the propensity score that admits a complete
##                       matching, `optconstant()` for the smallest number of
##                       nearest neighbours within it, then `nfmatch()`.
##   rcbalance           `build.dist.struct()` with its default propensity
##                       caliper of 0.2, then `rcbalance()`.
##   rcbalance_exclude   the same with `exclude.treated = TRUE`, which
##                       ?rcbalance documents for the case that not every
##                       treated unit can be matched.
##   scipy_knn           `min_weight_full_bipartite_matching()` on the graph of
##                       each treated unit's k nearest controls. SciPy states no
##                       rule for k; it is the width couplr's implicit mode
##                       seeds its own graph with, so the arm is that graph
##                       solved once and not grown.
##
## Every cell is one fresh process, measured as the memory stage measures it.
## Recorded for each: the peak over a process that loaded the same packages,
## the time from the data frame to the matching, the pairs the arm stored,
## whether every treated unit was matched, and the matching's total distance.
## That total is computed here, by one function, on unrounded Mahalanobis
## distances, whatever distance the arm minimised; its excess is over the total
## of couplr's implicit mode, which carries the certificate. An arm that fails
## or matches only some treated units is a row with that outcome.
##
## Reproducible via:  Rscript paper/bench/bench_sparse.R
##                    Rscript paper/bench/bench_sparse.R --quick
##                    Rscript paper/bench/bench_sparse.R --sizes=2000,5000 --instances=1 --reps=1
##
## Rows accumulate in results/sparse-runs.csv and a cell already in it is
## skipped, so a stopped run resumes where it ended.

bench_dir <- local({
  f <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (!length(f)) stop("Run this script with Rscript.", call. = FALSE)
  dirname(normalizePath(sub("^--file=", "", f[1]), winslash = "/"))
})
source(file.path(bench_dir, "bench_setup.R"))
source(file.path(bench_dir, "bench_common.R"))

argv  <- commandArgs(TRUE)
QUICK <- any(argv == "--quick")

## ---- the R arms -------------------------------------------------------------
## Lazy mode computes a distance when the solver asks for it and stores no pair.
couplr_arm <- function(mode) function(prob, rec) {
  d <- prob$d
  m <- couplr_workflow(d, mode)
  rec$candidate_pairs <- if (is.null(m$search)) 0 else m$search$candidate_edges
  rec$reported_total <- sum(m$pairs$distance)
  rec$certified <- if (is.null(m$certificate)) NA else
    isTRUE(m$certificate$certified_optimal)
  data.frame(treated_row = match(m$pairs$left_id, d$id),
             control_row = match(m$pairs$right_id, d$id))
}

stored_pairs <- function(dist) {
  if (inherits(dist, "InfinitySparseMatrix")) length(dist@.Data) else
    sum(is.finite(dist))
}

optmatch_arm <- function(width) function(prob, rec) {
  d <- prob$d
  rec$parameter <- sprintf("caliper = %g pooled SD of the linear propensity score", width)
  ## optmatch reads the model's data back through the formula's environment.
  model <- form
  environment(model) <- environment()
  score <- stats::glm(model, data = d, family = stats::binomial)
  within <- optmatch::match_on(score, caliper = width, data = d)
  dist <- optmatch::match_on(form, data = d, within = within)
  rec$candidate_pairs <- stored_pairs(dist)
  pm <- optmatch::pairmatch(dist, data = d)
  strata_pairs(as.character(pm[rownames(d)]), d$treat)
}

bigmatch_arm <- function(prob, rec) {
  d <- prob$d
  p <- stats::fitted(stats::glm(form, data = d, family = stats::binomial))
  caliper <- bigmatch::optcal(z = d$treat, p = p, rank = FALSE)$caliper
  constant <- bigmatch::optconstant(z = d$treat, p = p, caliper = caliper,
                                    rank = FALSE)$constant
  rec$parameter <- sprintf("caliper = %g on the propensity score; constant = %g",
                           caliper, constant)
  m <- bigmatch::nfmatch(z = d$treat, p = p, X = prob$X, dat = d,
                         caliper = caliper, constant = constant, rank = FALSE)
  if (!is.list(m)) return(NULL)
  rec$candidate_pairs <- m$edgenum
  strata <- rep(NA_character_, nrow(d))
  strata[match(m$data$id, d$id)] <- as.character(m$data$mset)
  strata_pairs(strata, d$treat)
}

rcbalance_arm <- function(exclude_treated) function(prob, rec) {
  d <- prob$d
  rec$parameter <- "caliper = 0.2 (default of build.dist.struct)"
  ds <- rcbalance::build.dist.struct(z = d$treat, X = d[covars])
  rec$candidate_pairs <- sum(lengths(ds))
  m <- rcbalance::rcbalance(ds, exclude.treated = exclude_treated)
  data.frame(
    treated_row = which(d$treat == 1)[as.integer(rownames(m$matches))],
    control_row = which(d$treat == 0)[as.integer(m$matches[, 1])])
}

## ---- the SciPy arm ----------------------------------------------------------
## Its process is Python, so the memory read is Python's. The parent writes the
## covariates, treated rows first, and the script does the rest: the pooled
## covariance, the k nearest controls of every treated unit in the whitened
## coordinates, and the matching. When the graph has no complete matching the
## script says so and returns a largest one.
scipy_script <- local({
  path <- NULL
  function() {
    if (!is.null(path)) return(path)
    path <<- tempfile(fileext = ".py")
    writeLines(c(
      "import csv, sys, time",
      "import numpy as np",
      "from scipy.sparse import csr_matrix",
      "from scipy.sparse.csgraph import (maximum_bipartite_matching,",
      "                                  min_weight_full_bipartite_matching)",
      "from scipy.spatial import cKDTree",
      "",
      "def self_peak_mb():",
      "    if sys.platform != 'win32':",
      "        return float('nan')",
      "    import ctypes",
      "    from ctypes import wintypes",
      "    class Counters(ctypes.Structure):",
      "        _fields_ = [('cb', wintypes.DWORD), ('faults', wintypes.DWORD)] + [",
      "            (name, ctypes.c_size_t) for name in (",
      "                'peak_wset', 'wset', 'peak_paged', 'paged', 'peak_nonpaged',",
      "                'nonpaged', 'pagefile', 'peak_pagefile')]",
      "    counters = Counters()",
      "    counters.cb = ctypes.sizeof(Counters)",
      "    kernel = ctypes.WinDLL('kernel32')",
      "    kernel.GetCurrentProcess.restype = wintypes.HANDLE",
      "    psapi = ctypes.WinDLL('psapi')",
      "    psapi.GetProcessMemoryInfo.argtypes = [",
      "        wintypes.HANDLE, ctypes.POINTER(Counters), wintypes.DWORD]",
      "    psapi.GetProcessMemoryInfo(kernel.GetCurrentProcess(),",
      "                               ctypes.byref(counters), counters.cb)",
      "    return counters.peak_wset / 1e6",
      "",
      "def write_row(out, row):",
      "    row['self_peak_mb'] = round(self_peak_mb(), 1)",
      "    with open(out, 'w', newline='') as handle:",
      "        writer = csv.DictWriter(handle, fieldnames=list(row))",
      "        writer.writeheader()",
      "        writer.writerow(row)",
      "",
      "mode, out = sys.argv[1], sys.argv[2]",
      "if mode == 'baseline':",
      "    write_row(out, {'elapsed_s': 0.0, 'status': 'ok', 'note': ''})",
      "    sys.exit(0)",
      "",
      "result, xfile = sys.argv[3], sys.argv[4]",
      "n, p, n_t, k = (int(a) for a in sys.argv[5:9])",
      "X = np.fromfile(xfile, dtype='<f8').reshape((p, n)).T",
      "treated, control = X[:n_t], X[n_t:]",
      "n_c = n - n_t",
      "",
      "start = time.perf_counter()",
      "pooled = ((n_t - 1) * np.cov(treated, rowvar=False) +",
      "          (n_c - 1) * np.cov(control, rowvar=False)) / (n - 2)",
      "root = np.linalg.cholesky(np.linalg.inv(pooled))",
      "dist, col = cKDTree(control @ root).query(treated @ root, k=k)",
      "row = np.repeat(np.arange(n_t), k)",
      "graph = csr_matrix((dist.ravel(), (row, col.ravel())), shape=(n_t, n_c))",
      "note = ''",
      "try:",
      "    matched_t, matched_c = min_weight_full_bipartite_matching(graph)",
      "except ValueError as err:",
      "    note = str(err)",
      "    perm = maximum_bipartite_matching(graph, perm_type='column')",
      "    matched_t = np.flatnonzero(perm >= 0)",
      "    matched_c = perm[matched_t]",
      "elapsed = time.perf_counter() - start",
      "",
      "with open(result, 'w', newline='') as handle:",
      "    writer = csv.writer(handle)",
      "    writer.writerow(['treated', 'control'])",
      "    writer.writerows(zip((matched_t + 1).tolist(), (matched_c + 1).tolist()))",
      "write_row(out, {'elapsed_s': round(elapsed, 3), 'status': 'ok', 'note': note,",
      "                'candidate_pairs': int(graph.nnz),",
      "                'parameter': 'k = %d nearest controls' % k})"
    ), path)
    path
  }
})

scipy_missing <- local({
  checked <- FALSE; lacks <- NULL
  function() {
    if (!checked) {
      status <- tryCatch(
        suppressWarnings(system2(python_cmd(), c("-c", shQuote("import scipy")),
                                 stdout = FALSE, stderr = FALSE)),
        error = function(e) 1L)
      lacks <<- if (identical(status, 0L)) NULL else
        paste(python_cmd(), "with scipy")
      checked <<- TRUE
    }
    lacks
  }
})

scipy_launch <- function(cell, prob) {
  args <- c(shQuote(scipy_script()), "baseline", shQuote(cell$out))
  if (!is.null(prob)) {
    treated <- prob$d$treat == 1
    xfile <- file.path(tempdir(), sprintf("sparse-x-%d-%d.bin", prob$n_total,
                                          prob$seed))
    if (!file.exists(xfile)) {
      writeBin(as.vector(rbind(prob$X[treated, ], prob$X[!treated, ])), xfile,
               endian = "little")
    }
    args <- c(shQuote(scipy_script()), "match", shQuote(cell$out),
              shQuote(cell$result), shQuote(xfile), nrow(prob$X), ncol(prob$X),
              sum(treated), implicit_seed_width(sum(!treated)))
  }
  list(command = python_cmd(), args = args)
}

## ---- the study --------------------------------------------------------------
arms <- list(
  baseline_couplr    = list(needs = character(0)),
  baseline_optmatch  = list(needs = "optmatch"),
  baseline_bigmatch  = list(needs = c("optmatch", "bigmatch")),
  baseline_rcbalance = list(needs = "rcbalance"),
  baseline_scipy     = list(needs = character(0), launch = scipy_launch,
                            missing = scipy_missing),
  couplr_implicit = list(needs = character(0), baseline = "baseline_couplr",
                         run = couplr_arm("implicit")),
  couplr_lazy     = list(needs = character(0), baseline = "baseline_couplr",
                         run = couplr_arm("lazy")),
  optmatch_caliper_0.2 = list(needs = "optmatch", baseline = "baseline_optmatch",
                              run = optmatch_arm(0.2)),
  optmatch_caliper_1   = list(needs = "optmatch", baseline = "baseline_optmatch",
                              run = optmatch_arm(1)),
  optmatch_caliper_2   = list(needs = "optmatch", baseline = "baseline_optmatch",
                              run = optmatch_arm(2)),
  bigmatch  = list(needs = c("optmatch", "bigmatch"),
                   baseline = "baseline_bigmatch", run = bigmatch_arm),
  rcbalance = list(needs = "rcbalance", baseline = "baseline_rcbalance",
                   run = rcbalance_arm(FALSE)),
  rcbalance_exclude = list(needs = "rcbalance", baseline = "baseline_rcbalance",
                           run = rcbalance_arm(TRUE)),
  scipy_knn = list(needs = character(0), baseline = "baseline_scipy",
                   launch = scipy_launch, missing = scipy_missing)
)
REFERENCE <- "couplr_implicit"

if (any(argv == "--worker")) {
  options(optmatch_max_problem_size = Inf)
  cell_worker(arms, matching_problem, argv)
}

runs_csv <- file.path(results_dir, "sparse-runs.csv")
out_csv  <- file.path(results_dir, "sparse-results.csv")

grid <- data.frame(
  n_total   = c(2000L, 5000L, 10000L, 20000L, 50000L),
  instances = 3L,
  reps      = c(3L, 3L, 3L, 1L, 1L)
)
if (QUICK) {
  grid <- data.frame(n_total = c(600L, 1200L), instances = 2L, reps = 1L)
}
grid <- restrict_grid(grid, argv)
TIMEOUT_S <- 600

## The SciPy arm returns positions among the treated and among the controls;
## every other arm returns rows of the data.
score <- function(prob, result) {
  if (!is.null(result) && "treated" %in% names(result)) {
    result <- data.frame(
      treated_row = which(prob$d$treat == 1)[result$treated],
      control_row = which(prob$d$treat == 0)[result$control])
  }
  score_pairs(prob, result)
}

cat("couplr sparse-route benchmark: one process per cell\n")
cat("sizes: ", paste(grid$n_total, collapse = ", "), "\n\n", sep = "")

DERIVED <- c("baseline_arm", "baseline_mb", "over_baseline_mb", "optimum",
             "optimum_certified", "excess")
runs <- run_cell_study(file.path(bench_dir, "bench_sparse.R"), arms, grid,
                       runs_csv, matching_problem, score, TIMEOUT_S,
                       memory_budget_mb(), derived = DERIVED)

## ---- what the cells say -----------------------------------------------------
baseline_of <- unlist(lapply(arms, function(a) a$baseline))
runs <- add_baseline(runs, baseline_of)

## The optimum of an instance is the total of the certified arm on it, and an
## excess is stated for a matching of every treated unit only: a total over
## fewer pairs is not a total of the same problem.
ref <- runs[runs$arm == REFERENCE & runs$status == "ok" & runs$rep == 1, ]
at <- match(paste(runs$n_total, runs$instance), paste(ref$n_total, ref$instance))
runs$optimum <- ref$total_distance[at]
runs$optimum_certified <- ref$certified[at]
runs$excess <- ifelse(runs$complete %in% TRUE, runs$total_distance - runs$optimum,
                      NA_real_)
write.csv(runs, runs_csv, row.names = FALSE)

per_instance <- cell_instances(runs)
summ <- summarise_cells(per_instance, function(g) {
  if (!nrow(g)) {
    return(list(candidate_pairs = NA_real_, candidate_pct = NA_real_,
                complete = 0L, matched_pct_min = NA_real_, optimal = 0L,
                excess_median = NA_real_, excess_max = NA_real_,
                excess_pct_max = NA_real_))
  }
  excess <- g$excess[!is.na(g$excess)]
  list(
    candidate_pairs = stats::median(g$candidate_pairs),
    candidate_pct = round(100 * stats::median(g$candidate_pairs / g$possible_pairs), 4),
    complete = sum(g$complete %in% TRUE),
    matched_pct_min = round(100 * min(g$n_matched / g$n_treated), 2),
    optimal = sum(abs(g$excess) <= 1e-9 * g$optimum, na.rm = TRUE),
    excess_median = if (length(excess)) stats::median(excess) else NA_real_,
    excess_max = if (length(excess)) max(excess) else NA_real_,
    excess_pct_max = if (length(excess)) {
      round(100 * max(g$excess / g$optimum, na.rm = TRUE), 4)
    } else NA_real_)
})
write.csv(summ, out_csv, row.names = FALSE)

cat("\n--- resources ---\n")
print(summ[, c("n_total", "arm", "instances", "median_s",
               "median_over_baseline_mb", "candidate_pairs", "candidate_pct",
               "status")], row.names = FALSE)
cat("\n--- what the restriction cost ---\n")
print(summ[, c("n_total", "arm", "instances", "complete", "matched_pct_min",
               "optimal", "excess_max", "excess_pct_max")], row.names = FALSE)
cat("\nWrote", runs_csv, "and", out_csv, "\n")
quit(save = "no", status = 0L)
