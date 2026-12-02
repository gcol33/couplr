## Full matching: couplr::full_match() against optmatch::fullmatch(), in time,
## memory and total distance.
##
## The problem is the scaling stages' data, matched in full: every treated and
## every control unit is placed in a group of one unit of one side with one or
## more of the other, with no bound on the group sizes and no caliper, and the
## total Mahalanobis distance between the treated and control units sharing a
## group is minimised (Hansen and Klopfer 2006). `full_match()` at its default
## `min_controls = 1` and `fullmatch()` at its defaults state this problem, and
## both build the distance as the Mahalanobis distance in the pooled
## within-group covariance.
##
## Every cell is one fresh process, measured as the memory stage measures it.
## The groups each arm returns are scored here, by one function, on unrounded
## Mahalanobis distances; the excess is over the total of couplr's implicit
## mode on the same instance.
##
## Reproducible via:  Rscript paper/bench/bench_fullmatch.R
##                    Rscript paper/bench/bench_fullmatch.R --quick
##                    Rscript paper/bench/bench_fullmatch.R --sizes=2000,5000 --instances=1 --reps=1
##
## Rows accumulate in results/fullmatch-runs.csv and a cell already in it is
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

couplr_arm <- function(mode) function(prob, rec) {
  d <- prob$d
  m <- full_match(d[d$treat == 1, ], d[d$treat == 0, ], vars = covars,
                  distance = "mahalanobis", memory_mode = mode)
  rec$solver_status <- m$status
  rec$certified <- if (is.null(m$certificate)) NA else
    isTRUE(m$certificate$certified_optimal)
  rec$candidate_pairs <- if (is.null(m$search)) NA_real_ else
    m$search$candidate_edges
  data.frame(row = match(m$groups$id, d$id), group = m$groups$group_id)
}

optmatch_arm <- function(prob, rec) {
  d <- prob$d
  m <- optmatch::fullmatch(form, data = d)
  placed <- !is.na(m)
  data.frame(row = match(names(m)[placed], rownames(d)),
             group = as.integer(m)[placed])
}

arms <- list(
  baseline_couplr   = list(needs = character(0)),
  baseline_optmatch = list(needs = "optmatch"),
  couplr_implicit = list(needs = character(0), baseline = "baseline_couplr",
                         run = couplr_arm("implicit")),
  couplr_dense    = list(needs = character(0), baseline = "baseline_couplr",
                         run = couplr_arm("dense")),
  optmatch        = list(needs = "optmatch", baseline = "baseline_optmatch",
                         run = optmatch_arm)
)
REFERENCE <- "couplr_implicit"

if (any(argv == "--worker")) {
  options(optmatch_max_problem_size = Inf)
  cell_worker(arms, matching_problem, argv)
}

runs_csv <- file.path(results_dir, "fullmatch-runs.csv")
out_csv  <- file.path(results_dir, "fullmatch-results.csv")

grid <- data.frame(
  n_total   = c(500L, 2000L, 5000L, 10000L, 20000L),
  instances = 3L,
  reps      = c(3L, 3L, 3L, 1L, 1L)
)
if (QUICK) {
  grid <- data.frame(n_total = c(300L, 600L), instances = 2L, reps = 1L)
}
grid <- restrict_grid(grid, argv)
TIMEOUT_S <- 600

cat("couplr full-matching benchmark: one process per cell\n")
cat("sizes: ", paste(grid$n_total, collapse = ", "), "\n\n", sep = "")

DERIVED <- c("baseline_arm", "baseline_mb", "over_baseline_mb", "reference",
             "reference_certified", "excess")
runs <- run_cell_study(file.path(bench_dir, "bench_fullmatch.R"), arms, grid,
                       runs_csv, matching_problem, score_groups, TIMEOUT_S,
                       memory_budget_mb(), derived = DERIVED)

## ---- what the cells say -----------------------------------------------------
runs <- add_baseline(runs, unlist(lapply(arms, function(a) a$baseline)))

ref <- runs[runs$arm == REFERENCE & runs$status == "ok" & runs$rep == 1, ]
at <- match(paste(runs$n_total, runs$instance), paste(ref$n_total, ref$instance))
runs$reference <- ref$total_distance[at]
runs$reference_certified <- ref$certified[at]
runs$excess <- ifelse(runs$complete %in% TRUE,
                      runs$total_distance - runs$reference, NA_real_)
write.csv(runs, runs_csv, row.names = FALSE)

summ <- summarise_cells(cell_instances(runs), function(g) {
  excess <- g$excess[!is.na(g$excess)]
  list(
    complete = sum(g$complete %in% TRUE),
    total_distance_median = if (nrow(g)) stats::median(g$total_distance) else NA_real_,
    excess_median = if (length(excess)) stats::median(excess) else NA_real_,
    excess_max = if (length(excess)) max(excess) else NA_real_,
    excess_pct_max = if (length(excess)) {
      round(100 * max(g$excess / g$reference, na.rm = TRUE), 4)
    } else NA_real_)
})
write.csv(summ, out_csv, row.names = FALSE)

cat("\n--- full matching, by arm and size ---\n")
print(summ, row.names = FALSE)
cat("\nWrote", runs_csv, "and", out_csv, "\n")
quit(save = "no", status = 0L)
