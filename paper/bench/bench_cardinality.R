## Cardinality matching: couplr vs designmatch and rcbalance across problem
## size, on three designs. Single core, per-run timeout.
##
##   moments    the largest number of treated-control pairs whose covariate
##              means differ by at most 0.05 pooled standard deviations on each
##              of the eight covariates; equal group sizes.
##   fine       the largest number of pairs with exact fine balance on one
##              nominal covariate of 20 categories; equal group sizes.
##   fine_full  fine balance on a nominal covariate of four categories with
##              twice as many controls as treated units, where every treated
##              unit can be kept; what is left to decide is the pairing of
##              least total Mahalanobis distance under fine balance.
##
## With twice as many controls as treated units the moment constraints do not
## bind: controls alone can be chosen to balance the treated, and every treated
## unit is kept. Equal groups make the first two designs ones where balance
## costs pairs. The third is the design on which cardinality matching and
## rcbalance's minimum-distance matching with fine balance state one problem.
##
## designmatch::cardmatch() solves a design as an integer program with one
## variable per unit, through HiGHS, an open-source solver; its arms are run
## with `approximate = 1`, its default, and with `approximate = 0`. It reports
## whether the solver proved the size optimal or stopped on the time limit as
## a message, which is read here. couplr::cardinality_match() reports, beside
## its sample, the largest size the constraints admit. It then goes on to the
## least total distance at that size, which cardmatch() does not ask for, so
## its time to prove the size (`size_seconds`) is recorded beside its total.
## rcbalance::rcbalance() is given the Mahalanobis distance matrix and the
## nominal covariate as its one level of fine balance.
##
## Each arm's sample is checked here, by the same functions: its size, its
## largest mean difference as a share of the tolerance, its departure from fine
## balance, and, where the arm returns a pairing, the pairing's total distance.
## Under fine balance alone the largest sample is known in closed form, the sum
## over categories of the smaller group's count, and is recorded as
## `size_bound`.
##
## Resume-safe: the files are rewritten after each (n, instance, design).
##
## Reproducible via:  Rscript paper/bench/bench_cardinality.R
##                    Rscript paper/bench/bench_cardinality.R --quick
##                    Rscript paper/bench/bench_cardinality.R --designs=fine,fine_full --sizes=1000,2000

bench_dir <- local({
  f <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (!length(f)) stop("Run this script with Rscript.", call. = FALSE)
  dirname(normalizePath(sub("^--file=", "", f[1]), winslash = "/"))
})
source(file.path(bench_dir, "bench_setup.R"))

for (p in c("designmatch", "highs", "RhpcBLASctl")) {
  if (!requireNamespace(p, quietly = TRUE)) {
    stop("This benchmark needs the ", p, " package: install.packages(\"", p,
         "\")", call. = FALSE)
  }
}
suppressPackageStartupMessages({
  library(designmatch)
  library(RhpcBLASctl)
  load_couplr()
})

blas_set_num_threads(1)
omp_set_num_threads(1)
Sys.setenv(OMP_NUM_THREADS = "1", OPENBLAS_NUM_THREADS = "1",
           MKL_NUM_THREADS = "1", VECLIB_MAXIMUM_THREADS = "1")

out_csv    <- file.path(results_dir, "cardinality-results.csv")
runs_csv   <- file.path(results_dir, "cardinality-runs.csv")
values_csv <- file.path(results_dir, "cardinality-values.csv")

argv  <- commandArgs(TRUE)
QUICK <- any(argv == "--quick")

grid <- data.frame(
  n_total   = c(1000L, 2000L, 5000L, 10000L, 20000L),
  instances = 3L,
  reps      = 1L
)
if (QUICK) {
  grid <- data.frame(n_total = c(400L, 800L), instances = 2L, reps = 1L)
}
TIMEOUT_S  <- 600
## The solvers' own budgets, inside the run's: each stops and returns its best
## sample, and couplr its bound, before the run is killed.
SOLVER_S   <- if (QUICK) 20 else 300
STD_TOL    <- 0.05

source(file.path(bench_dir, "bench_common.R"))
grid <- restrict_grid(grid, argv)

## ---- the designs ------------------------------------------------------------
## `fine` names the nominal covariate a design balances; `cell4` crosses the two
## binary covariates and `cell20` crosses that with the fifths of the first
## continuous one.
designs <- list(
  moments   = list(treated_share = 1 / 2, fine = NULL),
  fine      = list(treated_share = 1 / 2, fine = "cell20"),
  fine_full = list(treated_share = 1 / 3, fine = "cell4")
)
## --designs=fine,fine_full runs those designs alone.
if (!is.na(arg_value(argv, "designs"))) {
  designs <- designs[strsplit(arg_value(argv, "designs"), ",", fixed = TRUE)[[1]]]
}

make_problem <- function(n_total, seed, design) {
  spec <- designs[[design]]
  prob <- matching_problem(n_total, seed, treated_share = spec$treated_share)
  d <- prob$d
  tr <- d$treat == 1
  pooled_sd <- sqrt((apply(prob$X[tr, ], 2, stats::var) +
                     apply(prob$X[!tr, ], 2, stats::var)) / 2)
  d$cell4 <- d$b1 + 2L * d$b2
  d$cell20 <- 5L * d$cell4 +
    findInterval(d$v1, stats::quantile(d$v1, (1:4) / 5))
  size_bound <- if (is.null(spec$fine)) NA_integer_ else {
    counts <- table(d[[spec$fine]], tr)
    sum(pmin(counts[, 1], counts[, 2]))
  }
  list(d = d, X = prob$X, tol = STD_TOL * pooled_sd, design = design,
       fine = spec$fine, size_bound = size_bound)
}

## What a sample amounts to under its design: its size; under moment balance,
## its largest mean difference as a share of the tolerance, at most 1 when
## every constraint holds; under fine balance, the number of units by which
## the category counts of the two groups differ, 0 when it holds; and for a
## pairing, row i of the one with row i of the other, its total Mahalanobis
## distance.
sample_value <- function(prob, treated_rows, control_rows, paired = FALSE,
                         extra = list()) {
  out <- list(n_pairs = length(treated_rows), max_ratio = NA_real_,
              fine_imbalance = NA_integer_, total = NA_real_)
  if (is.null(prob$fine)) {
    diff <- colMeans(prob$X[treated_rows, , drop = FALSE]) -
      colMeans(prob$X[control_rows, , drop = FALSE])
    out$max_ratio <- max(abs(diff) / prob$tol)
  } else {
    cell <- factor(prob$d[[prob$fine]])
    out$fine_imbalance <- sum(abs(table(cell[treated_rows]) -
                                  table(cell[control_rows])))
  }
  if (paired && length(treated_rows)) {
    out$total <- sum(pair_distances(
      prob$X, pooled_precision(prob$X, prob$d$treat == 1), treated_rows,
      control_rows))
  }
  c(out, extra)
}

## ---- the arms ---------------------------------------------------------------
couplr_arm <- function(prob) {
  d <- prob$d
  args <- list(d[d$treat == 1, ], d[d$treat == 0, ], vars = covars,
               time_limit = SOLVER_S, node_limit = Inf)
  if (is.null(prob$fine)) {
    args$moments <- lapply(covars, function(v) list(
      var = v, stat = "mean_diff", max = prob$tol[[v]], min = -prob$tol[[v]]))
  } else {
    args$fine <- prob$fine
    args$distance <- "mahalanobis"
  }
  m <- do.call(cardinality_match, args)
  g <- glance(m)
  sample_value(prob, match(m$pairs$left_id, d$id), match(m$pairs$right_id, d$id),
               paired = !is.null(prob$fine),
               extra = list(best_possible = g$best_possible,
                            certified = g$certified,
                            size_certified = g$size_certified,
                            proved_optimal = g$size_certified,
                            size_seconds = g$size_seconds))
}

## cardmatch() says how its solve ended in a message and nowhere in its value.
designmatch_arm <- function(approximate) function(prob) {
  d <- prob$d
  said <- character()
  args <- list(t_ind = d$treat,
               solver = list(name = "highs", approximate = approximate,
                             t_max = SOLVER_S))
  if (is.null(prob$fine)) {
    args$mom <- list(covs = prob$X, tols = prob$tol)
  } else {
    args$fine <- list(covs = cbind(d[[prob$fine]]))
  }
  m <- withCallingHandlers(do.call(cardmatch, args), message = function(msg) {
    said <<- c(said, conditionMessage(msg))
    invokeRestart("muffleMessage")
  })
  sample_value(prob, m$t_id, m$c_id, extra = list(
    proved_optimal = any(grepl("Optimal matches found", said, fixed = TRUE)) &&
      !any(grepl("Time limit reached", said, fixed = TRUE))))
}

rcbalance_arm <- function(prob) {
  d <- prob$d
  tr <- d[d$treat == 1, ]; ct <- d[d$treat == 0, ]
  cost <- compute_distances(tr, ct, vars = covars, distance = "mahalanobis",
                            memory_mode = "dense")$cost_matrix
  m <- rcbalance::rcbalance(cost, fb.list = list(prob$fine),
                            treated.info = tr, control.info = ct)
  sample_value(prob,
               which(d$treat == 1)[as.integer(rownames(m$matches))],
               which(d$treat == 0)[as.integer(m$matches[, 1])],
               paired = TRUE)
}

## The arms, by design. A package named by `needs` and not installed leaves the
## arm recorded as not installed.
arms <- list(
  couplr                      = list(design = "moments", run = couplr_arm),
  designmatch                 = list(design = "moments", run = designmatch_arm(1)),
  designmatch_exact           = list(design = "moments", run = designmatch_arm(0)),
  couplr_fine                 = list(design = "fine", run = couplr_arm),
  designmatch_fine            = list(design = "fine", run = designmatch_arm(1)),
  designmatch_fine_exact      = list(design = "fine", run = designmatch_arm(0)),
  couplr_fine_full            = list(design = "fine_full", run = couplr_arm),
  designmatch_fine_full_exact = list(design = "fine_full", run = designmatch_arm(0)),
  rcbalance_fine_full         = list(design = "fine_full", run = rcbalance_arm,
                                     needs = "rcbalance")
)

read_or_empty <- function(f) {
  if (file.exists(f)) read.csv(f, stringsAsFactors = FALSE) else data.frame()
}
runs   <- read_or_empty(runs_csv)
values <- read_or_empty(values_csv)

have_run <- function(n_total, pkg, instance) {
  nrow(runs) > 0 &&
    any(runs$n_total == n_total & runs$package == pkg &
          runs$instance == instance)
}

write_partial <- function() {
  write.csv(runs, runs_csv, row.names = FALSE)
  write.csv(values, values_csv, row.names = FALSE)
  summ <- summarise_runs(runs)
  summ <- summ[order(summ$n_total, summ$package), ]
  write.csv(summ, out_csv, row.names = FALSE)
  invisible(summ)
}

field <- function(v, name, missing) if (is.null(v[[name]])) missing else v[[name]]

for (i in seq_len(nrow(grid))) {
  n_total <- grid$n_total[i]
  cat(sprintf("\n=== n_total = %d, %d instance(s) x %d rep(s) ===\n",
              n_total, grid$instances[i], grid$reps[i]))
  flush.console()

  for (instance in seq_len(grid$instances[i])) {
    seed <- instance_seed(n_total, instance)
    for (design in names(designs)) {
      pkgs <- Filter(function(pkg) arms[[pkg]]$design == design &&
                       !have_run(n_total, pkg, instance), names(arms))
      if (!length(pkgs)) next
      prob <- make_problem(n_total, seed, design)

      ## An arm is recorded and not run when its package is not installed, or
      ## once it has exceeded the time limit at an earlier cell.
      absent <- vapply(pkgs, function(pkg) {
        lacks <- arm_missing(list(needs = arms[[pkg]]$needs %||% character(0)))
        if (!is.null(lacks)) return(paste("not installed:", lacks))
        late <- if (nrow(runs)) {
          runs$n_total[runs$package == pkg & runs$status == "timeout"]
        }
        if (length(late)) {
          return(sprintf("not run: exceeded the %d s limit at %d units",
                         as.integer(TIMEOUT_S), late[1]))
        }
        ""
      }, character(1))
      present <- pkgs[absent == ""]
      timed <- if (length(present)) {
        time_rounds(setNames(lapply(present, function(pkg) {
          fn <- arms[[pkg]]$run
          function() fn(prob)
        }), present), grid$reps[i], TIMEOUT_S)
      } else {
        list(runs = data.frame(), values = list())
      }

      for (pkg in pkgs) {
        tr <- if (pkg %in% present) timed$runs[timed$runs$arm == pkg, ] else
          data.frame(rep = 1L, seconds = NA_real_, status = absent[[pkg]])
        runs <- rbind(runs, data.frame(
          n_total = n_total, package = pkg, instance = instance, seed = seed,
          rep = tr$rep, seconds = round(tr$seconds, 4), status = tr$status,
          stringsAsFactors = FALSE
        ))
        v <- timed$values[[pkg]]
        values <- bind_fill(values, data.frame(
          n_total = n_total, package = pkg, instance = instance,
          design = design,
          n_pairs = field(v, "n_pairs", NA_integer_),
          max_ratio = field(v, "max_ratio", NA_real_),
          fine_imbalance = field(v, "fine_imbalance", NA_integer_),
          total = field(v, "total", NA_real_),
          size_bound = prob$size_bound,
          best_possible = field(v, "best_possible", NA_integer_),
          certified = field(v, "certified", NA),
          size_certified = field(v, "size_certified", NA),
          proved_optimal = field(v, "proved_optimal", NA),
          size_seconds = field(v, "size_seconds", NA_real_),
          stringsAsFactors = FALSE
        ))
        ok <- tr$status == "ok"
        cat(sprintf("  i%d %-27s: %s\n", instance, pkg,
                    if (any(ok)) sprintf(
                      "%.3f s, %d pairs, max |diff|/tol %.3f, off fine balance %s, total %.4f",
                      arm_seconds(tr$seconds, tr$status), v$n_pairs,
                      v$max_ratio, format(v$fine_imbalance), v$total)
                    else tr$status[1]))
      }
      flush.console()
      write_partial()
    }
  }
}

summ <- write_partial()
cat("\nFinal results:\n")
print(summ, row.names = FALSE)
cat("\nWrote", out_csv, ",", runs_csv, "and", values_csv, "\n")
