## Shared synthetic-problem recipe for the paper's scaling benchmarks.
## Every reported size is generated here, so the figures, the scaling table and
## the lazy-path timings all describe the same eight-covariate problem.

## ============================================================================
## Bounding a call by the clock
## ============================================================================
## A solver spends its time inside compiled code, where a limit set in the
## interpreter cannot fire, so the clock is enforced from outside the call: it
## runs in a forked child and the parent kills a child that outruns its budget.
##
## Only the child's return value crosses back, so anything measured about the
## call, its elapsed time or the heap it turned over, has to be measured inside
## `fn` and returned from it. Keep that value small: it is serialised.
##
## Returns list(ok = TRUE, value = <what fn returned>), or
## list(ok = FALSE, status = "timeout"), or
## list(ok = FALSE, status = "error: <message>").
##
## With the environment variable COUPLR_BENCH_NO_FORK set, the call runs in
## this process and no clock is enforced. That checks that an arm runs on a
## platform without fork, at sizes where no budget is needed; it is not a
## setting to measure under.
bounded_call <- function(fn, timeout_s) {
  if (nzchar(Sys.getenv("COUPLR_BENCH_NO_FORK"))) {
    value <- tryCatch(fn(), error = function(e) e)
    if (inherits(value, "error")) {
      return(list(ok = FALSE, status = paste0("error: ", conditionMessage(value))))
    }
    return(list(ok = TRUE, value = value))
  }
  if (.Platform$OS.type != "unix") {
    stop("bounded_call() enforces its timeout by forking, which needs a unix ",
         "platform. The paper's benchmarks are measured on one machine; run ",
         "them there.", call. = FALSE)
  }
  job <- parallel::mcparallel(fn())
  got <- parallel::mccollect(job, wait = FALSE, timeout = timeout_s)
  if (is.null(got)) {
    tools::pskill(job$pid, tools::SIGKILL)
    ## Reaping a killed child: it has no result to deliver, and saying so is
    ## not a condition the caller needs to see.
    suppressWarnings(parallel::mccollect(job, wait = FALSE, timeout = 2))
    return(list(ok = FALSE, status = "timeout"))
  }
  value <- got[[1L]]
  if (inherits(value, "try-error")) {
    cond <- attr(value, "condition")
    msg <- if (is.null(cond)) trimws(as.character(value)) else
      conditionMessage(cond)
    return(list(ok = FALSE, status = paste0("error: ", msg)))
  }
  list(ok = TRUE, value = value)
}

## ============================================================================
## Timing arms against each other
## ============================================================================
## A timing taken inside the child `bounded_call()` forks is not a timing of the
## solve. On the bench machine a 500 x 1500 `jv` solve took 3.7 ms of user time
## in the parent and 7.3 ms in most forked children, with the system time
## unchanged, so the child runs the same code at about half speed; and a spin
## before timing inside the child still left a fifth of the children slow. The
## same repetitions timed in the parent, straight after an untimed forked call,
## were slow in 1 block of 80. So the fork keeps the one job it is needed for,
## stopping a solve that outruns its budget, and the clock is read in the
## parent.
##
## Each arm is therefore probed once in a child: that solve is untimed, it
## establishes that the arm fits the budget, and what it returns is what the
## caller reads off the solve. A solve is deterministic, so a repetition takes
## the time its probe took and is run in the parent without a second budget.
##
## An arm's time on one problem is the fastest of its repetitions, the one least
## disturbed by anything else the machine did; spread across problems is a
## different quantity, the problems themselves varying, and stays a median and
## quartiles. Arms that are compared are timed in rounds: a round times every arm
## once, in an order that rotates from one round to the next, so a disturbance
## is spread over the arms rather than falling whole on one of them.
##
## The clock is microbenchmark's nanosecond counter, around the call alone.
if (!requireNamespace("microbenchmark", quietly = TRUE)) {
  stop("the benchmarks read microbenchmark::get_nanotime(); install microbenchmark",
       call. = FALSE)
}

## `arms` is a named list of functions of no argument, each one solve. Returns
## `runs`, one row per arm and repetition with `arm`, `rep`, `seconds` and
## `status`, and `values`, what each arm's probe returned, so a caller reads a
## solve's result without solving it again. An arm whose probe fails carries one
## row with the probe's status and is not timed. `probes`, named as `arms`, is
## what the child runs in place of the arm when the probe measures more than the
## solve, a heap high-water mark for one, that the timed repetitions should not
## pay for.
time_rounds <- function(arms, reps, timeout_s, probes = arms) {
  stopifnot(is.list(arms), length(arms) > 0, !is.null(names(arms)),
            !anyDuplicated(names(arms)), reps >= 1,
            identical(sort(names(probes)), sort(names(arms))))
  arm_names <- names(arms)
  values <- setNames(vector("list", length(arm_names)), arm_names)
  status <- setNames(character(length(arm_names)), arm_names)
  for (a in arm_names) {
    got <- bounded_call(probes[[a]], timeout_s)
    status[[a]] <- if (got$ok) "ok" else got$status
    if (got$ok && !is.null(got$value)) values[a] <- list(got$value)
  }

  timed <- arm_names[status == "ok"]
  seconds <- matrix(NA_real_, nrow = reps, ncol = length(timed),
                    dimnames = list(NULL, timed))
  for (r in seq_len(reps)) {
    if (!length(timed)) break
    turn <- (seq_along(timed) + r - 2L) %% length(timed) + 1L
    for (a in timed[turn]) {
      fn <- arms[[a]]
      t0 <- microbenchmark::get_nanotime()
      fn()
      seconds[r, a] <- (microbenchmark::get_nanotime() - t0) / 1e9
    }
  }

  runs <- do.call(rbind, lapply(arm_names, function(a) {
    if (status[[a]] == "ok") {
      data.frame(arm = a, rep = seq_len(reps), seconds = seconds[, a],
                 status = "ok", stringsAsFactors = FALSE)
    } else {
      data.frame(arm = a, rep = 1L, seconds = NA_real_, status = status[[a]],
                 stringsAsFactors = FALSE)
    }
  }))
  list(runs = runs, values = values)
}

## One arm's time on one problem: its fastest successful repetition, or NA when
## none succeeded.
arm_seconds <- function(seconds, status) {
  ok <- status == "ok" & is.finite(seconds)
  if (any(ok)) min(seconds[ok]) else NA_real_
}

## 6 continuous (age-like, educ-like, two-earnings-like, two extras),
## 2 binary (race / nodegree-like). Treated shifted slightly to make
## the matching problem non-degenerate. Treated:control = 1:2 unless
## `treated_share` says otherwise; the default draws what it always drew.
make_data <- function(n_total, seed, treated_share = 1 / 3) {
  set.seed(seed)
  n_t <- round(n_total * treated_share)
  n_c <- n_total - n_t
  make_group <- function(n, shift) {
    data.frame(
      v1 = rnorm(n, 0.30 * shift, 1),
      v2 = rnorm(n, 0.10 * shift, 1),
      v3 = rnorm(n, 0.40 * shift, 1),
      v4 = rnorm(n, 0.20 * shift, 1),
      v5 = rnorm(n, 0.15 * shift, 1),
      v6 = rnorm(n, 0.05 * shift, 1),
      b1 = rbinom(n, 1, 0.40 + 0.10 * shift),
      b2 = rbinom(n, 1, 0.30 - 0.05 * shift)
    )
  }
  treated <- make_group(n_t, shift = 1); treated$treat <- 1L
  control <- make_group(n_c, shift = 0); control$treat <- 0L
  d <- rbind(treated, control)
  d$id <- seq_len(nrow(d))
  d
}

## Seed is derived from the size, so a given size always yields the same data
## whichever script generates it.
bench_seed <- function(n_total) 20260515 + n_total

## Instance 1 of every size is the problem the earlier single-instance table was
## measured on, so further instances extend that record rather than replacing it
## with an unrelated draw. It lives here because more than one script times the
## same instances of the same size and they have to be the same draws.
instance_seed <- function(n_total, instance) {
  bench_seed(n_total) + (instance - 1L) * 1000003L
}

covars <- c("v1", "v2", "v3", "v4", "v5", "v6", "b1", "b2")
form   <- as.formula(paste("treat ~", paste(covars, collapse = " + ")))

## ============================================================================
## Cost-matrix regimes for the solver grid
## ============================================================================
## The scaling problem above is one regime: square-ish, dense, metric, eight
## covariates. The solver rules the package exposes are stated over properties
## that problem does not vary, so the grid needs problems that do. A regime is
## a generator plus the properties the rules read, declared once here and used
## by every script that needs them, so a new regime is a list entry rather than
## a branch in a benchmark loop.

## Squared-distance identity, so a metric regime costs one crossproduct rather
## than n * m calls. Negative entries are rounding, not distance.
cross_dist <- function(A, B) {
  d2 <- outer(rowSums(A^2), rowSums(B^2), "+") - 2 * tcrossprod(A, B)
  sqrt(pmax(d2, 0))
}

## `gen(n, m)` draws from the ambient RNG, which the caller seeds, so an
## instance is reproducible from its seed alone.
cost_regimes <- list(
  int_uniform = list(
    label = "integer uniform",
    cost_type = "integer", distribution = "uniform", metric = FALSE,
    gen = function(n, m) matrix(sample.int(10000L, n * m, replace = TRUE), n, m)
  ),
  dbl_uniform = list(
    label = "double uniform",
    cost_type = "double", distribution = "uniform", metric = FALSE,
    gen = function(n, m) matrix(runif(n * m), n, m)
  ),
  binary = list(
    label = "binary",
    cost_type = "binary", distribution = "binary", metric = FALSE,
    gen = function(n, m) matrix(sample(0:1, n * m, replace = TRUE), n, m)
  ),
  constant = list(
    label = "constant",
    cost_type = "constant", distribution = "degenerate", metric = FALSE,
    gen = function(n, m) matrix(1, n, m)
  ),
  tied = list(
    label = "five distinct costs",
    cost_type = "integer", distribution = "tied", metric = FALSE,
    gen = function(n, m) matrix(sample.int(5L, n * m, replace = TRUE), n, m)
  ),
  heavy_tailed = list(
    label = "lognormal",
    cost_type = "double", distribution = "heavy-tailed", metric = FALSE,
    gen = function(n, m) matrix(rlnorm(n * m, 0, 3), n, m)
  ),
  metric_uniform = list(
    label = "euclidean, uniform points",
    cost_type = "double", distribution = "uniform", metric = TRUE,
    gen = function(n, m) {
      d <- 8L
      cross_dist(matrix(runif(n * d), n, d), matrix(runif(m * d), m, d))
    }
  ),
  metric_clustered = list(
    label = "euclidean, clustered points",
    cost_type = "double", distribution = "clustered", metric = TRUE,
    gen = function(n, m) {
      d <- 8L; k <- 8L
      centres <- matrix(rnorm(k * d, 0, 3), k, d)
      draw <- function(q) centres[sample.int(k, q, replace = TRUE), , drop = FALSE] +
        matrix(rnorm(q * d, 0, 0.5), q, d)
      cross_dist(draw(n), draw(m))
    }
  )
)

## A forbidden pattern is what makes the finite entries a graph rather than a
## matrix. Every pattern leaves at least one complete matching in place, so a
## cell that comes back infeasible is a defect and not the design.
forbidden_patterns <- list(
  none = list(
    label = "complete", finite_share = 1, components = 1L,
    apply = function(cost, n, m) cost
  ),
  random_60 = list(
    label = "60% finite, unstructured", finite_share = 0.6, components = 1L,
    apply = function(cost, n, m) .forbid_random(cost, n, m, 0.6)
  ),
  random_25 = list(
    label = "25% finite, unstructured", finite_share = 0.25, components = 1L,
    apply = function(cost, n, m) .forbid_random(cost, n, m, 0.25)
  ),
  random_05 = list(
    label = "5% finite, unstructured", finite_share = 0.05, components = 1L,
    apply = function(cost, n, m) .forbid_random(cost, n, m, 0.05)
  ),
  random_01 = list(
    label = "1% finite, unstructured", finite_share = 0.01, components = 1L,
    apply = function(cost, n, m) .forbid_random(cost, n, m, 0.01)
  ),
  block_4 = list(
    label = "four forbidden components", finite_share = 0.25, components = 4L,
    apply = function(cost, n, m) .forbid_blocks(cost, n, m, 4L)
  )
)

## One complete matching is kept finite by construction, so feasibility does not
## depend on the draw. `n <= m` throughout: the grid generates rows against at
## least as many columns.
.forbid_random <- function(cost, n, m, finite_share) {
  keep <- matrix(runif(n * m) < finite_share, n, m)
  keep[cbind(seq_len(n), sample.int(m, n))] <- TRUE
  cost[!keep] <- Inf
  cost
}

## Contiguous blocks: rows and columns are cut into `k` groups of equal size and
## only same-group entries stay finite, which is `k` disconnected components.
## Costs are drawn independently of position, so contiguity is a labelling and
## not a structure the solvers can exploit.
.forbid_blocks <- function(cost, n, m, k) {
  rblk <- pmin(k, ceiling(seq_len(n) / (n / k)))
  cblk <- pmin(k, ceiling(seq_len(m) / (m / k)))
  cost[outer(rblk, cblk, "!=")] <- Inf
  cost
}

## One cell of the solver grid: the matrix, and the properties it was built to
## have. `seed` alone reproduces it.
make_cost_problem <- function(regime, n_rows, n_cols, pattern, seed) {
  reg <- cost_regimes[[regime]]
  pat <- forbidden_patterns[[pattern]]
  if (is.null(reg)) stop("unknown regime: ", regime)
  if (is.null(pat)) stop("unknown forbidden pattern: ", pattern)
  if (n_rows > n_cols) stop("the grid generates rows against at least as many columns")
  set.seed(seed)
  cost <- pat$apply(reg$gen(n_rows, n_cols), n_rows, n_cols)
  list(
    cost = cost,
    regime = regime, pattern = pattern,
    n_rows = n_rows, n_cols = n_cols,
    cost_type = reg$cost_type, distribution = reg$distribution,
    metric = reg$metric, components = pat$components,
    finite_share = mean(is.finite(cost))
  )
}

## ============================================================================
## Point clouds for the edge-generation grid
## ============================================================================
## The loop is not given a cost matrix, it is given units and a metric, so its
## grid varies the cloud rather than the matrix. Treated:control is 1:2, as it
## is in `make_data()`, and the covariate count is a factor rather than a
## constant.

point_clouds <- list(
  gaussian = list(
    label = "independent normal, treated shifted",
    gen = function(n_t, n_c, d) list(
      left  = matrix(rnorm(n_t * d, 0.3, 1), n_t, d),
      right = matrix(rnorm(n_c * d, 0, 1), n_c, d)
    )
  ),
  clustered = list(
    label = "eight shared clusters",
    gen = function(n_t, n_c, d) {
      k <- 8L
      centres <- matrix(rnorm(k * d, 0, 3), k, d)
      draw <- function(q) centres[sample.int(k, q, replace = TRUE), , drop = FALSE] +
        matrix(rnorm(q * d, 0, 0.5), q, d)
      list(left = draw(n_t), right = draw(n_c))
    }
  ),
  shifted = list(
    label = "treated displaced from the control cloud",
    gen = function(n_t, n_c, d) list(
      left  = matrix(rnorm(n_t * d, 1.5, 1), n_t, d),
      right = matrix(rnorm(n_c * d, 0, 1), n_c, d)
    )
  ),
  lattice_ties = list(
    label = "coordinates on a coarse lattice",
    gen = function(n_t, n_c, d) list(
      left  = round(matrix(rnorm(n_t * d, 0.3, 1), n_t, d) * 4) / 4,
      right = round(matrix(rnorm(n_c * d, 0, 1), n_c, d) * 4) / 4
    )
  ),
  heavy_tailed = list(
    label = "t on two degrees of freedom",
    gen = function(n_t, n_c, d) list(
      left  = matrix(rt(n_t * d, df = 2), n_t, d) + 0.3,
      right = matrix(rt(n_c * d, df = 2), n_c, d)
    )
  ),
  ## Every treated unit's nearest controls are the same small core, so the
  ## nearest-neighbour seed hands the master a graph it cannot match inside and
  ## the loop has to price its way out into the halo.
  contested = list(
    label = "one contested core, diffuse halo",
    gen = function(n_t, n_c, d) {
      n_core <- max(1L, round(0.02 * n_c))
      core <- matrix(rnorm(n_core * d, 0, 0.05), n_core, d)
      halo <- matrix(rnorm((n_c - n_core) * d, 0, 3), n_c - n_core, d)
      list(left = matrix(rnorm(n_t * d, 0, 0.05), n_t, d),
           right = rbind(core, halo))
    }
  ),
  ## Controls on a shell around the treated cloud: every treated-control
  ## distance is nearly the same, so no seed of any width is informative and the
  ## pricing pass has little to prune with.
  shell = list(
    label = "controls on a shell of near-equal distance",
    gen = function(n_t, n_c, d) {
      unit <- function(q) {
        z <- matrix(rnorm(q * d), q, d)
        z / sqrt(rowSums(z^2))
      }
      list(left = matrix(rnorm(n_t * d, 0, 0.01), n_t, d),
           right = unit(n_c) * (1 + rnorm(n_c, 0, 0.001)))
    }
  )
)

## A cloud as the data frame `match_couples()` takes, with the covariate names
## it should be matched on.
make_cloud <- function(cloud, n_total, dim, seed) {
  cl <- point_clouds[[cloud]]
  if (is.null(cl)) stop("unknown cloud: ", cloud)
  set.seed(seed)
  n_t <- round(n_total / 3)
  n_c <- n_total - n_t
  pts <- cl$gen(n_t, n_c, dim)
  nm <- paste0("x", seq_len(dim))
  left <- as.data.frame(pts$left); names(left) <- nm
  right <- as.data.frame(pts$right); names(right) <- nm
  left$treat <- 1L; right$treat <- 0L
  left$id <- seq_len(n_t); right$id <- n_t + seq_len(n_c)
  list(left = left, right = right, vars = nm,
       cloud = cloud, dim = dim, n_total = n_total, seed = seed)
}

## ============================================================================
## Seeds and certified panels for solver grids
## ============================================================================

## A seed that is a function of the strings and numbers naming a cell and an
## instance inside it: a 32-bit digest of their concatenation, stable across
## platforms without a hashing package. Two grids whose keys differ in any part
## draw different problems.
key_seed <- function(...) {
  key <- paste(..., sep = "|")
  chars <- utf8ToInt(key)
  s <- 5381
  for (ch in chars) s <- (s * 33 + ch) %% 2147483647
  as.integer(s)
}

## A panel is timed through `time_rounds()`, so every solver on an instance is
## probed once in a child and then timed in rounds with the rest of the panel,
## and each repetition is written out on its own row.
##
## The probe returns the matching itself, and the matching is certified in the
## parent against `duals`, the instance's own optimal dual solution. That is
## what decides whether a run is right: `verify_assignment()` recomputes the
## objective from the matching, checks the matching is a feasible one, and
## reports the amount by which any feasible solution can beat it. A solver is
## therefore measured against the optimum of the instance it was given, not
## against what the rest of the panel happened to return, and a majority
## returning the same wrong number cannot make it the reference. The certificate
## is taken outside every timed section, so nothing it costs enters a reported
## time.
CERT_NA <- list(objective = NA_real_, duality_gap = NA_real_,
                max_suboptimality = NA_real_, certified_optimal = NA,
                primal_feasible = NA, all_rows_matched = NA,
                structurally_valid = NA)

certify_run <- function(method, cost, match, duals) {
  if (is.null(duals)) return(CERT_NA)
  cv <- tryCatch(verify_assignment(match, cost = cost, duals = duals),
                 error = function(e) {
                   ## A stage measured in hours does not end on one certificate,
                   ## and a run without one is not silently a run that passed:
                   ## it is written out with no verdict and the reason is said
                   ## here.
                   cat(sprintf("  ! %s could not be certified: %s\n",
                               method, conditionMessage(e)))
                   NULL
                 })
  if (is.null(cv)) return(CERT_NA)
  list(objective = cv$primal_objective, duality_gap = cv$duality_gap,
       max_suboptimality = cv$max_suboptimality,
       certified_optimal = cv$certified_optimal,
       primal_feasible = cv$primal_feasible,
       all_rows_matched = cv$all_rows_matched,
       structurally_valid = cv$structurally_valid_matching)
}

solve_panel <- function(cost, methods, reps, timeout_s, duals) {
  arms <- setNames(lapply(methods, function(method) function() {
    res <- assignment(cost, method = method)
    list(total_cost = res$total_cost, match = as.integer(res$match))
  }), methods)
  tr <- time_rounds(arms, reps, timeout_s)
  lapply(setNames(methods, methods), function(method) {
    rows <- tr$runs[tr$runs$arm == method, ]
    v <- tr$values[[method]]
    if (is.null(v)) {
      return(c(list(seconds = rows$seconds, status = rows$status,
                    total_cost = NA_real_, n_matched = NA_integer_), CERT_NA))
    }
    c(list(seconds = rows$seconds, status = rows$status,
           total_cost = v$total_cost, n_matched = sum(v$match > 0L)),
      certify_run(method, cost, v$match, duals))
  })
}

## ============================================================================
## Summarising timed runs
## ============================================================================
## The published table is the summary, and it is derived from the raw rows
## rather than accumulated alongside them, so the two cannot drift apart.
summarise_runs <- function(runs) {
  if (!nrow(runs)) return(data.frame())
  do.call(rbind, lapply(split(runs, list(runs$n_total, runs$package),
                              drop = TRUE), function(g) {
    ok <- g[g$status == "ok", ]
    ## One number per instance -- the fastest of its repetitions -- so the
    ## quartiles below are taken over instances and not over repetitions.
    per_instance <- if (nrow(ok)) {
      vapply(split(ok$seconds, ok$instance), min, numeric(1))
    } else {
      numeric(0)
    }
    q <- if (length(per_instance)) {
      stats::quantile(per_instance, c(0.25, 0.5, 0.75), names = FALSE)
    } else {
      rep(NA_real_, 3)
    }
    data.frame(
      n_total = g$n_total[1], package = g$package[1],
      instances = length(per_instance), runs = nrow(ok),
      median_s = round(q[2], 4), q25_s = round(q[1], 4), q75_s = round(q[3], 4),
      min_s = if (length(per_instance)) round(min(per_instance), 4) else NA_real_,
      max_s = if (length(per_instance)) round(max(per_instance), 4) else NA_real_,
      status = if (nrow(ok) == nrow(g)) "ok" else g$status[g$status != "ok"][1],
      stringsAsFactors = FALSE
    )
  }))
}

## ============================================================================
## The couplr workflow every timing and memory arm calls
## ============================================================================
## From the data frame to matched pairs: one-to-one Mahalanobis matching on the
## eight covariates in the storage mode named. `method` and `certify` are passed
## only when given, so an arm that names neither is the call a user writes.
couplr_workflow <- function(d, memory_mode, certify = NULL, method = NULL) {
  args <- list(left = d[d$treat == 1, ], right = d[d$treat == 0, ],
               vars = covars, distance = "mahalanobis",
               memory_mode = memory_mode, certify = certify)
  if (!is.null(method)) args$method <- method
  do.call(match_couples, args)
}

## The number of nearest admissible columns the implicit mode seeds each row
## with, for `m` columns.
implicit_seed_width <- function(m) 6L * as.integer(ceiling(log2(m)))

## Single-core wall clock: BLAS and OpenMP pinned to one thread.
pin_single_thread <- function() {
  if (requireNamespace("RhpcBLASctl", quietly = TRUE)) {
    RhpcBLASctl::blas_set_num_threads(1)
    RhpcBLASctl::omp_set_num_threads(1)
  }
  Sys.setenv(OMP_NUM_THREADS = "1", OPENBLAS_NUM_THREADS = "1",
             MKL_NUM_THREADS = "1", VECLIB_MAXIMUM_THREADS = "1")
}

## ============================================================================
## Scoring every arm's matching on one distance
## ============================================================================
## The scaling problem as the comparison arms take it: the data frame with its
## ids as row names, and the covariate matrix.
matching_problem <- function(n_total, seed, treated_share = 1 / 3) {
  d <- make_data(n_total, seed = seed, treated_share = treated_share)
  rownames(d) <- d$id
  list(d = d, X = as.matrix(d[covars]))
}

## The inverse of the pooled within-group covariance, the matrix couplr's
## Mahalanobis distance is taken in.
pooled_precision <- function(X, treated) {
  pooled <- (stats::cov(X[treated, , drop = FALSE]) * (sum(treated) - 1) +
             stats::cov(X[!treated, , drop = FALSE]) * (sum(!treated) - 1)) /
    (nrow(X) - 2)
  solve(pooled)
}

## Mahalanobis distances of the pairs (rows_a[i], rows_b[i]) of `X`, in double
## precision and without rounding.
pair_distances <- function(X, precision, rows_a, rows_b) {
  D <- X[rows_a, , drop = FALSE] - X[rows_b, , drop = FALSE]
  sqrt(pmax(rowSums((D %*% precision) * D), 0))
}

## The pairs of a matching given as one stratum label per row of the data, NA
## for an unmatched row: the strata holding exactly one treated and one control
## row, as row indices.
strata_pairs <- function(strata, treat) {
  rows <- which(!is.na(strata))
  sets <- split(rows, as.character(strata[rows]))
  sets <- sets[lengths(sets) == 2L]
  sets <- sets[vapply(sets, function(s) sum(treat[s] == 1) == 1L, logical(1))]
  data.frame(
    treated_row = vapply(sets, function(s) s[treat[s] == 1], integer(1)),
    control_row = vapply(sets, function(s) s[treat[s] == 0], integer(1)),
    row.names = NULL)
}

## What a set of pairs amounts to as a one-to-one matching of the problem:
## how many treated units it covers, whether it is a matching at all, and its
## total distance.
score_pairs <- function(prob, pairs) {
  treated <- prob$d$treat == 1
  out <- list(n_treated = sum(treated), n_matched = 0L, complete = FALSE,
              possible_pairs = as.numeric(sum(treated)) * sum(!treated),
              total_distance = NA_real_)
  if (is.null(pairs) || !nrow(pairs)) return(out)
  valid <- !anyDuplicated(pairs$treated_row) &&
    !anyDuplicated(pairs$control_row) &&
    all(treated[pairs$treated_row]) && !any(treated[pairs$control_row])
  out$n_matched <- if (valid) nrow(pairs) else NA_integer_
  out$complete <- valid && nrow(pairs) == out$n_treated
  if (valid) {
    out$total_distance <- sum(pair_distances(
      prob$X, pooled_precision(prob$X, treated), pairs$treated_row,
      pairs$control_row))
  }
  out
}

## What a grouping amounts to as a full matching: how many units it places, and
## the total distance over every treated-control pair sharing a group. `groups`
## has one row per placed unit, with its row in the data and its group.
score_groups <- function(prob, groups) {
  treated <- prob$d$treat == 1
  out <- list(n_units = nrow(prob$d), n_grouped = 0L, n_groups = 0L,
              complete = FALSE, total_distance = NA_real_)
  if (is.null(groups) || !nrow(groups)) return(out)
  is_t <- treated[groups$row]
  within <- merge(
    data.frame(group = groups$group[is_t], treated_row = groups$row[is_t]),
    data.frame(group = groups$group[!is_t], control_row = groups$row[!is_t]),
    by = "group")
  sizes <- table(groups$group, factor(is_t, levels = c(FALSE, TRUE)))
  ## A full-matching group is a star: one unit of one side with the others.
  valid <- !anyDuplicated(groups$row) && all(sizes > 0) &&
    all(pmin(sizes[, 1], sizes[, 2]) == 1)
  out$n_grouped <- nrow(groups)
  out$n_groups <- nrow(sizes)
  out$complete <- valid && nrow(groups) == nrow(prob$d)
  if (valid) {
    out$total_distance <- sum(pair_distances(
      prob$X, pooled_precision(prob$X, treated), within$treated_row,
      within$control_row))
  }
  out
}

## ============================================================================
## One fresh process per cell
## ============================================================================
## Peak resident set size is a property of a process, so a cell whose memory is
## measured runs in a process of its own, launched here and read from outside.
`%||%` <- function(a, b) if (is.null(a)) b else a

arg_value <- function(argv, name, default = NA_character_) {
  hit <- argv[grepl(paste0("^--", name, "="), argv)]
  if (!length(hit)) return(default)
  sub(paste0("^--", name, "="), "", hit[1])
}

## A grid (columns n_total, instances, reps) cut down from the command line:
## --sizes=2000,5000 keeps those sizes, --instances=1 and --reps=1 cap the
## counts.
restrict_grid <- function(grid, argv) {
  sizes <- arg_value(argv, "sizes")
  if (!is.na(sizes)) {
    keep <- as.integer(strsplit(sizes, ",", fixed = TRUE)[[1]])
    grid <- grid[grid$n_total %in% keep, , drop = FALSE]
  }
  for (col in c("instances", "reps")) {
    cap <- arg_value(argv, col)
    if (!is.na(cap)) grid[[col]] <- pmin(grid[[col]], as.integer(cap))
  }
  grid
}

## Rows of two data frames whose columns need not agree; a column one of them
## lacks is NA there.
bind_fill <- function(a, b) {
  if (!nrow(a)) return(b)
  if (!nrow(b)) return(a)
  for (col in setdiff(names(b), names(a))) a[[col]] <- NA
  for (col in setdiff(names(a), names(b))) b[[col]] <- NA
  rbind(a, b[names(a)])
}

## The platform's `time` utility is what sees the peak: R cannot report its own
## process high-water mark portably, and `gc()` sees only the R heap. NULL where
## there is no such utility.
peak_reader <- function() {
  reader <- switch(Sys.info()[["sysname"]],
    Darwin = list(
      cmd = "/usr/bin/time", pre = "-l",
      parse = function(lines) {
        hit <- grep("maximum resident set size", lines, value = TRUE)
        if (!length(hit)) return(NA_real_)
        as.numeric(sub("^[^0-9]*([0-9]+).*$", "\\1", hit[1])) / 1e6  # bytes -> MB
      }),
    Linux = list(
      cmd = "/usr/bin/time", pre = "-v",
      parse = function(lines) {
        hit <- grep("Maximum resident set size", lines, value = TRUE)
        if (!length(hit)) return(NA_real_)
        as.numeric(sub("^.*:\\s*([0-9]+).*$", "\\1", hit[1])) / 1e3  # kB -> MB
      }),
    NULL
  )
  if (is.null(reader) || !file.exists(reader$cmd)) {
    message("No external peak-RSS reader on this platform; the process peak ",
            "is the peak working set the worker reads for itself on Windows ",
            "and NA elsewhere. Run this script on the machine the paper's ",
            "timings come from.")
    return(NULL)
  }
  reader
}

## A process's own high-water mark where the system keeps one it can read: the
## peak working set on Windows. NA elsewhere, where `peak_reader()` measures it
## from outside.
self_peak_mb <- function() {
  if (.Platform$OS.type != "windows" || !requireNamespace("ps", quietly = TRUE)) {
    return(NA_real_)
  }
  info <- ps::ps_memory_info()
  if ("peak_wset" %in% names(info)) info[["peak_wset"]] / 1e6 else NA_real_
}

## Worker side: one call, with what every cell records about it. Warnings are
## kept as a note instead of being printed, since a comparison arm that warns
## of a failed match has returned its result.
measure_call <- function(fn) {
  notes <- character()
  gc(reset = TRUE, full = TRUE, verbose = FALSE)
  t0 <- proc.time()[["elapsed"]]
  err <- tryCatch(
    withCallingHandlers({ fn(); NULL }, warning = function(w) {
      notes <<- c(notes, conditionMessage(w))
      invokeRestart("muffleWarning")
    }),
    error = function(e) conditionMessage(e))
  elapsed <- proc.time()[["elapsed"]] - t0
  heap_mb <- sum(gc(verbose = FALSE)[, "max used"] * c(56, 8)) / 1e6
  one_line <- function(x) gsub("\\s+", " ", paste(unique(x), collapse = " | "))
  list(elapsed_s = round(elapsed, 3), heap_peak_mb = round(heap_mb, 1),
       status = if (is.null(err)) "ok" else paste0("error: ", one_line(err)),
       note = one_line(notes), self_peak_mb = round(self_peak_mb(), 1))
}

## Parent side: launch `command args` as one cell. The worker writes a one-row
## CSV to `out`; a worker that leaves none was stopped by the clock or died.
## `key` is the cell's identifying columns, for the row of a worker that left
## nothing.
run_cell <- function(command, args, out, timeout_s, key, reader) {
  cmd  <- if (is.null(reader)) command else reader$cmd
  full <- if (is.null(reader)) args else c(reader$pre, shQuote(command), args)
  t0 <- proc.time()[["elapsed"]]
  lines <- suppressWarnings(system2(cmd, full, stdout = TRUE, stderr = TRUE,
                                    timeout = timeout_s))
  wall <- proc.time()[["elapsed"]] - t0
  timed_out <- identical(attr(lines, "status"), 124L) || wall >= timeout_s

  row <- if (file.exists(out)) {
    read.csv(out, stringsAsFactors = FALSE)
  } else {
    data.frame(key, status = if (timed_out) "timeout" else
      "worker produced no result", stringsAsFactors = FALSE)
  }
  unlink(out)
  peak <- if (is.null(reader)) row$self_peak_mb %||% NA_real_ else
    reader$parse(lines)
  row$self_peak_mb <- NULL
  row$peak_rss_mb <- round(peak, 1)
  row$wall_s <- round(wall, 2)
  row
}

## Each arm is read against the floor of a process that loaded the same
## packages and matched nothing, so the increment is the matching and not the
## library. `baseline_of` names the baseline arm of every arm.
add_baseline <- function(tab, baseline_of) {
  floors <- tab[tab$arm %in% baseline_of, c("n_total", "arm", "peak_rss_mb")]
  tab$baseline_arm <- unname(baseline_of[tab$arm])
  tab$baseline_mb <- floors$peak_rss_mb[match(
    paste(tab$n_total, tab$baseline_arm), paste(floors$n_total, floors$arm))]
  tab$over_baseline_mb <- round(tab$peak_rss_mb - tab$baseline_mb, 1)
  tab
}

## ---- a study of cells -------------------------------------------------------
## An arm is a list with
##   needs     packages its process loads beside couplr
##   baseline  the arm whose process is its floor; absent on a baseline arm
##   run       function(prob, rec) doing the matching, returning the data frame
##             the study scores and putting further scalars to record into the
##             environment `rec`; absent on a baseline arm
##   launch    function(cell, prob) returning list(command, args) for an arm
##             whose process is not an R worker; `cell` names the files the
##             process writes its row (`out`) and its result (`result`) to
##   missing   function() returning what the arm lacks on this machine, or NULL
## so a further arm is a list entry in the script that defines the study.

## Worker side of an R arm: load what the arm needs, build the problem, measure
## the one call, and write the row and the result.
cell_worker <- function(arms, prepare, argv) {
  arm <- arms[[arg_value(argv, "arm")]]
  suppressPackageStartupMessages({
    for (p in arm$needs) library(p, character.only = TRUE)
    load_couplr()
  })
  pin_single_thread()
  rec <- new.env()
  result <- NULL
  measured <- if (is.null(arm$run)) {
    measure_call(function() NULL)
  } else {
    prob <- prepare(as.integer(arg_value(argv, "n")),
                    as.integer(arg_value(argv, "seed")))
    measure_call(function() result <<- arm$run(prob, rec))
  }
  if (is.data.frame(result)) {
    write.csv(result, arg_value(argv, "result"), row.names = FALSE)
  }
  write.csv(data.frame(c(measured, mget(ls(rec), envir = rec)),
                       stringsAsFactors = FALSE),
            arg_value(argv, "out"), row.names = FALSE)
  quit(save = "no", status = 0L)
}

arm_missing <- function(arm) {
  absent <- arm$needs[!vapply(arm$needs, requireNamespace, logical(1),
                              quietly = TRUE)]
  if (length(absent)) return(paste(absent, collapse = ", "))
  if (is.null(arm$missing)) NULL else arm$missing()
}

## Parent side: every cell of `grid` (columns n_total, instances, reps) for
## every arm, one process each, appended to `runs_csv` as it finishes, so a
## stopped study resumes where it ended. `score(prob, result)` turns what an arm
## returned into the columns the study compares. `derived` names the columns
## the script adds to the file afterwards, dropped when the file is read back.
##
## A cell is recorded and not run in three cases, each with its reason as the
## status: the arm lacks a package on this machine; the arm ran out of the time
## limit at an earlier cell; or its peak over the baseline at the previous
## size, grown with the square of the size as the number of pairs grows, would
## pass `memory_budget_mb`.
run_cell_study <- function(script, arms, grid, runs_csv, prepare, score,
                           timeout_s, memory_budget_mb, derived = character()) {
  reader <- peak_reader()
  rscript <- file.path(R.home("bin"), "Rscript")
  runs <- if (file.exists(runs_csv)) {
    prior <- read.csv(runs_csv, stringsAsFactors = FALSE)
    prior[, setdiff(names(prior), derived), drop = FALSE]
  } else {
    data.frame()
  }
  have <- function(arm, n, instance = NULL, rep = NULL) {
    if (!nrow(runs)) return(FALSE)
    hit <- runs$arm == arm & runs$n_total == n
    if (!is.null(instance)) hit <- hit & runs$instance == instance & runs$rep == rep
    any(hit)
  }
  append_row <- function(row) {
    runs <<- bind_fill(runs, row)
    write.csv(runs, runs_csv, row.names = FALSE)
  }
  stopped <- function(arm) {
    if (!nrow(runs)) return(NULL)
    hit <- runs[runs$arm == arm & (runs$status == "timeout" |
                                     startsWith(runs$status, "not run")), ]
    if (!nrow(hit)) return(NULL)
    if (hit$status[1] == "timeout") {
      sprintf("not run: exceeded the %d s limit at %d units",
              as.integer(timeout_s), hit$n_total[1])
    } else {
      hit$status[1]
    }
  }
  over_budget <- function(arm, n) {
    if (!nrow(runs)) return(NULL)
    before <- runs[runs$arm == arm & runs$n_total < n & runs$status == "ok" &
                     !is.na(runs$peak_rss_mb), ]
    if (!nrow(before)) return(NULL)
    last <- before[before$n_total == max(before$n_total), ]
    floor_mb <- runs$peak_rss_mb[runs$arm == arms[[arm]]$baseline &
                                   runs$n_total == last$n_total[1]]
    floor_mb <- if (length(floor_mb) && !is.na(floor_mb[1])) floor_mb[1] else 0
    projected <- floor_mb +
      (max(last$peak_rss_mb) - floor_mb) * (n / last$n_total[1])^2
    if (projected <= memory_budget_mb) return(NULL)
    sprintf("not run: peak of %.0f MB projected from %d units exceeds the %.0f MB budget",
            projected, last$n_total[1], memory_budget_mb)
  }

  prob <- NULL
  problem <- function(n, seed) {
    if (is.null(prob) || prob$n_total != n || prob$seed != seed) {
      prob <<- c(prepare(n, seed), list(n_total = n, seed = seed))
    }
    prob
  }

  for (i in seq_len(nrow(grid))) {
    n_total <- grid$n_total[i]
    for (arm_name in names(arms)) {
      arm <- arms[[arm_name]]
      is_floor <- is.null(arm$baseline)
      absent <- arm_missing(arm)
      skip <- if (!is.null(absent)) paste("not installed:", absent)
      if (is.null(skip) && !is_floor) skip <- over_budget(arm_name, n_total)
      cells <- if (is_floor) data.frame(instance = 0L, rep = 1L) else
        expand.grid(rep = seq_len(grid$reps[i]),
                    instance = seq_len(grid$instances[i]))
      for (k in seq_len(nrow(cells))) {
        instance <- cells$instance[k]; rep <- cells$rep[k]
        if (have(arm_name, n_total, instance, rep)) next
        if (is.null(skip) && !is_floor) skip <- stopped(arm_name)
        seed <- instance_seed(n_total, max(instance, 1L))
        key <- data.frame(arm = arm_name, n_total = n_total, instance = instance,
                          seed = seed, rep = rep, stringsAsFactors = FALSE)
        if (!is.null(skip)) {
          if (!have(arm_name, n_total)) {
            append_row(data.frame(key, status = skip, stringsAsFactors = FALSE))
            cat(sprintf("  %-22s n=%6d  %s\n", arm_name, n_total, skip))
          }
          break
        }
        cell <- c(as.list(key), list(out = tempfile(fileext = ".csv"),
                                     result = tempfile(fileext = ".csv")))
        launch <- if (is.null(arm$launch)) {
          list(command = rscript,
               args = c(shQuote(script), "--worker", paste0("--arm=", arm_name),
                        paste0("--n=", n_total), paste0("--seed=", seed),
                        shQuote(paste0("--out=", cell$out)),
                        shQuote(paste0("--result=", cell$result))))
        } else {
          arm$launch(cell, if (is_floor) NULL else problem(n_total, seed))
        }
        row <- run_cell(launch$command, launch$args, cell$out, timeout_s, key,
                        reader)
        row <- cbind(key, row[setdiff(names(row), names(key))])
        if (!is_floor) {
          returned <- if (file.exists(cell$result)) {
            read.csv(cell$result, stringsAsFactors = FALSE)
          }
          row <- cbind(row, as.data.frame(score(problem(n_total, seed), returned),
                                          stringsAsFactors = FALSE))
        }
        unlink(cell$result)
        append_row(row)
        cat(sprintf("  %-22s n=%6d i%d r%d  %8.2f s  peak %8.1f MB  %s\n",
                    arm_name, n_total, instance, rep,
                    row$elapsed_s %||% NA_real_, row$peak_rss_mb, row$status))
        flush.console()
      }
    }
    cat("\n")
  }
  runs
}

## One row per arm, size and instance from its repetitions: the first
## repetition's row with `seconds`, the fastest repetition, and
## `over_baseline_mb`, the median over repetitions. A cell recorded without
## being run keeps its status and carries no number.
cell_instances <- function(runs) {
  arms <- runs[!is.na(runs$baseline_arm), ]
  if (!nrow(arms)) return(data.frame())
  out <- do.call(rbind, lapply(
    split(arms, list(arms$n_total, arms$arm, arms$instance), drop = TRUE),
    function(g) {
      ok <- g[g$status == "ok", ]
      first <- if (nrow(ok)) ok[1, ] else g[1, ]
      first$seconds <- if (nrow(ok)) min(ok$elapsed_s) else NA_real_
      first$over_baseline_mb <- if (nrow(ok)) stats::median(ok$over_baseline_mb) else NA_real_
      first
    }))
  rownames(out) <- NULL
  out[order(out$n_total, out$arm, out$instance), ]
}

## Time and memory of every arm at every size, as the median and quartiles
## across instances, with `extra(g)` adding the columns a study compares its
## arms on from the instance rows `g` of one arm and size.
summarise_cells <- function(per_instance, extra = function(g) list()) {
  if (!nrow(per_instance)) return(data.frame())
  quart <- function(x) {
    if (all(is.na(x))) return(rep(NA_real_, 3))
    stats::quantile(x, c(0.25, 0.5, 0.75), names = FALSE, na.rm = TRUE)
  }
  summ <- do.call(rbind, lapply(
    split(per_instance, list(per_instance$n_total, per_instance$arm), drop = TRUE),
    function(g) {
      s <- quart(g$seconds); m <- quart(g$over_baseline_mb)
      ok <- g$status == "ok"
      cbind(data.frame(
        n_total = g$n_total[1], arm = g$arm[1], instances = sum(ok),
        median_s = round(s[2], 4), q25_s = round(s[1], 4), q75_s = round(s[3], 4),
        median_over_baseline_mb = round(m[2], 1),
        q25_over_baseline_mb = round(m[1], 1),
        q75_over_baseline_mb = round(m[3], 1),
        stringsAsFactors = FALSE),
        as.data.frame(extra(g[ok, , drop = FALSE]), stringsAsFactors = FALSE),
        status = if (all(ok)) "ok" else g$status[!ok][1],
        stringsAsFactors = FALSE)
    }))
  rownames(summ) <- NULL
  summ[order(summ$n_total, summ$arm), ]
}

## The Python interpreter the SciPy arms run: `python3` on the PATH, or the one
## named by the environment variable COUPLR_BENCH_PYTHON.
python_cmd <- function() Sys.getenv("COUPLR_BENCH_PYTHON", "python3")

## The memory a study may project an arm to need before it stops running it, in
## megabytes: 48 GB, or the value of COUPLR_BENCH_MEMORY_MB.
memory_budget_mb <- function() {
  as.numeric(Sys.getenv("COUPLR_BENCH_MEMORY_MB", "48000"))
}
