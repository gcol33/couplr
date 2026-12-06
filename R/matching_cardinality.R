# ==============================================================================
# Cardinality Matching
# ==============================================================================
# The public entry: validation, engine dispatch, and the matching_result the
# rest of the package reads. The network and the search live in
# R/matching_balance_flow.R and R/matching_cardinality_exact.R; the pruning
# heuristic lives in R/matching_cardinality_heuristic.R.
# ==============================================================================

# An argument only one engine reads is refused where it is written rather than
# dropped where it is used: a constraint nobody is told about is a wrong answer
# that still validates and still solves.
.cardinality_reject_args <- function(given, engine, belongs) {
  stated <- names(given)[vapply(given, isTRUE, logical(1))]
  if (!length(stated)) {
    return(invisible(NULL))
  }
  one <- length(stated) == 1L
  stop("`", paste(stated, collapse = "`, `"), "` ",
       if (one) "is" else "are", " read by ", belongs,
       " and would be dropped by engine = \"", engine, "\". Name the engine ",
       "that reads ", if (one) "it" else "them", ", or drop ",
       if (one) "it" else "them", ".", call. = FALSE)
}

#' Cardinality Matching
#'
#' Maximizes the number of matched pairs subject to balance constraints, and
#' reports how far the matched sample sits from the largest one the constraints
#' admit.
#'
#' @param left Data frame of "left" units, one row each.
#' @param right Data frame of "right" units, one row each.
#' @param vars Character vector of matching variable names.
#' @param fine Exact fine balance on one partition: a character vector of
#'   column names, cross-classified, or a one-sided formula. In a formula `+`
#'   and `:` both mean interaction, so `~ region + sex` and `~ region:sex` both
#'   ask for balance on every region-by-sex cell. `fine = X` is the same
#'   request as `refined = list(X), refined_exact = 1`.
#' @param refined A nested hierarchy of groupings, coarsest first: a list, each
#'   element a character vector or one-sided formula, or a character vector as
#'   shorthand for its own sequence of prefixes, so `c("region", "site")` means
#'   region, then region crossed with site. Each level must sit inside the one
#'   before it.
#' @param refined_exact How many of the coarsest levels of `refined` are
#'   enforced exactly (default: 1). The remaining levels are balanced as closely
#'   as the exact levels allow.
#' @param moments Moment constraints beyond `max_std_diff`: a named numeric of
#'   standardized-difference bounds, as in `c(x = 0.05, y = 0.1)`, or a list of
#'   entries with fields `var`, `stat` (`"std_diff"` or `"mean_diff"`),
#'   `transform`, `max` and `min`. A variable bounded here must not also be
#'   bounded by `max_std_diff`.
#' @param max_std_diff Maximum absolute standardized difference on every
#'   variable in `vars` (default: `Inf`, stating no such constraint). A finite
#'   value states one moment row per variable and per direction, which is what
#'   sends a call to the search over unit selections; see Details.
#' @param engine Which solver answers the problem: `"flow"` for a single
#'   min-cost flow solve, available when no moment row is stated;
#'   `"branch_bound"` for the search over unit selections that moment rows
#'   need; `"auto"`
#'   (default) for whichever of the two the stated constraints call for; and
#'   `"heuristic"` for the pruning loop.
#' @param distance Distance metric (default: "euclidean").
#' @param weights Optional named vector of variable weights.
#' @param scale Scaling method (default: FALSE).
#' @param auto_scale If TRUE, check variable health and select scaling
#'   automatically (default: FALSE).
#' @param sigma Bandwidth for the distance metrics that take one.
#' @param max_distance Pairs farther apart than this are not available.
#' @param calipers Named vector of caliper widths, each on a column of both
#'   data frames: a matching variable or another one, such as a propensity
#'   score.
#' @param block_id Name of a grouping column in both data frames, such as a
#'   site or a stratum. Pairs form only between units of the same group; the
#'   restriction enters every engine as a forbidden pair, like a caliper.
#' @param left_id,right_id Name of the id column on each side. When absent, ids
#'   come from an `id` column, from row names, or are synthesized.
#' @param time_limit Seconds the search may run (default: 30), counted from
#'   its first solve. Building the network before it and pairing the returned
#'   sample after it come on top. A search that stops on the clock returns a
#'   result that depends on the speed of the machine. Set `time_limit = Inf` and bound the search with `node_limit`
#'   to control the amount of search independently of machine speed.
#' @param node_limit Branch-and-bound nodes the search may open, counted over
#'   all of its stages (default: 500).
#' @param method LAP solver method for the heuristic's initial match
#'   (default: "auto"). Reaches `engine = "heuristic"` only.
#' @param max_iter Maximum pruning iterations (default: 100). Reaches
#'   `engine = "heuristic"` only.
#' @param batch_fraction Fraction of the remaining pairs the heuristic deletes
#'   per iteration (default: 0.1). Reaches `engine = "heuristic"` only.
#' @param memory_mode One of "auto" (default), "dense" or "implicit". "implicit"
#'   solves the flow and branch and bound engines without building the pair
#'   set: every network solve is taken over
#'   the pairs generated so far, the pairs it omits are priced against its
#'   potentials, and the ones pricing below zero are added and the solve
#'   repeated, so each solve is optimal over every pair.
#'   The distance range the tier weights are built on is read in one pass over
#'   the pairs. The result carries a `search` record. "auto" never selects it,
#'   and the heuristic engine does not take it.
#'
#' @return A `matching_result` object. Beyond the fields every matching carries
#'   it holds:
#'   \itemize{
#'     \item `cardinality` - the report: `n_matched`, `best_possible`, `gap`,
#'       `gap_fraction`, `certified`, `stopped_on`, `n_nodes`, and the state of
#'       every stated constraint. See [print.cardinality_report()].
#'     \item `certificate` - present when the search certified optimality, with
#'       `arithmetic = "exact"`: the bounds, the comparisons between them and
#'       the matched sample's objective and constraint values it rests on are
#'       all decided exactly.
#'     \item `potentials` - the dual potentials of the network solve the
#'       matched sample came from, a list with elements `left` and `right`
#'       holding one value per unit, named by id, in distance terms: the
#'       reduced cost of a pair is its distance less the two, with the tier
#'       weights already folded in. Under `engine = "flow"` that solve is the
#'       whole problem, and the potentials certify the matched sample as its
#'       optimum. Under branch and bound it is the solve that pairs the
#'       selected units, and the potentials certify that pairing as the
#'       cheapest one for those units; the bound on the whole problem is
#'       `cardinality$best_possible`. Present when that solve was certified.
#'     \item `status` - `"optimal"`, `"iteration_limit"`, or `"heuristic"`.
#'     \item `info$engine` - the engine that answered.
#'   }
#'   `info$pruning_iterations` and `info$pairs_removed` are carried by
#'   `engine = "heuristic"`.
#'
#' @details
#' Cardinality matching (Zubizarreta 2012) asks for the largest matched sample
#' that satisfies stated balance constraints, rather than the closest one. The
#' constraints come in two kinds, and which kinds are stated decides how the
#' problem is solved.
#'
#' Fine and refined covariate balance are representable in the matching network
#' itself (Rosenbaum, Ross and Silber 2007; Pimentel, Kelz, Silber and
#' Rosenbaum 2015): every category becomes a node, and a single min-cost flow
#' solve returns the largest balanced sample together with a dual certificate
#' of its optimality, at polynomial cost. `max_std_diff` defaults to `Inf`,
#' stating no moment constraint, so a call asking for fine or refined balance
#' alone takes this path and comes back certified:
#'
#' ```
#' cardinality_match(left, right, vars, fine = "region")
#' ```
#'
#' Linear moment constraints, bounds on a standardized or mean difference, do
#' not fit in the network. Summed over the matched pairs, such a bound is a
#' linear constraint on which units are matched, never on how they are paired,
#' so `engine = "branch_bound"` searches over unit selections: an integer
#' programme with one 0/1 variable per unit and a few rows, solved by branch and
#' bound on its linear relaxation. A finite `max_std_diff` states one such row
#' per variable and per direction, so it is what moves a call onto this path.
#'
#' The objective is lexicographic, and the search settles it one stage at a
#' time. It first finds the most matched units the constraints admit, then the
#' least imbalance at each refined level, coarsest first, and last the least
#' total distance. A pair is never added at the cost of a match and never
#' dropped to shorten one. The distance stage reads the cheapest pairing of a
#' selection off the balance network and adds a cut from the potentials of that
#' solve (Benders decomposition), and when calipers or `max_distance` forbid
#' pairs, a selection whose units cannot all be paired adds a Hall-condition
#' row instead.
#'
#' The report says how the search ended. `certified` is `TRUE` only when every
#' stage closed, and `gap` says how many matched units separate the answer from
#' the bound when the first stage did not. Every stopping path returns a matched
#' set that satisfies every stated constraint, together with a bound valid for
#' the whole problem. When the distance stage stops on the budget, the matched
#' sample is a largest balanced one, with `gap` zero, whose total distance is
#' the smallest the search reached.
#'
#' The certificate carries no tolerance. Each bound is a weak-duality bound read
#' from the relaxation's duals in exact arithmetic or with a rigorous rounding
#' margin, so it holds whatever the simplex returned, and every selection is
#' checked against the constraints exactly before it is accepted.
#'
#' How long the search runs depends on how far the relaxation sits from the
#' best integer selection. With continuous covariates the relaxation's bound on
#' the number of matched units is usually within one unit of the optimum, and
#' the search closes at its first node when it finds a selection that reaches
#' it. When the optimum lies one unit below that bound, proving it takes many
#' more nodes, and the report shows the incumbent beside a bound one unit
#' above it. Set `node_limit` and `time_limit` to a budget you are willing to
#' spend, and read `stopped_on` and `gap` to see what the budget bought.
#'
#' `engine = "heuristic"` runs a pruning loop instead: a full match, then
#' repeated deletion of the pairs carrying the worst variable's imbalance. Its
#' properties follow from the loop. It starts from a full match and deletes
#' pairs, and never re-adds one, so it cannot recover from an over-aggressive
#' deletion. It never maximizes cardinality, it only shrinks a starting match.
#' It considers one variable per iteration, the current worst, so balance on
#' the others is incidental. It computes no bound, so it cannot say how far its
#' answer sits from the largest balanced sample; `best_possible` and `gap` are
#' `NA` and `certified` is `FALSE`.
#'
#' @references
#' Zubizarreta, J. R. (2012). Using mixed integer programming for matching in
#' an observational study of kidney failure after surgery. *Journal of the
#' American Statistical Association*, 107(500), 1360-1371.
#'
#' Rosenbaum, P. R., Ross, R. N. and Silber, J. H. (2007). Minimum distance
#' matched sampling with fine balance in an observational study of treatment
#' for ovarian cancer. *Journal of the American Statistical Association*,
#' 102(477), 75-83.
#'
#' Pimentel, S. D., Kelz, R. R., Silber, J. H. and Rosenbaum, P. R. (2015).
#' Large, sparse optimal matching with refined covariate balance in an
#' observational study of the health outcomes produced by new surgeons.
#' *Journal of the American Statistical Association*, 110(510), 515-527.
#'
#' @examples
#' set.seed(42)
#' left <- data.frame(id = 1:20, x = rnorm(20), y = rnorm(20),
#'                    region = rep(c("A", "B"), length.out = 20))
#' right <- data.frame(id = 21:50, x = rnorm(30, 0.5), y = rnorm(30, 0.3),
#'                     region = rep(c("A", "B"), length.out = 30))
#'
#' # Exact fine balance on region, no moment constraint: one flow solve,
#' # answered with a certificate.
#' fit <- cardinality_match(left, right, vars = c("x", "y"),
#'                          fine = "region")
#' fit$cardinality
#'
#' # A standardized-difference bound as well: the same match, searched over
#' # unit selections under a small node budget.
#' bb <- cardinality_match(left, right, vars = c("x", "y"),
#'                         fine = "region", max_std_diff = 0.1,
#'                         node_limit = 25L)
#' bb$cardinality
#'
#' @seealso [match_couples()] for distance-minimizing matching,
#'   [balance_diagnostics()] for reading balance off any matched sample.
#' @export
cardinality_match <- function(left, right, vars,
                              fine = NULL,
                              refined = NULL,
                              refined_exact = 1L,
                              moments = NULL,
                              max_std_diff = Inf,
                              engine = c("auto", "flow", "branch_bound",
                                         "heuristic"),
                              distance = "euclidean",
                              weights = NULL,
                              scale = FALSE,
                              auto_scale = FALSE,
                              sigma = NULL,
                              max_distance = Inf,
                              calipers = NULL,
                              block_id = NULL,
                              left_id = NULL,
                              right_id = NULL,
                              time_limit = 30,
                              node_limit = 500L,
                              method = "auto",
                              max_iter = 100L,
                              batch_fraction = 0.1,
                              memory_mode = "auto") {

  engine <- match.arg(engine)

  if (!is.null(block_id)) {
    blocked <- .cardinality_blocks(left, right, block_id, calipers)
    left <- blocked$left
    right <- blocked$right
    calipers <- blocked$calipers
  }

  if (identical(engine, "heuristic")) {
    if (identical(memory_mode, "implicit")) {
      stop("engine = \"heuristic\" does not support memory_mode = \"implicit\": ",
           "its pruning loop starts from a complete match over the cost matrix. ",
           "Use engine = \"flow\" or \"branch_bound\".", call. = FALSE)
    }
    .cardinality_reject_args(
      list(fine = !missing(fine), refined = !missing(refined),
           refined_exact = !missing(refined_exact),
           moments = !missing(moments), node_limit = !missing(node_limit),
           time_limit = !missing(time_limit)),
      engine = "heuristic", belongs = "the flow and branch and bound engines")
    result <- .cardinality_prune(
      left, right, vars = vars, max_std_diff = max_std_diff,
      distance = distance, weights = weights, scale = scale,
      auto_scale = auto_scale, sigma = sigma,
      max_distance = max_distance, calipers = calipers,
      left_id = left_id, right_id = right_id,
      method = method, max_iter = max_iter, batch_fraction = batch_fraction
    )
    result$cardinality <- .cardinality_heuristic_report(result$pairs,
                                                        max_std_diff)
    result$certificate <- NULL
    result$status <- "heuristic"
    result$info$engine <- "heuristic"
    return(result)
  }

  .cardinality_reject_args(
    list(method = !missing(method), max_iter = !missing(max_iter),
         batch_fraction = !missing(batch_fraction)),
    engine = engine, belongs = "the pruning heuristic")

  # `fine` and `refined` both name the partition balance is required on, so
  # they are alternatives; taking one and dropping the other would drop a
  # constraint the caller stated.
  if (!is.null(fine) && !is.null(refined)) {
    stop("`fine` and `refined` both state the partition balance is required ",
         "on. State one: `fine` for exact balance on a single ",
         "cross-classification, `refined` for a nested hierarchy.",
         call. = FALSE)
  }
  if (!is.null(fine)) {
    if (!missing(refined_exact) &&
        !identical(as.integer(refined_exact), 1L)) {
      stop("`fine` states exact balance on one partition, so `refined_exact` ",
           "is 1 for it. Use `refined` to state a hierarchy with a different ",
           "number of exact levels.", call. = FALSE)
    }
    refined <- list(.balance_columns(fine, "fine"))
    refined_exact <- 1L
  }

  validate_matching_inputs(left, right, vars)
  weights <- validate_weights(weights, vars)
  calipers <- validate_calipers(calipers, intersect(names(left), names(right)))

  if (auto_scale) {
    preproc <- preprocess_matching_vars(
      left, right, vars,
      auto_scale = TRUE,
      scale_method = if (identical(scale, FALSE)) "auto" else scale,
      check_health = TRUE,
      remove_problematic = TRUE,
      verbose = TRUE
    )
    vars <- preproc$vars
    if (preproc$scaling_method != "none") {
      scale <- preproc$scaling_method
    }
  }

  left_ids <- extract_ids(left, "left", left_id, warn_synthetic = TRUE)
  right_ids <- extract_ids(right, "right", right_id, warn_synthetic = TRUE)

  # The moment rows decide which engine can answer, so they are normalized
  # before dispatch rather than inside it.
  specs <- .moment_specs(moments = moments, max_std_diff = max_std_diff,
                         vars = vars, left = left, right = right)
  if (identical(engine, "flow") && length(specs)) {
    stop("engine = \"flow\" is a single network solve, which represents fine ",
         "and refined balance but not the ", length(specs),
         " moment row(s) stated here. Use max_std_diff = Inf and no ",
         "`moments` for the flow engine, or engine = \"branch_bound\" to ",
         "search under the moment constraints.", call. = FALSE)
  }
  if (identical(engine, "branch_bound") && !length(specs)) {
    stop("engine = \"branch_bound\" searches over moment constraints, and ",
         "none are stated. State `moments` or a finite `max_std_diff`, or ",
         "use engine = \"flow\", which answers fine and refined balance with ",
         "a certificate.", call. = FALSE)
  }

  cost <- build_cost_matrix(left, right, vars, distance, weights, scale,
                            sigma = sigma, memory_mode = memory_mode,
                            caller_supports_lazy = FALSE,
                            caller_supports_implicit = TRUE)
  cost <- apply_all_constraints(cost, left, right, max_distance, calipers)

  report <- .cardinality_solve(
    left, right, cost,
    refined = refined, exact = refined_exact,
    moments = moments, max_std_diff = max_std_diff, vars = vars,
    node_limit = node_limit, time_limit = time_limit
  )

  .cardinality_result(report, left, right, vars, left_ids, right_ids,
                      distance = distance, max_std_diff = max_std_diff)
}

# A block restriction is a caliper of width 1/2 on integer group codes: two
# units of the same group differ by 0, of different groups by at least 1. The
# codes ride along as a column of both frames, so the dense cost matrix, the
# implicit cost spec, the Hall rows and the heuristic's match all forbid
# cross-group pairs through the caliper path they already share.
.cardinality_blocks <- function(left, right, block_id, calipers) {
  if (!is.character(block_id) || length(block_id) != 1L || is.na(block_id)) {
    stop("`block_id` is the name of one grouping column.", call. = FALSE)
  }
  for (side in list(list("left", left), list("right", right))) {
    if (!block_id %in% names(side[[2]])) {
      stop("`block_id` column '", block_id, "' is not in `", side[[1]], "`.",
           call. = FALSE)
    }
    if (anyNA(side[[2]][[block_id]])) {
      stop("`block_id` column '", block_id, "' has missing values in `",
           side[[1]], "`: each unit needs a group.", call. = FALSE)
    }
  }
  code_col <- ".couplr_block"
  if (code_col %in% c(names(left), names(right))) {
    stop("Column '", code_col, "' is reserved for the block codes of ",
         "`block_id`; rename it.", call. = FALSE)
  }
  lv <- union(as.character(left[[block_id]]), as.character(right[[block_id]]))
  left[[code_col]] <- match(as.character(left[[block_id]]), lv)
  right[[code_col]] <- match(as.character(right[[block_id]]), lv)
  list(left = left, right = right,
       calipers = c(calipers, stats::setNames(0.5, code_col)))
}

#' Assemble a matching_result from a cardinality report
#'
#' @param report A `cardinality_report` from `.cardinality_solve()`.
#' @param left,right The data frames the match was solved on.
#' @param vars The matching variables, for the per-variable difference columns.
#' @param left_ids,right_ids The ids the pairs are keyed on.
#' @param distance The distance metric the cost matrix was built from.
#' @param max_std_diff The standardized-difference bound the call stated.
#'
#' @return A `matching_result` carrying `cardinality`, `status`, `info$engine`,
#'   and a `certificate` when the search certified optimality.
#' @keywords internal
.cardinality_result <- function(report, left, right, vars, left_ids, right_ids,
                                distance = "euclidean", max_std_diff = NULL) {
  rows <- report$pairs$left
  cols <- report$pairs$right
  pairs <- .pairs_tibble(left, right, left_ids, right_ids,
                         rows, cols, report$pairs$distance, vars)

  info <- list(
    method = "cardinality",
    engine = report$engine,
    vars = vars,
    n_matched = nrow(pairs),
    total_distance = report$total_distance,
    distance_metric = if (is.function(distance)) "custom" else distance,
    n_left = nrow(left),
    n_right = nrow(right),
    max_std_diff_target = max_std_diff
  )
  # Maximizing cardinality under balance constraints leaves focal units out, so
  # what the design identifies moves with them.
  info[c("estimand", "focal", "focal_discarded")] <-
    design_estimand(nrow(left), report$n_left_matched)

  result <- list(
    pairs = pairs,
    unmatched = list(
      left = setdiff(left_ids, as.character(pairs$left_id)),
      right = setdiff(right_ids, as.character(pairs$right_id))
    ),
    info = info,
    cardinality = report,
    status = report$status
  )
  if (!is.null(report$search)) {
    result$search <- report$search
  }
  if (isTRUE(report$certified)) {
    result$certificate <- structure(list(
      certified_optimal = TRUE,
      n_matched = report$n_matched,
      best_possible = report$best_possible,
      gap = report$gap,
      arithmetic = "exact",
      report = report
    ), class = "cardinality_certificate")
  }
  if (!is.null(report$potentials)) {
    result$potentials <- list(
      left = stats::setNames(as.numeric(report$potentials$u),
                             as.character(left_ids)),
      right = stats::setNames(as.numeric(report$potentials$v),
                              as.character(right_ids))
    )
  }

  structure(result, class = c("matching_result", "couplr_result"))
}
