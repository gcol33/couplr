# Pair arcs carry the distances as given, so two distances one ulp apart stay
# apart in the network, and a certified selection is optimal for the distances
# themselves.

ulp_units <- function() {
  e <- .Machine$double.eps
  list(left = data.frame(id = c("L1", "L2"), x = c(0, 0), g = "A"),
       right = data.frame(id = c("R1", "R2", "R3"),
                          x = c(e / 2, 1 + 3 * e, 1 + 2 * e), g = "A"))
}

ulp_check <- function(fit, u) {
  cost <- as.matrix(compute_distances(u$left, u$right, vars = "x"))
  pairs <- as.data.frame(fit)
  expect_identical(nrow(pairs), 2L)
  expect_setequal(pairs$right_id, c("R1", "R3"))
  i <- match(pairs$left_id, u$left$id)
  j <- match(pairs$right_id, u$right$id)
  expect_identical(pairs$distance, cost[cbind(i, j)])
  idx <- j[order(i)]
  expect_true(verify_assignment(idx, cost, tol = 0)$certified_optimal)
}

test_that("fine balance keeps distances one ulp apart", {
  u <- ulp_units()
  fit <- cardinality_match(u$left, u$right, vars = "x", fine = "g")
  expect_true(isTRUE(certificate(fit)$certified_optimal))
  ulp_check(fit, u)
})

test_that("a moment search keeps distances one ulp apart", {
  u <- ulp_units()
  fit <- suppressWarnings(cardinality_match(u$left, u$right, vars = "x",
                                            refined = "g", max_std_diff = 1e6))
  ulp_check(fit, u)
})

test_that("negative distances give the brute-force optimum", {
  set.seed(31)
  for (rep in 1:20) {
    cost <- matrix(round(stats::rnorm(12), 2), 3, 4)
    hier <- .refined_hierarchy(data.frame(g = rep("a", 3)),
                               data.frame(g = rep("a", 4)), "g")
    built <- .balance_flow_problem(cost, hier)
    sol <- .cardinality_flow(built)
    perms <- as.matrix(expand.grid(1:4, 1:4, 1:4))
    perms <- perms[apply(perms, 1, function(p) !anyDuplicated(p)), ]
    best <- min(apply(perms, 1, function(p) sum(cost[cbind(1:3, p)])))
    expect_true(sol$certified)
    expect_identical(sol$read$n_pairs, 3L)
    expect_equal(sol$read$total_distance, best)
  }
})
