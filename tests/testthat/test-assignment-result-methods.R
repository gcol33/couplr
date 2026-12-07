test_that("an assignment result has as.data.frame, tidy and glance methods", {
  set.seed(1)
  cost <- matrix(sample.int(100, 25, replace = TRUE), nrow = 5)
  res <- assignment(cost, certify = TRUE)
  pairs <- as.data.frame(res)
  expect_s3_class(pairs, "data.frame")
  expect_false(inherits(pairs, "lap_solve_result"))
  expect_identical(nrow(pairs), 5L)
  expect_equal(sum(cost[cbind(pairs$source, pairs$target)]), get_total_cost(res))
  expect_s3_class(generics::tidy(res), "tbl_df")
  g <- glance(res)
  expect_identical(names(g),
                   c("status", "total_cost", "n_matched", "method_used", "certified"))
  expect_identical(g$n_matched, 5L)
  expect_true(g$certified)
  expect_true(is.na(glance(assignment(cost))$certified))
})

test_that("a lap_solve() result converts to a plain data frame of its pairs", {
  cost <- matrix(c(4, 2, 5, 3, 3, 6, 7, 5, 4), nrow = 3)
  res <- lap_solve(cost)
  pairs <- as.data.frame(res)
  expect_identical(class(pairs), "data.frame")
  expect_identical(nrow(pairs), 3L)
  expect_identical(glance(res)$n_matched, 3L)
})

test_that("the total of a registered solver is computed from its matching", {
  wrong_total <- function(cost, maximize, ...) {
    list(match = seq_len(nrow(cost)), total_cost = -1)
  }
  register_lap_solver("wrong_total_test", wrong_total)
  on.exit(rm(list = "wrong_total_test", envir = couplr:::.lap_registry))
  cost <- matrix(c(1, 9, 9, 9, 1, 9, 9, 9, 1), nrow = 3)
  res <- assignment(cost, method = "wrong_total_test", certify = FALSE)
  expect_equal(get_total_cost(res), 3)
})

test_that("a tolerance conclusion is marked in the certificate summary", {
  cost <- matrix(c(1, 2, 2, 1) + 0, nrow = 2)
  cert <- verify_assignment(c(1L, 2L), cost,
                            duals = list(u = c(1, 1) - 1e-12, v = c(0, 0)),
                            arithmetic = "double")
  expect_true(glance(cert)$certified)
  expect_output(print(summary(cert)), "within tolerance")
})
