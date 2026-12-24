# Long-format input names a cell once per row; a pair listed with two costs
# has no cost.

test_that("a pair listed with different costs is an error in lap_solve()", {
  df <- data.frame(source = c(1, 1, 1, 2, 2), target = c(1, 1, 2, 1, 2),
                   cost = c(100, 1, 5, 5, 100))
  expect_error(lap_solve(df, source, target, cost),
               "listed more than once with different costs: \\(1, 1\\)")
  # The answer no longer depends on the order of the rows.
  expect_error(lap_solve(df[c(2, 1, 3, 4, 5), ], source, target, cost),
               "listed more than once")
})

test_that("a pair listed with different costs is an error in lap_solve_kbest()", {
  df <- data.frame(source = c("a", "a", "a", "b", "b"),
                   target = c("x", "x", "y", "x", "y"),
                   cost = c(100, 1, 5, 5, 100))
  expect_error(lap_solve_kbest(df, k = 2, source, target, cost),
               "listed more than once with different costs: \\(a, x\\)")
})

test_that("rows that repeat a pair with the same cost are read once", {
  df <- data.frame(source = c(1, 1, 2, 2), target = c(1, 2, 1, 2),
                   cost = c(1, 5, 5, 1))
  once <- lap_solve(df, source, target, cost)
  twice <- lap_solve(rbind(df, df[c(1, 4), ]), source, target, cost)
  expect_equal(as.data.frame(twice), as.data.frame(once))
  expect_equal(get_total_cost(twice), 2)

  with_na <- data.frame(source = c(1, 1, 1, 2, 2), target = c(1, 2, 2, 1, 2),
                        cost = c(1, NA, NA, 5, 1))
  expect_equal(get_total_cost(lap_solve(with_na, source, target, cost)), 2)
  conflict_na <- data.frame(source = c(1, 1, 1, 2, 2), target = c(1, 2, 2, 1, 2),
                            cost = c(1, NA, 3, 5, 1))
  expect_error(lap_solve(conflict_na, source, target, cost),
               "different costs: \\(1, 2\\)")
})

test_that("the message lists at most five conflicting pairs and counts them", {
  df <- data.frame(source = rep(1:7, each = 2), target = rep(1:7, each = 2),
                   cost = rep(c(1, 2), 7))
  expect_error(lap_solve(df, source, target, cost),
               "7 \\(source, target\\) pair\\(s\\).*\\(7 in total\\)")
})
