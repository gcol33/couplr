test_that("optimal solves on costs of large magnitude are certified exactly", {
  set.seed(42)
  for (method in c("auto", "jv", "hungarian")) {
    for (trial in 1:25) {
      n <- sample(3:6, 1)
      cost <- matrix(sample(1:4, n * n, replace = TRUE) * 1e15 + runif(n * n),
                     n, n)
      res <- assignment(cost, method = method, certify = TRUE)
      cert <- glance(certificate(res))
      expect_true(cert$certified, info = paste(method, trial))
      expect_identical(cert$arithmetic, "exact", info = paste(method, trial))
      expect_identical(cert$max_suboptimality, 0, info = paste(method, trial))
    }
  }
})

test_that("a certified total on large costs is the exact optimum", {
  set.seed(7)
  perms <- function(n) {
    if (n == 1L) return(matrix(1L, 1, 1))
    p <- perms(n - 1L)
    do.call(rbind, lapply(seq_len(n), function(k)
      cbind(k, ifelse(p >= k, p + 1L, p))))
  }
  all4 <- perms(4L)
  for (trial in 1:40) {
    a <- matrix(sample(1:3, 16, replace = TRUE), 4)
    r <- matrix(runif(16), 4)
    cost <- a * 1e15 + r
    res <- assignment(cost, certify = TRUE)
    col <- as.data.frame(res)$target
    key <- function(p) c(sum(a[cbind(1:4, p)]), sum(r[cbind(1:4, p)]))
    keys <- t(apply(all4, 1, key))
    best <- keys[order(keys[, 1], keys[, 2])[1], ]
    got <- key(col)
    expect_identical(got[1], best[1], info = trial)
    expect_lte(got[2], best[2] + 4 * 0.125, label = paste("trial", trial))
    expect_true(glance(certificate(res))$certified, info = trial)
  }
})

test_that("potentials far from optimal are not rescued on large costs", {
  set.seed(3)
  cost <- matrix(sample(1:4, 25, replace = TRUE) * 1e15 + runif(25), 5)
  ref <- assignment_duals(cost)
  pot <- potentials(ref)
  pot$u[1] <- pot$u[1] + 1e12
  cert <- verify_assignment(as.data.frame(ref)$col, cost, duals = pot)
  expect_false(glance(cert)$certified)
})
