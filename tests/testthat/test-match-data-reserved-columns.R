# match_data() writes treatment, weights, subclass and distance. Data that
# already has columns of those names keeps its shape, and the caller is told.

test_that("match_data() on a subclass result survives reserved column names", {
  set.seed(5)
  n <- 60
  dat <- data.frame(id = seq_len(n), age = rnorm(n, 40, 10), inc = rnorm(n))
  dat$treated <- rbinom(n, 1, plogis((dat$age - 40) / 10))
  res <- subclass_match(treated ~ age + inc, dat, treatment = "treated",
                        n_subclasses = 3)
  clean <- match_data(res, data = dat)
  expect_gt(nrow(clean), 0)

  clash <- dat
  clash$subclass <- "mine"
  clash$ps <- 0.5
  clash$weight <- 7
  clash$weights <- 9
  clash$distance <- -1
  expect_warning(
    out <- match_data(res, data = clash),
    "already has column\\(s\\) named subclass, ps, weights, distance")
  expect_false(anyDuplicated(names(out)) > 0)
  expect_false(any(grepl("\\.[xy]$", names(out))))
  expect_equal(nrow(out), nrow(clean))
  expect_equal(out$weights, clean$weights)
  expect_equal(out$subclass, clean$subclass)
  expect_equal(out$distance, clean$distance)
  expect_equal(out$treatment, clean$treatment)
  # A column the output does not write is the caller's own.
  expect_true(all(out$weight == 7))
})

test_that("match_data() on a subclass result reads each unit through its id", {
  set.seed(6)
  n <- 40
  dat <- data.frame(id = sprintf("u%02d", sample(n)), age = rnorm(n, 40, 10))
  dat$treated <- rbinom(n, 1, 0.5)
  res <- subclass_match(treated ~ age, dat, treatment = "treated",
                        n_subclasses = 2)
  shuffled <- dat[sample(n), ]
  expect_no_warning(out <- match_data(res, data = shuffled))
  rec <- res$matched[match(out$id, res$matched$id), ]
  expect_equal(out$weights, rec$weight)
  expect_equal(out$subclass, rec$subclass)
  expect_equal(out$ps, unname(rec$ps))
  expect_equal(out$treatment, as.integer(rec$side == "left"))
  expect_equal(out$age, dat$age[match(out$id, dat$id)])
  expect_true(all(out$weights > 0))

  subset_out <- match_data(res, data = dat[1:10, ])
  expect_true(all(subset_out$id %in% dat$id[1:10]))
})

test_that("pair, full and CEM results warn when they replace a data column", {
  left <- data.frame(id = 1:4, age = c(30, 40, 50, 60), weights = 5,
                     treatment = TRUE)
  right <- data.frame(id = 5:10, age = c(31, 39, 52, 58, 70, 20), weights = 5,
                      treatment = FALSE)
  res <- match_couples(left, right, vars = "age")
  expect_warning(md <- match_data(res, left, right),
                 "already has column\\(s\\) named weights")
  expect_true(all(md$weights == 1))
  expect_identical(md$treatment, rep(c(1L, 0L), each = nrow(res$pairs)))

  expect_warning(match_data(cem_match(left, right, vars = "age", n_bins = 2),
                            left, right),
                 "named weights")
  expect_warning(match_data(full_match(left, right, vars = "age"), left, right),
                 "named weights")

  # Columns that already hold what the output writes are left without comment.
  left$weights <- NULL
  right$weights <- NULL
  expect_no_warning(match_data(res, left, right))
})
