# ==============================================================================
# Tests for Coarsened Exact Matching
# ==============================================================================

test_that("cem_match basic usage works", {
  set.seed(42)
  left <- data.frame(
    id = 1:20,
    age = rnorm(20, 40, 10),
    income = rnorm(20, 50000, 10000)
  )
  right <- data.frame(
    id = 21:60,
    age = rnorm(40, 42, 10),
    income = rnorm(40, 52000, 10000)
  )

  result <- cem_match(left, right, vars = c("age", "income"))

  expect_s3_class(result, "cem_result")
  expect_s3_class(result, "couplr_result")
  expect_true(all(c("id", "side", "stratum", "weight") %in%
                    names(result$matched)))
  expect_true(result$info$n_matched_strata > 0)
})


test_that("cem_match with custom cutpoints works", {
  left <- data.frame(id = 1:10, age = c(20, 25, 30, 35, 40,
                                          45, 50, 55, 60, 65))
  right <- data.frame(id = 11:20, age = c(22, 27, 32, 37, 42,
                                            47, 52, 57, 62, 67))

  result <- cem_match(left, right, vars = "age",
                      cutpoints = list(age = c(30, 50)))

  expect_s3_class(result, "cem_result")
  expect_true(result$info$n_matched_strata > 0)
})


test_that("cem_match integer n_bins works", {
  set.seed(42)
  left <- data.frame(id = 1:20, x = rnorm(20))
  right <- data.frame(id = 21:40, x = rnorm(20))

  result <- cem_match(left, right, vars = "x", n_bins = 3)
  expect_s3_class(result, "cem_result")
})


test_that("cem_match with grouping variable works", {
  set.seed(42)
  left <- data.frame(
    id = 1:20,
    age = rnorm(20, 40, 10),
    site = rep(c("A", "B"), 10)
  )
  right <- data.frame(
    id = 21:60,
    age = rnorm(40, 42, 10),
    site = rep(c("A", "B"), 20)
  )

  result <- cem_match(left, right, vars = "age", grouping = "site")

  expect_s3_class(result, "cem_result")
  # Strata should incorporate the site variable
  expect_true(result$info$n_strata > 0)
})


test_that("cem_match weights are correct", {
  # Simple case: 2 left and 4 right in same stratum
  left <- data.frame(id = 1:2, x = c(1.0, 1.5))
  right <- data.frame(id = 3:6, x = c(1.1, 1.2, 1.3, 1.4))

  # Use wide bins to ensure all fall in same stratum
  result <- cem_match(left, right, vars = "x", n_bins = 1)

  matched <- result$matched
  left_matched <- matched[matched$side == "left" & matched$weight > 0, ]
  right_matched <- matched[matched$side == "right" & matched$weight > 0, ]

  # Left should have weight 1
  expect_true(all(left_matched$weight == 1))

  # Right should have weight n_left/n_right = 2/4 = 0.5
  expect_true(all(abs(right_matched$weight - 0.5) < 1e-10))
})


test_that("cem_match keep='matched' drops unmatched", {
  left <- data.frame(id = 1:5, x = c(1, 2, 3, 100, 200))
  right <- data.frame(id = 6:10, x = c(1.5, 2.5, 3.5, 4.5, 5.5))

  result_all <- cem_match(left, right, vars = "x", keep = "all")
  result_matched <- cem_match(left, right, vars = "x", keep = "matched")

  # 'matched' should have fewer or equal rows

  expect_true(nrow(result_matched$matched) <= nrow(result_all$matched))
  # 'matched' should have no zero weights
  expect_true(all(result_matched$matched$weight > 0))
})


test_that("cem_match strata_summary is correct", {
  set.seed(42)
  left <- data.frame(id = 1:10, x = rnorm(10))
  right <- data.frame(id = 11:20, x = rnorm(10))

  result <- cem_match(left, right, vars = "x")

  expect_true(all(c("stratum", "n_left", "n_right", "matched") %in%
                    names(result$strata_summary)))
  # Total counts should match
  expect_equal(sum(result$strata_summary$n_left), nrow(left))
  expect_equal(sum(result$strata_summary$n_right), nrow(right))
})


test_that("cem_match print method works", {
  set.seed(42)
  left <- data.frame(id = 1:10, x = rnorm(10))
  right <- data.frame(id = 11:20, x = rnorm(10))

  result <- cem_match(left, right, vars = "x")
  expect_output(print(result), "coarsened exact matching")
  expect_output(print(summary(result)), "Strata")
  expect_equal(glance(result)$design, "coarsened exact")
})


test_that("cem_match validates inputs", {
  left <- data.frame(id = 1:3, x = 1:3)
  right <- data.frame(id = 4:6, x = 4:6)

  expect_error(cem_match("not_df", right, vars = "x"),
               "must be data frames")
  expect_error(cem_match(left, right, vars = NULL),
               "vars must be specified")
  expect_error(cem_match(left, right, vars = "x", keep = "invalid"),
               "keep must be")
  expect_error(cem_match(left, right, vars = "missing_var"),
               "not found in left")
})


test_that("cem_match with categorical variables works", {
  left <- data.frame(
    id = 1:10,
    x = factor(c("A", "A", "B", "B", "C", "A", "B", "C", "A", "B"))
  )
  right <- data.frame(
    id = 11:20,
    x = factor(c("A", "B", "C", "A", "B", "C", "A", "B", "A", "C"))
  )

  result <- cem_match(left, right, vars = "x")
  expect_s3_class(result, "cem_result")
  expect_true(result$info$n_matched_strata > 0)
})

# ------------------------------------------------------------------------------
# Missing values in the matching variables
# ------------------------------------------------------------------------------

cem_na_fixture <- function() {
  list(
    left = data.frame(id = 1:4, age = c(30, NA, 50, NA),
                      sex = c("f", "m", NA, "m")),
    right = data.frame(id = 5:9, age = c(31, NA, 49, 52, NA),
                       sex = c("f", "m", NA, "f", "m"))
  )
}

test_that("cem_match() stops on missing values by default", {
  f <- cem_na_fixture()
  expect_error(cem_match(f$left, f$right, vars = "age", grouping = "sex"),
               "Missing values \\(NA\\) in the matching variables of 3 left and 3 right unit\\(s\\): age, sex")
  expect_error(cem_match(f$left, f$right, vars = "age"),
               "2 left and 2 right unit\\(s\\): age\\.")
  expect_error(cem_match(f$left, f$right, vars = "age", na_action = "keep"),
               "should be one of")
})

test_that("na_action = 'prune' leaves units with missing values unmatched", {
  f <- cem_na_fixture()
  res <- cem_match(f$left, f$right, vars = "age", grouping = "sex",
                   na_action = "prune")
  m <- res$matched
  incomplete <- c("2", "3", "4", "6", "7", "9")
  expect_true(all(m$weight[m$id %in% incomplete] == 0))
  expect_true(all(is.na(m$stratum[m$id %in% incomplete])))
  expect_equal(m$weight[m$id == "1"], 1)
  expect_equal(m$weight[m$id == "5"], 1)
  expect_false(anyNA(res$strata_summary$stratum))
  expect_equal(res$info$n_matched_left, 1)
  expect_equal(res$info$n_pruned_left, 3)
  expect_equal(res$info$n_missing_left, 3)
  expect_equal(res$info$n_missing_right, 3)

  matched_only <- cem_match(f$left, f$right, vars = "age", grouping = "sex",
                            na_action = "prune", keep = "matched")
  expect_setequal(matched_only$matched$id, c("1", "5"))

  # The complete units get the strata they get without the incomplete ones.
  complete <- cem_match(f$left[1, ], f$right[c(1, 4), ], vars = "age",
                        grouping = "sex", cutpoints = list(age = c(35, 45, 50)))
  pruned <- cem_match(f$left, f$right, vars = "age", grouping = "sex",
                      cutpoints = list(age = c(35, 45, 50)),
                      na_action = "prune")
  expect_equal(pruned$matched[pruned$matched$id %in% c("1", "5", "8"), ],
               complete$matched)
})

test_that("na_action = 'prune' with no complete unit matches nothing", {
  f <- cem_na_fixture()
  res <- cem_match(f$left[c(2, 4), ], f$right[c(2, 5), ], vars = "age",
                   na_action = "prune")
  expect_equal(res$info$n_matched_left, 0)
  expect_equal(res$info$n_strata, 0)
  expect_true(all(res$matched$weight == 0))
})

test_that("na_action = 'match' gives missing a level of its own", {
  f <- cem_na_fixture()
  res <- cem_match(f$left, f$right, vars = "age", grouping = "sex",
                   na_action = "match")
  m <- res$matched
  expect_identical(m$stratum[m$id == "2"], "<missing>|m")
  expect_identical(m$stratum[m$id == "2"], m$stratum[m$id == "6"])
  expect_gt(m$weight[m$id == "6"], 0)

  # A category spelled "NA" is not the missing level.
  left <- data.frame(id = 1:2, g = c("NA", NA))
  right <- data.frame(id = 3:4, g = c(NA, "NA"))
  lab <- cem_match(left, right, vars = "g", na_action = "match")$matched
  expect_identical(lab$stratum[lab$id == "1"], lab$stratum[lab$id == "4"])
  expect_identical(lab$stratum[lab$id == "2"], lab$stratum[lab$id == "3"])
  expect_false(lab$stratum[lab$id == "1"] == lab$stratum[lab$id == "2"])
})

test_that("complete data gives the same result under every na_action", {
  set.seed(3)
  left <- data.frame(id = 1:15, age = rnorm(15, 40, 8))
  right <- data.frame(id = 16:50, age = rnorm(35, 42, 8))
  base <- cem_match(left, right, vars = "age")
  for (action in c("prune", "match")) {
    other <- cem_match(left, right, vars = "age", na_action = action)
    expect_equal(other$matched, base$matched)
    expect_equal(other$strata_summary, base$strata_summary)
  }
})
