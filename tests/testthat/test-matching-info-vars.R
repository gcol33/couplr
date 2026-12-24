# The matching variables travel with the result, so the verbs that take a
# result can default to them.

vars_fixture <- function() {
  set.seed(11)
  left <- data.frame(id = 1:8, age = rnorm(8, 40, 5), inc = rnorm(8),
                     y = rnorm(8), g = rep(c("a", "b"), 4))
  right <- data.frame(id = 9:30, age = rnorm(22, 42, 5), inc = rnorm(22),
                      y = rnorm(22), g = rep(c("a", "b"), 11))
  list(left = left, right = right)
}

test_that("match_couples() records its matching variables on every path", {
  f <- vars_fixture()
  vars <- c("age", "inc")
  calls <- list(
    default = list(),
    diagnostics = list(return_diagnostics = TRUE),
    greedy = list(method = "greedy"),
    blocked = list(block_id = "g"),
    ratio = list(ratio = 2L),
    replace = list(replace = TRUE)
  )
  for (name in names(calls)) {
    res <- suppressWarnings(do.call(
      match_couples, c(list(f$left, f$right, vars = vars), calls[[name]])))
    expect_identical(res$info$vars, vars, info = name)
  }
})

test_that("a result from a distance object records the object's variables", {
  f <- vars_fixture()
  d <- compute_distances(f$left, f$right, vars = c("age", "inc"))
  for (args in list(list(), list(method = "greedy"), list(ratio = 2L),
                    list(replace = TRUE), list(return_diagnostics = TRUE))) {
    res <- do.call(match_couples, c(list(d), args))
    expect_s3_class(res, "matching_result")
    expect_identical(res$info$vars, c("age", "inc"))
  }
})

test_that("replacement matching from a distance object is a full result", {
  f <- vars_fixture()
  d <- compute_distances(f$left, f$right, vars = c("age", "inc"))
  from_df <- match_couples(f$left, f$right, vars = c("age", "inc"),
                           replace = TRUE)
  from_obj <- match_couples(d, replace = TRUE)
  expect_s3_class(from_obj, c("matching_result", "couplr_result"), exact = TRUE)
  expect_identical(from_obj$status, from_df$status)
  expect_identical(from_obj$info$estimand, from_df$info$estimand)
  expect_true(from_obj$info$replace)
  expect_equal(from_obj$pairs$distance, from_df$pairs$distance)
  expect_identical(as.character(from_obj$pairs$right_id),
                   as.character(from_df$pairs$right_id))
})

test_that("balance_diagnostics() defaults to the matching variables", {
  f <- vars_fixture()
  res <- match_couples(f$left, f$right, vars = c("age", "inc"))
  bal <- balance_diagnostics(res, f$left, f$right)
  expect_identical(bal$var_stats$variable, c("age", "inc"))
  explicit <- balance_diagnostics(res, f$left, f$right, vars = c("age", "inc"))
  expect_equal(bal$var_stats, explicit$var_stats)

  d <- compute_distances(f$left, f$right, vars = "age")
  expect_identical(
    balance_diagnostics(match_couples(d), f$left, f$right)$var_stats$variable,
    "age")
})

test_that("as_matchit() builds its default formula from the matching variables", {
  f <- vars_fixture()
  res <- match_couples(f$left, f$right, vars = c("age", "inc"))
  mi <- as_matchit(res, f$left, f$right)
  expect_identical(all.vars(mi$formula), c("treatment", "age", "inc"))
  expect_identical(names(mi$X), c("age", "inc"))
})

test_that("ps_match() records the covariates of the score, not the score", {
  f <- vars_fixture()
  dat <- rbind(cbind(f$left, treated = 1L), cbind(f$right, treated = 0L))
  res <- ps_match(treated ~ age + inc, dat, treatment = "treated",
                  caliper_sd = 5)
  expect_identical(res$info$vars, c("age", "inc"))
  bal <- balance_diagnostics(res, f$left, f$right)
  expect_identical(bal$var_stats$variable, c("age", "inc"))

  model <- stats::glm(treated ~ age, data = dat, family = stats::binomial())
  from_model <- ps_match(data = dat, treatment = "treated", ps_model = model,
                         caliper_sd = 5)
  expect_identical(from_model$info$vars, "age")
})

test_that("subclass_match() reads its covariates from the model it used", {
  f <- vars_fixture()
  dat <- rbind(cbind(f$left, treated = 1L), cbind(f$right, treated = 0L))
  model <- stats::glm(treated ~ age, data = dat, family = stats::binomial())
  expect_identical(
    subclass_match(data = dat, treatment = "treated", ps_model = model,
                   n_subclasses = 2)$info$vars, "age")
  expect_identical(
    subclass_match(treated ~ age + inc, dat, treatment = "treated",
                   n_subclasses = 2)$info$vars, c("age", "inc"))
  expect_null(
    subclass_match(data = dat, treatment = "treated", ps = stats::fitted(model),
                   n_subclasses = 2)$info$vars)
})
