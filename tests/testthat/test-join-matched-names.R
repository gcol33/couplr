# join_matched() output carries every column under one name.

join_fixture <- function() {
  left <- data.frame(id = 1:4, age = c(30, 40, 50, 60), inc = c(1, 2, 3, 4))
  right <- data.frame(id = 5:10, age = c(31, 39, 52, 58, 70, 20),
                      inc = c(1, 2, 3, 4, 5, 6))
  list(left = left, right = right,
       res = match_couples(left, right, vars = "age"))
}

test_that("suffixes that do not tell the two sides apart are an error", {
  f <- join_fixture()
  expect_error(join_matched(f$res, f$left, f$right, suffix = c("", "")),
               "column name\\(s\\) twice: age, inc")
  expect_error(join_matched(f$res, f$left, f$right, suffix = c("_x", "_x")),
               "age_x, inc_x")
  expect_error(join_matched(f$res, f$left, f$right, suffix = c(NA, "_r")),
               "suffix must be a character vector of length 2")
  expect_error(join_matched(f$res, f$left, f$right, suffix = c(1, 2)),
               "suffix must be a character vector of length 2")
})

test_that("one empty suffix is fine while the names stay distinct", {
  f <- join_fixture()
  out <- join_matched(f$res, f$left, f$right, suffix = c("", "_r"))
  expect_identical(names(out), c("pair_id", "left_id", "right_id", "distance",
                                 ".age_diff", "age", "inc", "age_r", "inc_r"))
  expect_equal(out$age, f$left$age[match(out$left_id, f$left$id)])
  expect_equal(out$age_r, f$right$age[match(out$right_id, f$right$id)])
})

test_that("a data column that would take a pair column's name is an error", {
  f <- join_fixture()
  left <- transform(f$left, distance = 1, pair_id = 99L)
  right <- transform(f$right, distance = 2, pair_id = 98L)
  res <- match_couples(left, right, vars = "age")

  with_suffix <- join_matched(res, left, right)
  expect_false(anyDuplicated(names(with_suffix)) > 0)
  expect_true(all(c("pair_id", "distance", "distance_left", "distance_right",
                    "pair_id_left", "pair_id_right") %in% names(with_suffix)))
  expect_equal(with_suffix$pair_id, seq_len(nrow(res$pairs)))
  expect_equal(with_suffix$distance, res$pairs$distance)
  expect_true(all(with_suffix$distance_left == 1))

  expect_error(join_matched(res, left, right, suffix = c("", "_r")),
               "column name\\(s\\) twice: distance, pair_id")

  # A pair column that is left out frees its name.
  out <- join_matched(res, left, right, suffix = c("", "_r"),
                      include_distance = FALSE, include_pair_id = FALSE)
  expect_true(all(out$distance == 1))
  expect_true(all(out$pair_id == 99L))
  expect_true(all(out$distance_r == 2))
})
