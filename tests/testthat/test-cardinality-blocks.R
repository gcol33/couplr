# cardinality_match(block_id = ): pairs form only within groups, in every
# engine and memory mode, and the restriction gives the same answer as a
# caliper of width 1/2 on numeric group codes.

block_units <- function(n, seed, prefix, shift = 0) {
  set.seed(seed)
  data.frame(id = paste0(prefix, seq_len(n)),
             x = stats::rnorm(n, shift), y = stats::rnorm(n, shift / 2),
             region = sample(c("A", "B"), n, replace = TRUE),
             site = sample(c("s1", "s2", "s3"), n, replace = TRUE))
}

block_key <- function(res) sort(paste(res$pairs$left_id, res$pairs$right_id))

expect_within_blocks <- function(res, left, right, col = "site") {
  expect_gt(nrow(res$pairs), 0L)
  lg <- left[[col]][match(res$pairs$left_id, left$id)]
  rg <- right[[col]][match(res$pairs$right_id, right$id)]
  expect_identical(lg, rg)
}

test_that("the flow engine pairs only within blocks, dense and implicit", {
  left <- block_units(30, 1, "L", shift = 0.5)
  right <- block_units(60, 2, "R")
  for (mode in c("dense", "implicit")) {
    res <- suppressWarnings(cardinality_match(
      left, right, vars = c("x", "y"), fine = "region", block_id = "site",
      engine = "flow", left_id = "id", right_id = "id", memory_mode = mode))
    expect_within_blocks(res, left, right)
    expect_true(isTRUE(res$cardinality$certified))
  }
})

test_that("dense and implicit agree under a block restriction", {
  left <- block_units(30, 3, "L", shift = 0.5)
  right <- block_units(60, 4, "R")
  args <- list(left, right, vars = c("x", "y"), fine = "region",
               block_id = "site", engine = "flow",
               left_id = "id", right_id = "id")
  dense <- suppressWarnings(do.call(cardinality_match,
                                    c(args, memory_mode = "dense")))
  loop <- suppressWarnings(do.call(cardinality_match,
                                   c(args, memory_mode = "implicit")))
  expect_identical(block_key(loop), block_key(dense))
  expect_identical(loop$cardinality$n_matched, dense$cardinality$n_matched)
})

test_that("block_id gives the answer of a 1/2 caliper on group codes", {
  left <- block_units(30, 5, "L", shift = 0.5)
  right <- block_units(60, 6, "R")
  lv <- union(left$site, right$site)
  left$code <- match(left$site, lv)
  right$code <- match(right$site, lv)
  for (engine in c("flow", "branch_bound")) {
    extra <- if (engine == "branch_bound") list(max_std_diff = 0.2) else list()
    common <- c(list(left, right, vars = c("x", "y"), fine = "region",
                     engine = engine, left_id = "id", right_id = "id"),
                extra)
    by_block <- suppressWarnings(do.call(cardinality_match,
                                         c(common, block_id = "site")))
    by_caliper <- suppressWarnings(do.call(
      cardinality_match, c(common, list(calipers = c(code = 0.5)))))
    expect_identical(block_key(by_block), block_key(by_caliper))
    expect_within_blocks(by_block, left, right)
  }
})

test_that("branch and bound pairs only within blocks", {
  left <- block_units(20, 7, "L", shift = 0.5)
  right <- block_units(40, 8, "R")
  res <- suppressWarnings(cardinality_match(
    left, right, vars = c("x", "y"), max_std_diff = 0.2, block_id = "site",
    engine = "branch_bound", left_id = "id", right_id = "id"))
  expect_within_blocks(res, left, right)
})

test_that("the heuristic pairs only within blocks", {
  left <- block_units(20, 9, "L", shift = 0.5)
  right <- block_units(40, 10, "R")
  res <- suppressWarnings(cardinality_match(
    left, right, vars = c("x", "y"), max_std_diff = 0.2, block_id = "site",
    engine = "heuristic", left_id = "id", right_id = "id"))
  expect_within_blocks(res, left, right)
})

test_that("block_id combines with a caliper the caller states", {
  left <- block_units(30, 11, "L", shift = 0.5)
  right <- block_units(60, 12, "R")
  res <- suppressWarnings(cardinality_match(
    left, right, vars = c("x", "y"), fine = "region", block_id = "site",
    calipers = c(x = 0.3), engine = "flow",
    left_id = "id", right_id = "id"))
  expect_within_blocks(res, left, right)
  dx <- abs(left$x[match(res$pairs$left_id, left$id)] -
              right$x[match(res$pairs$right_id, right$id)])
  expect_true(all(dx <= 0.3))
})

test_that("a factor and a character block column give the same match", {
  left <- block_units(30, 13, "L", shift = 0.5)
  right <- block_units(60, 14, "R")
  chr <- suppressWarnings(cardinality_match(
    left, right, vars = c("x", "y"), fine = "region", block_id = "site",
    engine = "flow", left_id = "id", right_id = "id"))
  left$site <- factor(left$site, levels = c("s3", "s1", "s2"))
  right$site <- factor(right$site)
  fct <- suppressWarnings(cardinality_match(
    left, right, vars = c("x", "y"), fine = "region", block_id = "site",
    engine = "flow", left_id = "id", right_id = "id"))
  expect_identical(block_key(fct), block_key(chr))
})

test_that("block_id is validated", {
  left <- block_units(10, 15, "L")
  right <- block_units(20, 16, "R")
  run <- function(l = left, r = right, b = "site") {
    cardinality_match(l, r, vars = c("x", "y"), fine = "region",
                      block_id = b, engine = "flow",
                      left_id = "id", right_id = "id")
  }
  expect_error(run(b = c("site", "region")), "one grouping column")
  expect_error(run(b = 1), "one grouping column")
  expect_error(run(b = "nope"), "not in `left`")
  r2 <- right
  r2$site <- NULL
  expect_error(run(r = r2), "not in `right`")
  l2 <- left
  l2$site[2] <- NA
  expect_error(run(l = l2), "missing values in `left`")
  l3 <- left
  l3$.couplr_block <- 1
  expect_error(run(l = l3), "reserved")
})
