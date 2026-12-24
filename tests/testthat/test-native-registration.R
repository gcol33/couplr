test_that("native routines are reachable only through registered symbols", {
  dll <- unclass(getLoadedDLLs()[["couplr"]])
  expect_false(dll$dynamicLookup)
  # The field is part of a DLLInfo only in R versions that report it.
  skip_if(is.null(dll$forceSymbols), "DLLInfo has no forceSymbols field")
  expect_true(dll$forceSymbols)
})
