# Tests (27): FFTrees integration (via FFTrees_riskyr())
# 2026 12 04
# ------------------------------------------------------

# Caveat: This file only tests the INPUT GUARD of FFTrees_riskyr(),
# which does not require 'FFTrees' as an external package.
# The conversion code is excluded from coverage (nocov). Testing the actual conversion of an
# 'FFTrees' object into a riskyr scenario requires building one via FFTrees::FFTrees(),
# which would require declaring 'FFTrees' in the Suggests field of DESCRIPTION
# (and guarding the test with skip_if_not_installed("FFTrees")).


test_that("FFTrees_riskyr() rejects a non-FFTrees object", {

  expect_error(FFTrees_riskyr(x = 42),                "FFTrees object")
  expect_error(FFTrees_riskyr(x = list(trees = 1)),   "FFTrees object")
  expect_error(FFTrees_riskyr(x = data.frame(a = 1)), "FFTrees object")

})


# ----------
# eof.
