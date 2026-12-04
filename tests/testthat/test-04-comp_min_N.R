# Tests (04): Minimum population size (comp_min_N())
# 2026 12 04
# --------------------------------------------------


test_that("comp_min_N() returns the minimum (power-of-10) N for a given min_freq", {

  expect_equal(comp_min_N(.10, .80, .90), 100)   # smallest cell = .02  -> N*.02 >= 1 -> 100
  expect_equal(comp_min_N(.50, .50, .50),  10)   # all cells = .25      -> N*.25 >= 1 ->  10
  expect_equal(comp_min_N(.10, .80, .90, min_freq = 10), 1000)  # larger min_freq -> larger N
  expect_equal(comp_min_N(.10, .80, .90, min_freq =  0),    1)  # no constraint   -> N = 1

})


# ----------
# eof.
