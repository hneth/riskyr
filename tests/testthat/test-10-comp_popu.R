# Tests (10): Population data (comp_popu())
# 2026 12 04
# -----------------------------------------


test_that("comp_popu() requires integer frequencies (NULL + warning otherwise)", {

  # comp_popu() requires integer frequencies -> NULL + warning for non-integers:
  expect_warning(pop <- comp_popu(10.5, 5, 3, 20))
  expect_null(pop)

})


test_that("comp_popu() creates one row per case for valid inputs", {

  pop <- comp_popu(hi = 10, mi = 5, fa = 3, cr = 20)
  expect_equal(nrow(pop), 10 + 5 + 3 + 20)

})


# ----------
# eof.
