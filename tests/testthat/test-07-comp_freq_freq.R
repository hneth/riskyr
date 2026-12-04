# Tests (07): Frequencies from frequencies (comp_freq_freq())
# 2026 12 04
# -----------------------------------------------------------


test_that("comp_freq_freq() validates its frequency inputs", {

  # Valid: derives compound frequencies; the 4 essentials sum to N:
  f <- comp_freq_freq(hi = 10, mi = 5, fa = 3, cr = 20)

  expect_equal(f$N, 10 + 5 + 3 + 20)

  # Invalid (NA) or negative frequency -> NA result + warning:
  expect_warning(f_na <- comp_freq_freq(10, 5, NA, 20))
  expect_true(is.na(f_na$N))

  expect_warning(f_neg <- comp_freq_freq(-1, 5, 3, 20))
  expect_true(is.na(f_neg$N))

})


# ----------
# eof.
