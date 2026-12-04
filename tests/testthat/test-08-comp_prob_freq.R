# Tests (08): Probabilities from frequencies
# 2026 12 04
# ------------------------------------------

# Goal: Verify comp_prob_freq(), comp_prev(), comp_PPV_freq() and comp_NPV_freq()
# (incl. the prob -> freq -> prob round trip).


test_that("comp_prob_freq() yields NA (with a warning) for an incomplete set of frequencies", {

  # Incomplete set (an NA frequency) -> NA result + warning:
  expect_warning(pb <- comp_prob_freq(10, 5, NA, 20))
  expect_true(is.na(pb$prev))

})


test_that("comp_prob_freq() computes normally for valid inputs", {

  pb <- comp_prob_freq(hi = 10, mi = 5, fa = 3, cr = 20)
  expect_false(is.na(pb$prev))
  expect_equal(pb$prev, (10 + 5) / (10 + 5 + 3 + 20))  # (hi + mi) / N

})


test_that("prob -> freq -> prob round-trips (using exact, non-rounded freq)", {

  grid <- expand.grid(prev = c(.10, .25, .40),
                      sens = c(.60, .80),
                      spec = c(.70, .90))

  for (i in seq_len(nrow(grid))) {

    p  <- grid$prev[i]
    se <- grid$sens[i]
    sp <- grid$spec[i]

    fr <- comp_freq(prev = p, sens = se, spec = sp, round = FALSE)
    pb <- comp_prob_freq(hi = fr$hi, mi = fr$mi, fa = fr$fa, cr = fr$cr)

    expect_equal(pb$prev, p)
    expect_equal(pb$sens, se)
    expect_equal(pb$spec, sp)

  }

})


test_that("comp_prev() computes prevalence from 4 essential frequencies", {

  expect_equal(comp_prev(hi = 30, mi = 10, fa = 15, cr = 45), 40/100)
  expect_equal(comp_prev(hi = 0, mi = 0, fa = 5, cr = 5), 0)
  expect_equal(comp_prev(hi = 5, mi = 5, fa = 0, cr = 0), 1)

})


test_that("comp_PPV_freq() and comp_NPV_freq() compute predictive values", {

  expect_equal(comp_PPV_freq(n.hi = 30, n.fa = 10), 30/40)
  expect_equal(comp_NPV_freq(n.cr = 45, n.mi = 15), 45/60)

  expect_error(comp_PPV_freq(n.hi = 0, n.fa = 0), "Division by zero")
  expect_error(comp_NPV_freq(n.cr = 0, n.mi = 0), "Division by zero")

})


# ----------
# eof.
