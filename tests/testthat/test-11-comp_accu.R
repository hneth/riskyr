# Tests (11): Accuracy metrics (comp_accu_freq(), comp_accu_prob())
# 2026 12 04
# -----------------------------------------------------------------


test_that("comp_accu_freq() validates its frequency inputs", {

  # Valid: returns accuracy metrics; acc = (hi + cr) / N:
  a <- comp_accu_freq(hi = 10, mi = 5, fa = 3, cr = 20)
  expect_equal(a$acc, (10 + 20) / (10 + 5 + 3 + 20))

  # Invalid (NA) or negative frequency -> NA metrics + warning:
  expect_warning(a_na <- comp_accu_freq(10, 5, NA, 20))
  expect_true(is.na(a_na$acc))

  expect_warning(a_neg <- comp_accu_freq(10, 5, -3, 20))
  expect_true(is.na(a_neg$acc))

})


test_that("The accuracy metrics (comp_accu / comp_accu_prob) have known values", {

  # From 4 frequencies (hi = 10, mi = 5, fa = 3, cr = 20; N = 38), balanced w = .50:
  af <- comp_accu(hi = 10, mi = 5, fa = 3, cr = 20)

  expect_equal(af$acc,  (10 + 20) / 38)               # acc = (hi + cr) / N
  expect_equal(af$f1s,  2 * 10 / (2 * 10 + 3 + 5))    # F1  = 2*hi / (2*hi + fa + mi)
  expect_equal(af$wacc, 0.768116, tolerance = 1e-5)   # balanced accuracy
  expect_equal(af$mcc,  0.552485, tolerance = 1e-5)   # Matthews correlation

  # Weight w = 1 makes wacc equal sensitivity (hi / (hi + mi)):
  expect_equal(comp_accu(hi = 10, mi = 5, fa = 3, cr = 20, w = 1)$wacc, 10 / 15)

  # Weight w = 0 makes wacc equal specificity (cr / (cr + fa)):
  expect_equal(comp_accu(hi = 10, mi = 5, fa = 3, cr = 20, w = 0)$wacc, 20 / 23)

  # From probabilities: acc matches comp_acc(); wacc = w*sens + (1-w)*spec:
  ap <- comp_accu_prob(prev = .10, sens = .80, spec = .90)

  expect_equal(ap$acc,  0.89)
  expect_equal(ap$acc,  comp_acc(.10, .80, .90))
  expect_equal(ap$wacc, 0.85)

})


test_that("comp_accu_freq() and comp_accu_prob() warn about an invalid weight w", {

  expect_warning(comp_accu_freq(hi = 10, mi = 5, fa = 3, cr = 20, w = 2), "weighting parameter w")

  expect_warning(comp_accu_prob(prev = .15, sens = .85, spec = .75, w = 2), "weighting parameter w")

})


test_that("comp_accu_freq() corrects a zero denominator of mcc (with a warning)", {

  # No positive decisions (hi = fa = 0) => mcc denominator is 0:
  expect_warning(accu <- comp_accu_freq(hi = 0, mi = 5, fa = 0, cr = 5), "denominator of 0")

  expect_equal(accu$mcc, 0)

})


test_that("comp_accu_prob() corrects a zero denominator of mcc and rejects invalid sets", {

  # No prevalence (hi = mi = 0) => mcc denominator is 0:
  expect_warning(accu <- comp_accu_prob(prev = 0, sens = .5, spec = .9), "denominator of 0")

  expect_equal(accu$mcc, 0)

  expect_warning(comp_accu_prob(prev = 2, sens = .5, spec = .5), "valid set of essential probabilities")

})


# ----------
# eof.
