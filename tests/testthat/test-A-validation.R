# Tests (A): Input validation added to computing functions
# 2026 12 04
# --------------------------------------------------------

# Goal: These tests lock in the validation behavior:
# Invalid or incomplete input sets yield NA (with a warning)
# rather than silently computing invalid values.


# -- Probability metric functions ----------

test_that("metric functions reject invalid probability inputs with NA + warning", {

  expect_warning(ppv <- comp_PPV(2, .8, .9))   # prev out of range
  expect_true(is.na(ppv))

  expect_warning(npv <- comp_NPV(.1, 2, .9))   # sens out of range
  expect_true(is.na(npv))

  expect_warning(fdr <- comp_FDR(.1, .8, -1))  # spec out of range
  expect_true(is.na(fdr))

  expect_warning(acc <- comp_acc(NA, .8, .9))  # prev missing
  expect_true(is.na(acc))

})


test_that("metric functions compute normally for valid inputs", {

  # PPV = hi / (hi + fa) = (prev*sens) / (prev*sens + (1-prev)*(1-spec))
  expect_equal(comp_PPV(.10, .80, .90), 0.08 / (.08 + .09))
  expect_false(is.na(comp_NPV(.10, .80, .90)))
  expect_false(is.na(comp_acc(.10, .80, .90)))

})


# -- is_valid_freq_set() ----------

test_that("is_valid_freq_set() verifies a set of 4 frequencies", {

  expect_true(is_valid_freq_set(1, 2, 3, 4))
  expect_true(is_valid_freq_set(0, 0, 0, 0))

  # Non-integer frequencies are allowed by default (exact frequencies):
  expect_true(is_valid_freq_set(10.5, 2, 3, 4))

  # ... but can be rejected when integers are required:
  expect_false(is_valid_freq_set(10.5, 2, 3, 4, allow_noninteger = FALSE))

  # Invalid inputs:
  expect_false(is_valid_freq_set(1, 2, 3, NA))   # contains NA
  expect_false(is_valid_freq_set(1, 2, 3, -4))   # contains a negative value

  # Vector-safe: a single Boolean for whole vectors:
  expect_true(is_valid_freq_set(c(1,   2), c(3, 4), c(5, 6), c(7, 8)))
  expect_false(is_valid_freq_set(c(1, -2), c(3, 4), c(5, 6), c(7, 8)))

})


# -- Frequency-based functions ----------

test_that("frequency functions validate their inputs", {

  # Incomplete set (an NA frequency) -> NA result + warning:
  expect_warning(pb <- comp_prob_freq(10, 5, NA, 20))
  expect_true(is.na(pb$prev))

  # comp_popu() requires integer frequencies -> NULL + warning for non-integers:
  expect_warning(pop <- comp_popu(10.5, 5, 3, 20))
  expect_null(pop)

})


test_that("frequency functions compute normally for valid inputs", {

  pb <- comp_prob_freq(hi = 10, mi = 5, fa = 3, cr = 20)
  expect_false(is.na(pb$prev))
  expect_equal(pb$prev, (10 + 5) / (10 + 5 + 3 + 20))  # (hi + mi) / N

  pop <- comp_popu(hi = 10, mi = 5, fa = 3, cr = 20)
  expect_equal(nrow(pop), 10 + 5 + 3 + 20)

})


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


# -- comp_util: verification predicates ----------

test_that("is_prob() / is_perc() / is_freq() verify their value ranges", {

  expect_true(is_prob(.5))
  expect_true(is_prob(c(.1, .9)))              # vector-safe
  expect_false(suppressWarnings(is_prob(2)))   # out of [0, 1]
  expect_false(suppressWarnings(is_prob(NA)))

  expect_true(is_perc(50))
  expect_true(is_perc(100))
  expect_false(suppressWarnings(is_perc(150)))  # out of [0, 100]
  expect_false(suppressWarnings(is_perc(-1)))

  expect_true(is_freq(c(1, 2)))
  expect_false(suppressWarnings(is_freq(1.5)))  # non-integer
  expect_false(suppressWarnings(is_freq(-1)))   # negative

})


test_that("is_integer() and is_complement() verify numeric properties", {

  expect_true(is_integer(3))
  expect_true(is_integer(-2))
  expect_false(is_integer(3.5))

  expect_true(is_complement(.3, .7))
  expect_true(is_complement(1, 0))
  expect_false(suppressWarnings(is_complement(.3, .6)))

})


test_that("probability-set predicates verify validity and sufficiency", {

  expect_true(is_valid_prob_pair(.3, .7))
  expect_false(suppressWarnings(is_valid_prob_pair(.3, .6)))

  expect_true(is_valid_prob_set(prev = .1, sens = .8, mirt = NA, spec = .9, fart = NA))

  expect_true(is_suff_prob_set(prev = .1, sens = .8, mirt = NA, spec = .9, fart = NA))
  expect_false(suppressWarnings(
    is_suff_prob_set(prev = .1, sens = NA, mirt = NA, spec = NA, fart = NA)))  # under-specified

  expect_true(suppressWarnings(is_extreme_prob_set(prev = 1, sens = 1, spec = .9)))

})


# -- comp_util: probability <-> percentage conversions ----------

test_that("as_pc() and as_pb() convert between probabilities and percentages", {

  expect_equal(as_pc(.5), 50)
  expect_equal(as_pc(.12345, n_digits = 2), 12.35)
  expect_equal(as_pc(1/3, n_digits = 1), 33.3)

  expect_equal(as_pb(50), 0.5)
  expect_equal(as_pb(12.5, n_digits = 4), 0.125)

  expect_equal(as_pb(as_pc(.42)), .42)  # round-trip

})

# ----------
# eof.
