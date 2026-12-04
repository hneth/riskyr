# Tests (01): Verification, conversion and utility helpers
# 2026 12 04
# --------------------------------------------------------

# Goal: Verify the is_*() predicates, conversions (as_pc/as_pb, percentage changes, base conversions),
# flip_matrix(), swap_xy_dims() and other small helpers. Invalid inputs yield FALSE/NA with a warning
# or message, rather than silently computing invalid values.
#
# Note: Boundary probabilities (0 and 1) are VALID probabilities and pass validation.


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


test_that("as_pc() and as_pb() convert between probabilities and percentages", {

  expect_equal(as_pc(.5), 50)
  expect_equal(as_pc(.12345, n_digits = 2), 12.35)
  expect_equal(as_pc(1/3, n_digits = 1), 33.3)

  expect_equal(as_pb(50), 0.5)
  expect_equal(as_pb(12.5, n_digits = 4), 0.125)

  expect_equal(as_pb(as_pc(.42)), .42)  # round-trip

})


test_that("boundary probabilities (0 and 1) pass input validation", {

  # 0 and 1 are valid probabilities, so a finite boundary result is returned
  # without the "must be probabilities" validation warning.
  expect_true(is_valid_prob_triple(0, 0, 0))
  expect_true(is_valid_prob_triple(1, 1, 1))

  expect_no_warning(comp_PPV(0, .8, .9))    # finite (= 0), no warning

})


test_that("flip_matrix() transposes and swaps rows/columns of a 2x2 matrix", {

  mx <- base::margin.table(datasets::Titanic, c(4, 2))  # hi-cell [1,1] = 1364

  # transpose: diagonal is preserved, dimensions swapped:
  tp <- flip_matrix(mx, transpose = TRUE)

  expect_equal(tp[1, 1], mx[1, 1])
  expect_equal(tp[1, 2], mx[2, 1])

  # swap_rows / swap_cols reverse the respective order:
  expect_equal(flip_matrix(mx, swap_rows = TRUE)[1, 1], mx[2, 1])  # 367
  expect_equal(flip_matrix(mx, swap_cols = TRUE)[1, 1], mx[1, 2])  # 126

  # combined swap_rows + swap_cols -> the anti-corner:
  expect_equal(flip_matrix(mx, swap_rows = TRUE, swap_cols = TRUE)[1, 1], mx[2, 2])  # 344

  # no-op returns the matrix unchanged:
  expect_equal(flip_matrix(mx), mx)

})


test_that("flip_matrix() rejects non-2x2 inputs", {

  expect_error(flip_matrix(matrix(1:6, nrow = 2)))  # not 2x2
  expect_error(flip_matrix(1:4))                    # not a matrix

})


test_that("base_dec() converts digits in some base to decimal", {

  expect_equal(base_dec(111, base = 2), 7)
  expect_equal(base_dec(111, base = 3), 13)
  expect_equal(base_dec(111, base = 10), 111)
  expect_equal(base_dec(-1010, base = 2), -10)  # negative numbers
  expect_message(base_dec(123, base = 3), "invalid in base 3")

})


test_that("base_2_dec() agrees with base_dec() (recursive version)", {

  expect_equal(base_2_dec(x = 0), 0)
  expect_equal(base_2_dec(x = 11, base = 2), 3)
  expect_equal(base_2_dec(x = 11, base = 7), 8)
  expect_equal(base_2_dec(x = 101, base = 2), 5)

  for (v in c(1, 10, 101, 1101, 11111)) {

    expect_equal(base_2_dec(v, base = 2), base_dec(v, base = 2))

  }

})


test_that("dec_2_base() converts decimals to another base (round trip)", {

  expect_equal(dec_2_base(x = 0), 0)
  expect_equal(dec_2_base(x = 11, base = 2), 1011)
  expect_equal(dec_2_base(x = 2, base = 2), 10)
  expect_equal(dec_2_base(x = 11, base = 4), 23)
  expect_equal(dec_2_base(x = 4, base = 3), 11)

  for (v in c(1, 5, 42, 255, 1000)) {

    expect_equal(base_dec(dec_2_base(v, base = 2), base = 2), v)

  }

  # Beware of rounding for exp > 16:
  suppressWarnings(expect_warning(dec_2_base(x = 5, base = 2, exp = 17), "rounding"))

})


test_that("dec_2_base_alt() returns the digits as a character string", {

  expect_equal(dec_2_base_alt(x = 11, base = 2), "1011")
  expect_equal(dec_2_base_alt(x = 2, base = 2), "10")
  expect_equal(dec_2_base_alt(x = 5, base = 2), "101")
  expect_equal(dec_2_base_alt(x = 1, base = 2), "1")
  expect_null(dec_2_base_alt(x = 0, base = 2))  # no leading zero

  # Agrees with dec_2_base() for moderate values:
  for (v in c(3, 8, 21, 100)) {

    expect_equal(dec_2_base_alt(v, base = 2), as.character(dec_2_base(v, base = 2)))

  }

})


test_that("pc_2_fac() and fac_2_pc() are inverses", {

  expect_equal(pc_2_fac(10), 1.1)
  expect_equal(pc_2_fac(c(0, 50, 100)), c(1, 1.5, 2))
  expect_equal(suppressWarnings(pc_2_fac(c(-50, -100))), c(.5, 0))

  expect_equal(fac_2_pc(c(1, 1.5, 2)), c(0, 50, 100))
  expect_equal(suppressWarnings(fac_2_pc(c(.5, 0))), c(-50, -100))

  pcs <- c(-75, -10, 0, 5, 250)
  expect_equal(suppressWarnings(fac_2_pc(pc_2_fac(pcs))), pcs)

})


test_that("aggr_pcs() aggregates sequential percentage changes geometrically", {

  expect_equal(aggr_pcs(c(10, 10)), 21)     # 1.1 * 1.1 = 1.21
  expect_equal(suppressWarnings(aggr_pcs(c(50, -50))), -25)   # 1.5 * .5  = .75
  expect_equal(suppressWarnings(aggr_pcs(c(100, -50))), 0)    # 2 * .5 = 1
  expect_equal(aggr_pcs(20), 20)

})


test_that("kill_all() runs without error (acts on its own local environment only)", {

  keep <- 1
  expect_silent(kill_all())
  expect_equal(keep, 1)  # objects of the caller are untouched

})


test_that("is_prob() accepts only numeric values in [0, 1]", {

  expect_true(is_prob(c(0, .5, 1)))
  expect_false(is_prob(NA))
  expect_false(is_prob("a"))
  expect_false(is_prob(2))
  expect_false(is_prob(-.1))

  # Optional warnings:
  expect_warning(is_prob(NA, NA_warn = TRUE), "NA values")
  expect_warning(is_prob(2, NA_warn = TRUE), "beyond the range")

})


test_that("is_perc() accepts only numeric values in [0, 100] (and warns otherwise)", {

  expect_true(is_perc(c(0, 50, 100)))
  expect_warning(expect_false(is_perc(NA)), "NA values")
  expect_warning(expect_false(is_perc(101)), "beyond the range")
  expect_warning(expect_false(is_perc(-1)), "beyond the range")
  expect_false(suppressWarnings(is_perc("a")))

})


test_that("is_freq() accepts only non-negative numeric values (and warns otherwise)", {

  expect_true(is_freq(c(0, 1, 100)))
  expect_warning(expect_false(is_freq(c(1, NA))), "NA values")
  expect_warning(expect_false(is_freq(c(1, -1))), "negative values")
  expect_false(suppressWarnings(is_freq("a")))

})


test_that("is_suff_prob_set() requires prev plus (sens or mirt) plus (spec or fart)", {

  expect_warning(expect_false(is_suff_prob_set(NA, .5, NA, .5, NA)), "prevalence")
  expect_warning(expect_false(is_suff_prob_set(.5, NA, NA, .5, NA)), "sensitivity")
  expect_warning(expect_false(is_suff_prob_set(.5, .5, NA, NA, NA)), "specificity")

  expect_true(is_suff_prob_set(.5, .5, NA, .5, NA))
  expect_true(is_suff_prob_set(.5, NA, .5, NA, .5))  # via mirt and fart

})


test_that("is_prob_range() requires 2 probability values", {

  expect_true(is_prob_range(c(.1, .2)))

  expect_message(expect_false(is_prob_range("a")), "numeric")
  expect_message(expect_false(is_prob_range(c(.1, .2, .3))), "exactly 2")
  expect_message(expect_false(is_prob_range(c(.1, 2))), "probability values")

})


test_that("is_complement() checks whether two probabilities sum to 1", {

  expect_true(is_complement(.3, .7))
  expect_warning(expect_false(is_complement(.3, .6)), "not complements")
  expect_true(is_complement(.3, .6, tol = .5))
  expect_true(is.na(is_complement(NA, .6)))

})


test_that("is_matrix() accepts only a numeric 2x2 contingency table", {

  tb <- as.table(matrix(1:4, 2))
  expect_true(is_matrix(tb))

  expect_message(expect_false(is_matrix(matrix(1:4, 2))), "no contingency table")
  expect_message(expect_false(is_matrix(1:4)), "no matrix")
  expect_message(expect_false(is_matrix(as.table(matrix(1:6, 3)))), "2 rows")
  expect_message(expect_false(is_matrix(as.table(matrix(1:6, 2)))), "2 columns")

})


test_that("is_extreme_prob_set() detects extreme probability combinations", {

  # Extreme cases (each yields a warning):
  extremes <- list(
    list(prev = 1,  sens = 1,  spec = .5),   # prev = 1 & sens = 1
    list(prev = 1,  sens = 0,  spec = .5),   # prev = 1 & sens = 0
    list(prev = 0,  sens = .5, spec = 0),    # prev = 0 & spec = 0
    list(prev = 0,  sens = .5, spec = 1),    # prev = 0 & spec = 1
    list(prev = .5, sens = 0,  spec = 1),    # sens = 0 & spec = 1
    list(prev = .5, sens = 1,  spec = 0),    # sens = 1 & spec = 0
    list(prev = 0,  mirt = .5, fart = 1),    # prev = 0 & fart = 1
    list(prev = 0,  mirt = .5, fart = 0),    # prev = 0 & fart = 0
    list(prev = .5, mirt = 1,  fart = 0),    # sens = 0 & fart = 0
    list(prev = .5, mirt = 0,  fart = 1)     # sens = 1 & fart = 1
  )

  for (ex_set in extremes) {

    expect_warning(res <- do.call(is_extreme_prob_set, ex_set), "Extreme case")
    expect_true(res)

  }

  # Non-extreme case:
  expect_false(is_extreme_prob_set(prev = .5, sens = .5, spec = .5))

})


test_that("as_pc() and as_pb() convert between probabilities and percentages", {

  expect_equal(as_pc(.123456, n_digits = 1), 12.3)
  expect_equal(as_pc(.5), 50)
  expect_equal(as_pb(12.5), .125)
  expect_equal(as_pb(50, n_digits = 1), .5)

  # Invalid inputs still compute, but warn:
  expect_warning(expect_equal(as_pc(2), 200), "no probability")
  expect_equal(suppressWarnings(as_pb(150)), 1.5)

})


test_that("make_transparent() adds an alpha channel to colors", {

  expect_equal(make_transparent("red", "blue", alpha = .5), c("#FF00007F", "#0000FF7F"))
  expect_equal(make_transparent("white", alpha = 0), "#FFFFFF00")
  expect_error(make_transparent("red", alpha = 2), "alpha value must be in range")
  expect_error(make_transparent("red", alpha = -1), "alpha value must be in range")

})


test_that("tally_1() counts the occurrences of a target symbol", {

  expect_equal(tally_1("0110"), 2)
  expect_equal(tally_1("HTHTTH", target = "H"), 3)

  # Invalid targets yield a message (and no match):
  expect_message(tally_1("11", target = "11"), "target should be")

})


test_that("swap_xy_dims() swaps elements of vectors and lists", {

  expect_equal(swap_xy_dims(1:3, 1, 3), 3:1)
  expect_equal(swap_xy_dims(list(1, 2), 1, 2), list(2, 1))

  # No change (x = y, or index out of range):
  expect_message(res <- swap_xy_dims(1:3, 1, 1), "no change")
  expect_equal(res, 1:3)
  expect_message(res <- swap_xy_dims(1:3, 1, 5), "no change")
  expect_equal(res, 1:3)

  # Non-integer indices are coerced (with a message):
  expect_message(res <- swap_xy_dims(1:3, 1, pi), "must be integer")
  expect_equal(res, 3:1)

})


test_that("swap_xy_dims() transposes dimensions of tables/matrices", {

  tb <- as.table(matrix(1:4, 2))

  expect_equal(unclass(swap_xy_dims(tb, 1, 2)), unclass(t(tb)))
  expect_message(res <- swap_xy_dims(tb, 1, 3), "no change")
  expect_equal(res, tb)

})


test_that("swap_xy_dims() flags objects that are not arrays or vectors", {

  expect_message(res <- swap_xy_dims(quote(a)), "not an array")
  expect_true(is.na(res))

})


# ----------
# eof.
