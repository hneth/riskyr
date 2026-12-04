# Tests (03): Probabilities from probabilities
# 2026 12 04
# --------------------------------------------

# Goal: Pin the behavior of the probability metrics (PPV, NPV, acc, ppod, etc.) and comp_prob_matrix():
# - input validation (invalid or incomplete sets yield NA with a warning),
# - exact known values (hand-derivable expressions, not magic constants),
# - mathematical identities across a grid of strictly interior probabilities
#   (so that all denominators are positive, i.e., no 0/0 = NaN),
# - extreme cases: boundary probabilities (0 and 1) are valid and computed;
#   some combinations make a denominator zero and yield NaN (with a warning).


interior_grid <- expand.grid(

  prev = c(.01, .10, .50, .90),
  sens = c(.10, .50, .80, .99),
  spec = c(.10, .50, .90, .99)

)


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


test_that("predictive-value complements sum to 1 (PPV + FDR, NPV + FOR)", {

  for (i in seq_len(nrow(interior_grid))) {

    p  <- interior_grid$prev[i]
    se <- interior_grid$sens[i]
    sp <- interior_grid$spec[i]

    expect_equal(comp_PPV(p, se, sp) + comp_FDR(p, se, sp), 1)
    expect_equal(comp_NPV(p, se, sp) + comp_FOR(p, se, sp), 1)

  }

})


test_that("accuracy and error are complements (acc + err == 1)", {

  for (i in seq_len(nrow(interior_grid))) {

    p  <- interior_grid$prev[i]
    se <- interior_grid$sens[i]
    sp <- interior_grid$spec[i]

    expect_equal(comp_acc(p, se, sp) + comp_err(p, se, sp), 1)

  }

})


test_that("decision-feature complements hold (sens/mirt, spec/fart)", {

  for (x in c(0, .25, .50, .75, 1)) {

    # comp_mirt() and comp_sens() are complements (sum to 1):
    expect_equal(comp_mirt(x) + x, 1)
    expect_equal(comp_sens(x) + x, 1)

    # comp_fart() and comp_spec() are complements (sum to 1):
    expect_equal(comp_fart(x) + x, 1)
    expect_equal(comp_spec(x) + x, 1)

    # Applying a conversion and its inverse returns the original value:
    expect_equal(comp_sens(comp_mirt(x)), x)
    expect_equal(comp_spec(comp_fart(x)), x)

  }

})


test_that("PPV at boundaries gives exact finite values", {

  expect_equal(comp_PPV(0,  .8, .9), 0)   # prev = 0  -> no true positives (hi = 0)
  expect_equal(comp_PPV(.1,  0, .9), 0)   # sens = 0  -> hi = 0
  expect_equal(comp_PPV(.1, .8,  1), 1)   # spec = 1  -> no false alarms (fa = 0)

})


test_that("NPV at boundaries gives exact finite values", {

  expect_equal(comp_NPV(1,  .8, .9), 0)   # prev = 1  -> no true negatives (cr = 0)
  expect_equal(comp_NPV(.1,  1, .9), 1)   # sens = 1  -> no misses (mi = 0)
  expect_equal(comp_NPV(.1, .8,  0), 0)   # spec = 0  -> cr = 0

})


test_that("accuracy stays finite across boundaries", {

  expect_equal(comp_acc(0, .8, .9), 0.9)  # hi + cr = 0 + .9
  expect_equal(comp_acc(1, .8, .9), 0.8)  # hi + cr = .8 + 0
  expect_equal(comp_acc(0, .8,  1), 1)    # perfect:  cr = 1
  expect_equal(comp_acc(1,  0, .9), 0)    # worst:    hi = 0, cr = 0

  expect_false(is.nan(comp_acc(1, 1, 1)))

})


test_that("PPV is NaN (with warning) when hi + fa == 0", {

  # The three extreme combinations that zero out all positive decisions:
  expect_warning(a <- comp_PPV(1, 0, .9))   # prev = 1 & sens = 0
  expect_true(is.nan(a))

  expect_warning(b <- comp_PPV(0, .8, 1))   # prev = 0 & spec = 1
  expect_true(is.nan(b))

  expect_warning(c <- comp_PPV(.1, 0, 1))   # sens = 0 & spec = 1 (any prev)
  expect_true(is.nan(c))

})


test_that("NPV is NaN (with warning) when mi + cr == 0", {

  expect_warning(a <- comp_NPV(1, 1, .9))   # prev = 1 & sens = 1
  expect_true(is.nan(a))

  expect_warning(b <- comp_NPV(.1, 1, 0))   # sens = 1 & spec = 0 (any prev)
  expect_true(is.nan(b))

})


test_that("clean example (prev = .10, sens = .80, spec = .90) gives exact metrics", {

  p <- .10; se <- .80; sp <- .90

  # Underlying (exact) joint probabilities:
  #   hi = prev*sens            = .08
  #   mi = prev*(1-sens)        = .02
  #   fa = (1-prev)*(1-spec)    = .09
  #   cr = (1-prev)*spec        = .81

  expect_equal(comp_PPV(p, se, sp),  0.08 / (0.08 + 0.09))  # hi / (hi + fa)
  expect_equal(comp_NPV(p, se, sp),  0.81 / (0.81 + 0.02))  # cr / (cr + mi)

  expect_equal(comp_FDR(p, se, sp),  0.09 / (0.08 + 0.09))  # fa / (hi + fa)
  expect_equal(comp_FOR(p, se, sp),  0.02 / (0.81 + 0.02))  # mi / (cr + mi)

  expect_equal(comp_acc(p, se, sp),  0.08 + 0.81)           # hi + cr
  expect_equal(comp_err(p, se, sp),  0.02 + 0.09)           # mi + fa

  expect_equal(comp_ppod(p, se, sp), 0.08 + 0.09)           # hi + fa (proportion positive)

})


test_that("The classic mammography problem reproduces the textbook PPV (~7.8%)", {

  # Gigerenzer et al.'s mammography example:
  # prevalence 1%, sensitivity 80%, specificity 90.4% (false-alarm rate 9.6%).
  # The notorious result is a PPV of only ~7.8%.
  #   hi = .01*.80         = .008
  #   fa = .99*(1-.904)    = .09504  ->  hi + fa = .10304

  expect_equal(comp_PPV(.01, .80, .904), .008 / .10304)

  expect_equal(round(comp_PPV(.01, .80, .904), 3), .078)

})


test_that("The built-in scenario 'n1' (bowel cancer screening) has stable parameters and metrics", {

  s1 <- scenarios$n1

  # Parameters (anchors the dataset itself):
  expect_equal(s1$prev, .015)
  expect_equal(s1$sens, .667)
  expect_equal(s1$spec, .910)

  # Computed metrics (regression anchors; hand-verifiable from prev/sens/spec):
  expect_equal(comp_PPV(s1$prev, s1$sens, s1$spec), .101414, tolerance = 1e-5)
  expect_equal(comp_NPV(s1$prev, s1$sens, s1$spec), .994458, tolerance = 1e-5)
  expect_equal(comp_acc(s1$prev, s1$sens, s1$spec), .906355, tolerance = 1e-5)

})


test_that("comp_FDR_PPV() and comp_FOR_NPV() return complements", {

  expect_equal(comp_FDR_PPV(.75), .25)
  expect_equal(comp_FOR_NPV(.9), .1)
  expect_equal(comp_FDR_PPV(c(0, 1)), c(1, 0))

})


test_that("comp_prob_matrix() computes a data frame for each metric", {

  sens <- c(.60, .80, .90)
  spec <- c(.50, .70)

  for (m in c("PPV", "NPV", "ppod", "acc")) {

    mx <- comp_prob_matrix(prev = .2, sens = sens, spec = spec, metric = m)

    expect_s3_class(mx, "data.frame")
    expect_equal(dim(mx), c(3, 2))
    expect_equal(names(mx), as.character(spec))
    expect_true(all(mx >= 0 & mx <= 1))

  }

  # Values agree with the underlying functions:
  mx <- comp_prob_matrix(prev = .2, sens = sens, spec = spec, metric = "PPV")
  expect_equal(mx[2, 1], comp_PPV(.2, .8, .5))

  mx <- comp_prob_matrix(prev = .2, sens = sens, spec = spec, metric = "acc")
  expect_equal(mx[3, 2], comp_acc(.2, .9, .7))

})


test_that("comp_prob_matrix() adjusts extreme PPV/NPV cases to avoid NaN", {

  # Without adjustment, extreme cases are NaN:
  mx0 <- suppressWarnings(comp_prob_matrix(prev = 1, sens = 0, spec = .5, metric = "PPV"))

  expect_true(is.nan(mx0[1, 1]))

  # PPV: (a) prev = 1 & sens = 0; (b) prev = 0 & spec = 1; (c) sens = 0 & spec = 1:
  expect_warning(m <- comp_prob_matrix(1, 0, .5, "PPV", nan_adjust = TRUE), "PPV:a")
  expect_false(is.nan(m[1, 1]))

  expect_warning(m <- comp_prob_matrix(0, .5, 1, "PPV", nan_adjust = TRUE), "PPV:b")
  expect_false(is.nan(m[1, 1]))

  expect_warning(m <- comp_prob_matrix(.5, 0, 1, "PPV", nan_adjust = TRUE), "PPV:c")
  expect_false(is.nan(m[1, 1]))

  # NPV: (a) prev = 1 & sens = 1; (b) prev = 1 & spec = 0; (c) sens = 1 & spec = 0:
  expect_message(m <- comp_prob_matrix(1, 1, .5, "NPV", nan_adjust = TRUE), "NPV:a")
  expect_false(is.nan(m[1, 1]))

  expect_message(m <- comp_prob_matrix(1, .5, 0, "NPV", nan_adjust = TRUE), "NPV:b")
  expect_false(is.nan(m[1, 1]))

  expect_message(m <- comp_prob_matrix(.5, 1, 0, "NPV", nan_adjust = TRUE), "NPV:c")
  expect_false(is.nan(m[1, 1]))

})


# ----------
# eof.
