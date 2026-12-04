# Tests (E): Known-value anchors
# 2026 12 04
# ------------------------------

# Goal: These pin EXACT numeric outputs for a few well-defined inputs, so that any
# numeric drift anywhere in the computation chain would fail.
# Expected values are given as hand-derivable expressions (not magic constants) wherever possible.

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


test_that("init_num() builds a valid num list (completing complements and N)", {

  # Provided N is kept; the missing complement (fart) is computed from spec:
  nm <- init_num(prev = .10, sens = .80, spec = .90, N = 100)

  expect_type(nm, "list")
  expect_equal(nm$prev, .10)
  expect_equal(nm$sens, .80)
  expect_equal(nm$spec, .90)
  expect_equal(nm$fart, .10)   # fart = 1 - spec
  expect_equal(nm$N,    100)

  # The complement is completed both ways (spec computed from fart):
  expect_equal(init_num(prev = .10, sens = .80, spec = NA, fart = .10)$spec, .90)

  # With no N, a suitable minimum N is computed (via comp_min_N):
  expect_equal(init_num(prev = .10, sens = .80, spec = .90)$N, 1000)

})


test_that("comp_min_N() returns the minimum (power-of-10) N for a given min_freq", {

  expect_equal(comp_min_N(.10, .80, .90), 100)   # smallest cell = .02  -> N*.02 >= 1 -> 100
  expect_equal(comp_min_N(.50, .50, .50),  10)   # all cells = .25      -> N*.25 >= 1 ->  10
  expect_equal(comp_min_N(.10, .80, .90, min_freq = 10), 1000)  # larger min_freq -> larger N
  expect_equal(comp_min_N(.10, .80, .90, min_freq =  0),    1)  # no constraint   -> N = 1

})


# -- Cumulative risk (comp_cum_risk.R, internal functions) ------------------

test_that("apply_risk() partitions a population by repeated risk", {

  # risk r = .25 over t = 2 periods partitions pc = 100 by number of events:
  expect_equal(riskyr:::apply_risk(r = .25, t = 2, pc = 100),
               c(6.25, 18.75, 18.75, 56.25))

  # a partition always sums back to the starting population:
  expect_equal(sum(riskyr:::apply_risk(r = .25, t = 2, pc = 100)), 100)
  expect_equal(sum(riskyr:::apply_risk(r = .10, t = 4, pc = 1000)), 1000)

})

test_that("comp_ps() and comp_ev() split path probabilities and event counts", {

  expect_equal(riskyr:::comp_ps(r = .5, t = 2, p = 100), c(25, 25, 25, 25))
  expect_equal(riskyr:::comp_ev(r = .5, t = 2), c(2, 1, 1, 0))  # events per path
  expect_equal(sum(riskyr:::comp_ps(r = .3, t = 3, p = 100)), 100)

})

test_that("comp_ev_p() combines event counts and probabilities", {

  out <- riskyr:::comp_ev_p(r = .5, t = 2)
  expect_equal(names(out), c("2x", "1x", "1x", "0x"))
  expect_equal(unname(out), c(25, 25, 25, 25))
  expect_equal(sum(out), 100)

})

test_that("comp_cum_ps() generates a cumulative-risk partition per period", {

  cum <- riskyr:::comp_cum_ps(r = .1, t = 3)
  expect_type(cum, "list")
  expect_length(cum, 3)

  # each period's partition sums to the starting population (100):
  for (period in cum) expect_equal(sum(period), 100)

  # the final period has 2^3 = 8 outcome paths:
  expect_length(cum[[3]], 8)

})


# ----------
# eof.
