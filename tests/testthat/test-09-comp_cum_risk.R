# Tests (09): Cumulative risk computations
# 2026 12 04
# ----------------------------------------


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


test_that("apply_risk_to_population() compounds a constant or variable risk", {

  # Constant risk r repeated t times: N * (1 + r)^t
  out <- apply_risk_to_population(r = .1, t = 3, N = 100)
  expect_equal(unname(out), 100 * 1.1^(1:3))
  expect_equal(names(out), rep("10%", 3))

  # Variable risks (incl. reductions):
  # (negative percentages trigger is_perc() warnings, which are suppressed here)
  out2 <- suppressWarnings(apply_risk_to_population(r = c(.5, -.5), N = 100))
  expect_equal(unname(out2), c(150, 75))
  expect_equal(names(out2), c("50%", "-50%"))

})


# ----------
# eof.
