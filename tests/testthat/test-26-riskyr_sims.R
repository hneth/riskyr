# Tests (26): Population write/read (write_popu(), read_popu())
# 2026 12 04
# -------------------------------------------------------------

# Goal: Verify that a scenario can be written to a population data frame and
# read back into an equivalent riskyr scenario (a round-trip).


test_that("write_popu() creates a population data frame (one row per case)", {

  s  <- riskyr(hi = 30, mi = 10, fa = 15, cr = 45)  # N = 100
  po <- write_popu(s)

  expect_s3_class(po, "data.frame")
  expect_equal(nrow(po), 100)  # one row per case (N)
  expect_equal(ncol(po), 3)

})


test_that("read_popu(write_popu()) round-trips a scenario's frequencies", {

  s  <- riskyr(hi = 30, mi = 10, fa = 15, cr = 45)
  rp <- read_popu(write_popu(s))

  expect_s3_class(rp, "riskyr")
  expect_equal(c(rp$hi, rp$mi, rp$fa, rp$cr), c(30, 10, 15, 45))
  expect_equal(rp$N, 100)

  # A second scenario (defined by probabilities) round-trips too:
  s2  <- riskyr(prev = .2, sens = .8, spec = .7, N = 200)
  rp2 <- read_popu(write_popu(s2))

  expect_equal(c(rp2$hi, rp2$mi, rp2$fa, rp2$cr), c(s2$hi, s2$mi, s2$fa, s2$cr))
  expect_equal(rp2$N, 200)

})


# ----------
# eof.
