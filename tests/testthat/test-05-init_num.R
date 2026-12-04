# Tests (05): Numeric parameters (init_num())
# 2026 12 04
# -------------------------------------------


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


test_that("init_num() computes a minimum N (with a warning) when N is unknown", {

  expect_warning(num <- init_num(prev = .15, sens = .85, spec = .75, N = NA), "Unknown population size N")

  expect_equal(num$N, 100)

})


# ----------
# eof.
