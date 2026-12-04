# Tests (06): Frequencies from numeric parameters (comp_freq())
# 2026 12 04
# -------------------------------------------------------------


test_that("the 4 essential frequencies sum to N", {

  grid <- expand.grid(prev = c(.10, .33), sens = c(.70, .90), spec = c(.60, .95))

  for (i in seq_len(nrow(grid))) {

    fr <- comp_freq(prev = grid$prev[i], sens = grid$sens[i], spec = grid$spec[i],
                    round = FALSE)

    expect_equal(fr$hi + fr$mi + fr$fa + fr$cr, fr$N)

  }

})


test_that("comp_freq() computes a minimum N (with a warning) when N is unknown", {

  expect_warning(freq <- comp_freq(prev = .15, sens = .85, spec = .75, N = NA), "Unknown population size N")

  expect_equal(freq$N, 100)

})


test_that("comp_freq_col() derives the color of a frequency from the palette", {

  # Color of a named frequency:
  expect_equal(unname(comp_freq_col("hi")), unname(pal["hi"]))

  # An explicitly specified color takes precedence:
  expect_equal(comp_freq_col("hi", col = "red"), "red")

  # Unknown names (or names not in the palette) yield a default color:
  expect_equal(comp_freq_col("freq.hi"), comp_freq_col("xyz"))

  expect_equal(comp_freq_col("N", col_pal = c(a = "red")), grey(.95, .50))

})


# ----------
# eof.
