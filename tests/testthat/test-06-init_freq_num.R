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


# ----------
# eof.
