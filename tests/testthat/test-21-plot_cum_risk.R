# Tests (21): plot_cbar() (cumulative-risk bars)
# 2026 12 04
# ----------------------------------------------

# (Output is discarded to a null PDF device.)


# Helper: Run a plot call on a null device, checking that it does not fail.
run_plot <- function(expr) {
  pdf(NULL); on.exit(dev.off())
  expect_no_error(suppressWarnings(suppressMessages(expr)))
}


test_that("plot_cbar() (cumulative-risk bars) runs across its options", {

  pdf(NULL); on.exit(dev.off())

  expect_no_error(riskyr:::plot_cbar(r = .50, t = 3))
  expect_no_error(riskyr:::plot_cbar(r =  c(.10, .30, .50)))  # a vector of risks
  expect_no_error(riskyr:::plot_cbar(r = .50, t = 3, horizontal = FALSE))
  expect_no_error(riskyr:::plot_cbar(r = .50, t = 3, sort = FALSE))
  expect_no_error(expect_message(riskyr:::plot_cbar(r = .50, t = 3, sort = TRUE), "unsorted arrangement"))
  expect_no_error(expect_message(riskyr:::plot_cbar(r = .50, t = 3,
                                                    show_ev = FALSE, show_n = TRUE, show_bin = TRUE), "show_n = TRUE"))

})


test_that("plot_cbar() runs for cumulative-risk bars", {

  run_plot(plot_cbar(r = .5, t = 3))
  run_plot(plot_cbar(r = .1, t = 4, horizontal = FALSE, sort = TRUE))
  run_plot(plot_cbar(r = c(.1, .2, .3), show_n = TRUE, show_bin = TRUE))
  run_plot(plot_cbar(r = .2, t = 3, show_ev = FALSE, show_trans = 0))

})


test_that("plot_cbar() corrects or comments on unusual arguments (with messages)", {

  pdf(NULL); on.exit(dev.off())

  expect_message(plot_cbar(r = 1.5, t = 2), "need to be in")

  expect_message(plot_cbar(r = .5, t = 2, bar_width = 2), "bar_width should be")

  expect_message(plot_cbar(r = .5, t = 2, show_trans = 9), "show_trans should be")

  expect_message(plot_cbar(r = .5, t = 2, show_n = TRUE, show_ev = TRUE), "Setting shown_ev = FALSE")

  expect_message(plot_cbar(r = .5, t = 2, show_bin = TRUE, show_ev = TRUE), "Setting shown_ev = FALSE")

})


test_that("plot_cbar() runs for all transition displays, population sizes and labels", {

  pdf(NULL); on.exit(dev.off())

  for (st in 0:3) {

    for (hz in c(TRUE, FALSE)) {

      expect_no_error(plot_cbar(r = .5, t = 3, show_trans = st, horizontal = hz))

    }

  }

  # Axis labels depend on N (100: "Percentage", 1: "Probability", else: "Frequency"):
  for (n in c(100, 1, 50)) {

    expect_no_error(plot_cbar(r = .5, t = 3, N = n, N_max = n))

  }

  expect_no_error(plot_cbar(r = .5, t = 3, show_n = TRUE, show_ev = FALSE))

  expect_no_error(plot_cbar(r = .5, t = 3, show_bin = TRUE, show_ev = FALSE))

})


# ----------
# eof.
