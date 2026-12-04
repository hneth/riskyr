# Tests (20): plot_crisk()
# 2026 12 04
# ------------------------

# (Output is discarded to a null PDF device.)


# Helper: Run a plot call on a null device, checking that it does not fail
# and that it creates the message(s) matching the pattern(s) in msg (if any):
run_plot <- function(expr, msg = NULL) {

  pdf(NULL); on.exit(dev.off())

  run <- function() suppressWarnings(expr)

  for (m in msg) {  # wrap call in one expect_message() per message:

    run <- local({
      f <- run; pat <- m
      function() expect_message(f(), pat)
    })

  }

  expect_no_error(run())

}


test_that("plot_crisk() runs for cumulative-risk data", {

  x <- seq(0, 100, by = 10)
  y <- c(0, 0, 0, 8, 24, 50, 70, 80, 83, 85, 85)

  pdf(NULL); on.exit(dev.off())

  expect_no_error(plot_crisk(x, y))
  expect_no_error(plot_crisk(x, y, fit_curve = TRUE))
  expect_no_error(plot_crisk(x, y, x_from = 30,
                             show_pas = TRUE, show_rem = TRUE, show_pop = TRUE))

})


test_that("plot_crisk() runs for all display options", {

  x <- seq(0, 100, by = 10)
  y <- c(0, 0, 0, 8, 24, 50, 70, 80, 83, 85, 85)

  run_plot(plot_crisk(x, y))
  run_plot(plot_crisk(x, y, x_from = 40))
  run_plot(plot_crisk(x, y, x_from = 44), msg = "x_from is not in x")
  run_plot(plot_crisk(x, y, x_from = 40, x_to = 60))
  run_plot(plot_crisk(x, y, x_from = 44, x_to = 64), msg = "x_from is not in x")
  run_plot(plot_crisk(x, y, fit_curve = TRUE))

  run_plot(plot_crisk(x, y, 44, 64, show_pas = TRUE), msg = "x_from is not in x")
  run_plot(plot_crisk(x, y, 44, 64, show_rem = TRUE), msg = "x_from is not in x")
  run_plot(plot_crisk(x, y, 44, 64, show_pas = TRUE, show_rem = TRUE), msg = "x_from is not in x")
  run_plot(plot_crisk(x, y, 44, 64, show_aux = TRUE), msg = "x_from is not in x")
  run_plot(plot_crisk(x, y, 44, 64, show_aux = TRUE, show_pop = TRUE), msg = "x_from is not in x")
  run_plot(plot_crisk(x, y, 44, 64, show_aux = TRUE, show_num = TRUE), msg = "x_from is not in x")
  run_plot(plot_crisk(x, y, 44, 85, show_aux = TRUE, show_pop = TRUE, show_num = TRUE), msg = "x_from is not in x")

  run_plot(plot_crisk(x, y, x_from = 47, x_to = 67, fit_curve = TRUE,
                      show_pas = TRUE, show_rem = TRUE, show_aux = TRUE,
                      show_pop = TRUE, show_num = TRUE, show_inc = TRUE,
                      show_grid = TRUE, mar_notes = TRUE))

  # data frame input and other scales:
  run_plot(plot_crisk(data.frame(x = x, y = y), x_from = 44, x_to = 64), msg = "x_from is not in x")
  run_plot(plot_crisk(x = 2:10, y = seq(12, 28, by = 2), x_from = 4.5, x_to = 8.5,
                      show_aux = TRUE, show_num = TRUE), msg = "x_from is not in x")

})


test_that("plot_crisk() comments on and corrects unusual inputs (with messages)", {

  x <- seq(0, 100, by = 10)
  y <- c(0, 0, 0, 8, 24, 50, 70, 80, 83, 85, 85)

  pdf(NULL); on.exit(dev.off())

  # x and y of different lengths:
  expect_message(res <- plot_crisk(x, y[-1]), "same length")

  expect_true(is.na(res))

  # y not increasing:
  expect_message(plot_crisk(x, rev(y)), "monotonically increasing")

  # x_from / x_to beyond the range of x:
  expect_message(expect_message(plot_crisk(x, y, x_from = -10, x_to = 50),
                                "lower than min"),
                 "x_from is not in x")

  expect_message(expect_message(plot_crisk(x, y, x_from = 50, x_to = 120),
                                "exceeds max"),
                 "x_to is not in x")

  # x_to without x_from:
  expect_message(plot_crisk(x, y, x_to = 60), "x_to without x_from")

  # Swapped x_from and x_to:
  expect_message(plot_crisk(x, y, x_from = 60, x_to = 40), "Swapping values")

  # Interval values that are not in x require a fitted curve:
  expect_message(plot_crisk(x, y, x_from = 44), "x_from is not in x")

  expect_message(plot_crisk(x, y, x_from = 40, x_to = 64), "x_to is not in x")

})


test_that("plot_crisk() requires x_from for passed risk, remaining risk and population parts", {

  x <- seq(0, 100, by = 10)
  y <- c(0, 0, 0, 8, 24, 50, 70, 80, 83, 85, 85)

  pdf(NULL); on.exit(dev.off())

  expect_message(plot_crisk(x, y, show_pas = TRUE), "passed risk requires x_from")

  expect_message(plot_crisk(x, y, show_rem = TRUE), "remaining risk requires x_from")

  expect_message(plot_crisk(x, y, show_pop = TRUE), "population parts requires x_from")

})


test_that("plot_crisk() handles fitted curves, ranges, labels and deprecated arguments", {

  x <- seq(0, 100, by = 10)
  y <- c(0, 0, 0, 8, 24, 50, 70, 80, 83, 85, 85)

  # x_to only (fitted values):
  run_plot(plot_crisk(x, y, x_to = 60, fit_curve = TRUE), msg = "x_to without x_from")
  run_plot(plot_crisk(x, y, x_to = 60, fit_curve = TRUE, show_pas = TRUE), msg = "x_to without x_from")

  # x_from and x_to off the data, with fitted curve and all parts:
  run_plot(plot_crisk(x, y, x_from = 35, x_to = 72, fit_curve = TRUE,
                      show_pas = TRUE, show_rem = TRUE, show_pop = TRUE,
                      show_aux = TRUE, show_num = TRUE))
  run_plot(plot_crisk(x, y, x_from = 35, fit_curve = TRUE, show_pop = TRUE))

  # Only remaining risk, incl. max remaining risk and increments:
  run_plot(plot_crisk(x, y, x_from = 30, only_remaining_risk = TRUE, show_rem = TRUE))
  run_plot(plot_crisk(x, y, x_from = 30, show_rem = TRUE, show_max_rem_risk = TRUE,
                      show_inc = TRUE, show_aux = TRUE, show_num = TRUE))
  run_plot(plot_crisk(x, y, x_from = 30, x_to = 60, show_inc = TRUE, show_num = TRUE,
                      show_pas = TRUE, show_pop = TRUE, show_grid = TRUE))

  # Labels, arrows and notes:
  run_plot(plot_crisk(x, y, x_from = 30, show_pop = TRUE, arr_c = 6,
                      main = NULL, sub = NA, y2_lbl = "Remaining", mar_notes = TRUE))
  run_plot(plot_crisk(x, y, main = NA, sub = "Subtitle", fit_curve = TRUE, mar_notes = TRUE))
  run_plot(plot_crisk(x, y, x_from = 30, show_pop = TRUE, show_num = TRUE,
                      y_lbl = "Risk", x_lbl = "Years", sub = ""))

  # Population at low risk (y_max < 100) and near axis label:
  y_low <- y / 4
  run_plot(plot_crisk(x, y_low, x_from = 40, show_pop = TRUE, show_pas = TRUE, show_num = TRUE))
  run_plot(plot_crisk(x, y, x_from = 50, show_pop = TRUE, show_num = TRUE, show_pas = TRUE))

  # Deprecated argument:
  pdf(NULL); on.exit(dev.off())
  expect_message(plot_crisk(x, y, title_lbl = "Old title"), "deprecated")

})


# ----------
# eof.
