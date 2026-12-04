# Tests (20): plot_crisk()
# 2026 12 04
# ------------------------

# (Output is discarded to a null PDF device.)


# Helper: Run a plot call on a null device, checking that it does not fail.
run_plot <- function(expr) {
  pdf(NULL); on.exit(dev.off())
  expect_no_error(suppressWarnings(suppressMessages(expr)))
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
  run_plot(plot_crisk(x, y, x_from = 44))
  run_plot(plot_crisk(x, y, x_from = 40, x_to = 60))
  run_plot(plot_crisk(x, y, x_from = 44, x_to = 64))
  run_plot(plot_crisk(x, y, fit_curve = TRUE))

  run_plot(plot_crisk(x, y, 44, 64, show_pas = TRUE))
  run_plot(plot_crisk(x, y, 44, 64, show_rem = TRUE))
  run_plot(plot_crisk(x, y, 44, 64, show_pas = TRUE, show_rem = TRUE))
  run_plot(plot_crisk(x, y, 44, 64, show_aux = TRUE))
  run_plot(plot_crisk(x, y, 44, 64, show_aux = TRUE, show_pop = TRUE))
  run_plot(plot_crisk(x, y, 44, 64, show_aux = TRUE, show_num = TRUE))
  run_plot(plot_crisk(x, y, 44, 85, show_aux = TRUE, show_pop = TRUE, show_num = TRUE))

  run_plot(plot_crisk(x, y, x_from = 47, x_to = 67, fit_curve = TRUE,
                      show_pas = TRUE, show_rem = TRUE, show_aux = TRUE,
                      show_pop = TRUE, show_num = TRUE, show_inc = TRUE,
                      show_grid = TRUE, mar_notes = TRUE))

  # data frame input and other scales:
  run_plot(plot_crisk(data.frame(x = x, y = y), x_from = 44, x_to = 64))
  run_plot(plot_crisk(x = 2:10, y = seq(12, 28, by = 2), x_from = 4.5, x_to = 8.5,
                      show_aux = TRUE, show_num = TRUE))

})


# ----------
# eof.
