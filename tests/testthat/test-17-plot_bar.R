# Tests (17): plot_bar()
# 2026 12 04
# ----------------------

# (Output is discarded to a null PDF device.)


# Helper: Run a plot call on a null device, checking that it does not fail.
run_plot <- function(expr) {

  pdf(NULL); on.exit(dev.off())
  expect_no_error(suppressWarnings(suppressMessages(expr)))

}


test_that("plot_bar() runs for key arguments (directions and color palettes)", {

  pdf(NULL); on.exit(dev.off())

  # Bars (with directions / selections and color palettes):
  expect_no_error(plot_bar(dir = 1, col_pal = pal_bwp))
  expect_no_error(plot_bar(dir = 2, col_pal = pal_mbw))
  expect_no_error(plot_bar(dir = 3, col_pal = pal_out))

})


test_that("plot_bar() runs across by / dir / scale / label options", {

  pdf(NULL); on.exit(dev.off())

  for (b  in c("all", "cd", "dc", "ac")) expect_no_error(plot_bar(by = b))      # by
  for (d  in c(1, 2, 3))                 expect_no_error(plot_bar(dir = d))     # dir
  for (sc in c("f", "p"))                expect_no_error(plot_bar(scale = sc))  # scale
  for (fl in c("num", "nam", "abb", "namnum", "def", "no")) expect_no_error(plot_bar(f_lbl = fl))  # f_lbl

})


test_that("plot_bar() runs for all perspectives, directions and scalings", {

  for (by in c("all", "cd", "dc", "ac")) {

    for (d in 1:2) {

      run_plot(plot_bar(prev = .15, sens = .85, spec = .75, N = 100, by = by, dir = d))

    }

  }

  for (sc in c("f", "p")) {

    run_plot(plot_bar(prev = .15, sens = .85, spec = .75, N = 100, scale = sc))

  }

  for (fl in c("def", "abb", "nam", "num", "namnum", "no")) {

    run_plot(plot_bar(prev = .15, sens = .85, spec = .75, N = 100, f_lbl = fl))

  }

  run_plot(plot_bar(prev = .15, sens = .85, spec = .75, N = 100, f_lwd = 2, lty = 2,
                    round = FALSE, sample = TRUE, mar_notes = TRUE, sub = "Subtitle"))

})


# ----------
# eof.
