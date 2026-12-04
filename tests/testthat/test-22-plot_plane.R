# Tests (22): plot_plane()
# 2026 12 04
# ------------------------

# Goal: Verify that plot_plane() RUNS for missing, multiple and invalid sens/spec values,
# unusual 'what' arguments, ranges, titles and colors.
# (Output is discarded to a null PDF device.)


# Helper: Run a plot call on a null device, checking that it does not fail.
run_plot <- function(expr) {
  pdf(NULL); on.exit(dev.off())
  expect_no_error(suppressWarnings(suppressMessages(expr)))
}


test_that("plot_plane() runs for key arguments (metrics and colors)", {

  pdf(NULL); on.exit(dev.off())

  # Plane:
  expect_no_error(plot_plane(what = "PPV", step_size = .333))
  expect_no_error(plot_plane(what = "acc", what_col = "green4", line_col = "gold"))

})


test_that("plot_plane() runs across its option values", {

  pdf(NULL); on.exit(dev.off())

  for (w in c("PPV", "NPV", "acc", "ppod")) expect_no_error(plot_plane(what = w))

})


test_that("plot_plane() runs for all metrics and options", {

  for (w in c("PPV", "NPV", "ppod", "acc")) {

    run_plot(plot_plane(prev = .15, sens = .85, spec = .75, what = w))

  }

  for (pl in c("def", "abb", "nam", "num", "namnum", "no")) {

    run_plot(plot_plane(prev = .15, sens = .85, spec = .75, p_lbl = pl))

  }

  run_plot(plot_plane(prev = .15, sens = .85, spec = .75, show_points = FALSE,
                      sens_range = c(.2, .8), spec_range = c(.2, .8), step_size = .1,
                      theta = 30, phi = 20, mar_notes = TRUE))

})


test_that("plot_plane() handles missing, multiple and invalid sens/spec values", {

  # No sens or no spec (plane without points):
  run_plot(plot_plane(prev = .15, sens = NA, spec = .75))
  run_plot(plot_plane(prev = .15, sens = .85, spec = NA))
  run_plot(plot_plane(prev = .15, mirt = NA, fart = NA))

  # Multiple values (several points on the plane), for all metrics and label types:
  for (w in c("PPV", "NPV", "ppod", "acc")) {

    run_plot(plot_plane(prev = .15, sens = c(.6, .8, .9), spec = c(.5, .7, .9), what = w))
    run_plot(plot_plane(prev = .15, sens = c(.6, .8), spec = .75, what = w, p_lbl = "num"))
    run_plot(plot_plane(prev = .15, sens = .85, spec = c(.6, .8), what = w, p_lbl = "nam"))

  }

  for (pl in c("def", "abb", "nam", "num", "namnum", "no")) {

    run_plot(plot_plane(prev = .15, sens = c(.6, .8), spec = c(.5, .9), p_lbl = pl))

  }

  run_plot(plot_plane(prev = .15, sens = c(.6, .8), spec = c(.5, .9), show_points = FALSE))

  # Complements instead of sens/spec:
  run_plot(plot_plane(prev = .15, mirt = .15, fart = .25))

  # Invalid sets (fall back to global prob):
  run_plot(plot_plane(prev = NA))
  run_plot(plot_plane(prev = .5, sens = 2, spec = .5))
  run_plot(plot_plane(prev = 2, sens = .5, spec = .5))

})


test_that("plot_plane() interprets unusual 'what' arguments", {

  pp <- list(prev = .15, sens = .85, spec = .75)
  call_fn <- function(...) run_plot(do.call(plot_plane, c(pp, list(...))))

  call_fn(what = NULL)
  call_fn(what = NA)
  call_fn(what = "def")
  call_fn(what = "default")
  call_fn(what = "xyz")       # invalid: PPV plane instead
  call_fn(what = "ppv")       # lower case
  call_fn(what = "Npv")
  call_fn(what = "PPOD")

})


test_that("plot_plane() verifies ranges, titles and colors", {

  pp <- list(prev = .15, sens = .85, spec = .75)
  call_fn <- function(...) run_plot(do.call(plot_plane, c(pp, list(...))))

  # Invalid or restrictive ranges:
  call_fn(sens_range = "a")
  call_fn(spec_range = c(.1, .2, .3))
  call_fn(sens_range = c(.9, 1))   # sens below range
  call_fn(spec_range = c(0, .5))   # spec above range
  call_fn(sens_range = c(.5, 1), spec_range = c(.5, 1), step_size = .1)

  # Titles and margin notes:
  call_fn(main = NA)
  call_fn(main = NULL, sub = NULL)
  call_fn(sub = NA)
  call_fn(main = "Main", sub = "Sub", mar_notes = TRUE)

  # Colors, point options and angles:
  call_fn(what_col = "gold", line_col = "grey50", point_col = "red")
  call_fn(col_pal = pal_bwp)
  call_fn(col_pal = pal_mod, what = "acc")
  call_fn(theta = 60, phi = 30, step_size = .1)
  call_fn(cex_lbl = 1.2, p_lbl = "namnum")

})


# ----------
# eof.
