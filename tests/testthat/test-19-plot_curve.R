# Tests (19): plot_curve()
# 2026 12 04
# ------------------------

# Goal: Verify that plot_curve() RUNS for all metrics, labels, scalings, ranges, uncertainty polygons
# and unusual probability sets. (Output is discarded to a null PDF device.)


# Helper: Run a plot call on a null device, checking that it does not fail.
run_plot <- function(expr) {

  pdf(NULL); on.exit(dev.off())
  expect_no_error(suppressWarnings(suppressMessages(expr)))

}


test_that("plot_curve() runs for key arguments (selections and uncertainty)", {

  pdf(NULL); on.exit(dev.off())

  # Curves:
  expect_no_error(plot_curve(what = "all", aux_line = TRUE))
  expect_no_error(plot_curve(what = c("PPV", "NPV", "acc"), uc = .10))

})


test_that("plot_curve() runs across what / scale / uncertainty / label options", {

  pdf(NULL); on.exit(dev.off())

  what_opts <- list("all", c("prev", "PPV", "NPV"), "PPV", "NPV", "acc", "ppod")
  for (w  in what_opts)      expect_no_error(plot_curve(what = w))
  for (ls in c(TRUE, FALSE)) expect_no_error(plot_curve(log_scale = ls))
  for (al in c(TRUE, FALSE)) expect_no_error(plot_curve(aux_line  = al))
  for (uc in c(0, .10))      expect_no_error(plot_curve(uc = uc))
  for (pl in c("def", "nam", "num", "namnum", "abb", "mix", "min", "no")) {

    expect_no_error(plot_curve(p_lbl = pl))

  }

})


test_that("plot_curve() runs for all metrics, labels and scalings", {

  run_plot(plot_curve(prev = .15, sens = .85, spec = .75, what = "all"))

  for (w in c("prev", "PPV", "NPV", "ppod", "acc")) {

    run_plot(plot_curve(prev = .15, sens = .85, spec = .75, what = w))

  }

  for (pl in c("def", "abb", "nam", "num", "namnum", "no")) {

    run_plot(plot_curve(prev = .15, sens = .85, spec = .75, what = "all", p_lbl = pl))

  }

  run_plot(plot_curve(prev = .15, sens = .85, spec = .75, log_scale = TRUE))
  run_plot(plot_curve(prev = .15, sens = .85, spec = .75, uc = .1))
  run_plot(plot_curve(prev = .15, sens = .85, spec = .75, show_points = FALSE, aux_line = FALSE))
  run_plot(plot_curve(prev = .15, sens = .85, spec = .75, prev_range = c(.1, .5), mar_notes = TRUE))
  run_plot(plot_curve(prev = .15, mirt = .15, fart = .25, p_lwd = 1, sub = "Subtitle"))

})


test_that("plot_curve() handles missing, multiple and invalid prevalence values", {

  # No prev, but valid sens/spec pairs:
  run_plot(plot_curve(prev = NA, sens = .85, spec = .75))
  run_plot(plot_curve(prev = NA, mirt = .15, fart = .25, what = "all"))

  # Multiple prev values (points are labeled by numeric values):
  run_plot(plot_curve(prev = c(.1, .3, .6), sens = .85, spec = .75, what = "all"))
  run_plot(plot_curve(prev = c(.1, .3, .6), sens = .85, spec = .75, what = "all", p_lbl = "num"))
  run_plot(plot_curve(prev = c(.1, .3), mirt = .15, fart = .25, show_points = FALSE))
  run_plot(plot_curve(prev = c(.01, .3), sens = .85, spec = .75, log_scale = TRUE, what = "all"))

  # Invalid set (uses global prob):
  run_plot(plot_curve(prev = .5, sens = 2, spec = .5))
  run_plot(plot_curve(prev = c(.5, 2), sens = .5, spec = .5))

  # Robust handling of p_lbl and uc:
  run_plot(plot_curve(prev = .15, sens = .85, spec = .75, p_lbl = NULL))
  run_plot(plot_curve(prev = .15, sens = .85, spec = .75, p_lbl = NA))
  run_plot(plot_curve(prev = .15, sens = .85, spec = .75, uc = NULL))
  run_plot(plot_curve(prev = .15, sens = .85, spec = .75, uc = NA))

})


test_that("plot_curve() handles prev_range, uncertainty polygons and scales", {

  pp <- list(prev = .15, sens = .85, spec = .75)

  # Invalid and valid prev_range values:
  run_plot(do.call(plot_curve, c(pp, list(prev_range = "a"))))
  run_plot(do.call(plot_curve, c(pp, list(prev_range = c(.1, .2, .3)))))
  run_plot(do.call(plot_curve, c(pp, list(prev_range = c(.2, .5)))))  # prev below range

  # Uncertainty polygons for all metrics, scales and ranges:
  for (w in list("prev", "PPV", "NPV", "ppod", "acc", "all")) {

    for (ls in c(FALSE, TRUE)) {

      for (rng in list(c(0, 1), c(.05, .5), c(.001, .2))) {

        for (uc in c(.1, .3)) {

          run_plot(do.call(plot_curve, c(pp, list(what = w, log_scale = ls,
                                                  prev_range = rng, uc = uc))))

        }

      }

    }

  }

  # Labels and points for all metrics, scales and ranges:

  for (w in list("prev", "PPV", "NPV", "ppod", "acc", "all")) {

    for (pl in c("def", "abb", "nam", "num", "namnum", "no")) {

      run_plot(do.call(plot_curve, c(pp, list(what = w, p_lbl = pl, log_scale = TRUE,
                                              prev_range = c(.01, .5), mar_notes = TRUE))))

    }

  }

  # Auxiliary lines and colors:
  run_plot(do.call(plot_curve, c(pp, list(what = "all", aux_line = FALSE, uc = .2))))
  run_plot(do.call(plot_curve, c(pp, list(what = "all", col_pal = pal_bwp))))
  run_plot(do.call(plot_curve, c(pp, list(what = c("PPV", "NPV"), main = NA, sub = NA))))

})


test_that("plot_curve() handles colors, high prevalence, deprecated and default arguments", {

  pdf(NULL); on.exit(dev.off())

  # Color vectors (one color per metric):
  run_plot(plot_curve(prev = .15, sens = .85, spec = .75,
                      what = c("prev", "PPV", "NPV", "ppod", "acc"),
                      what_col = c("red", "blue", "green", "orange", "purple")))
  run_plot(plot_curve(prev = .15, sens = .85, spec = .75,
                      what = c("PPV", "NPV"), what_col = c("blue", "green")))

  # High prevalence (labels on the left), with and without raised points:
  for (pv in c(.60, .85, .95, .99)) {

    run_plot(plot_curve(prev = pv, sens = .85, spec = .75, what = "all", mar_notes = TRUE))
    run_plot(plot_curve(prev = pv, sens = .60, spec = .60, what = "all", uc = .05))

  }

  # Very low prevalence and several values with uncertainty:
  run_plot(plot_curve(prev = .005, sens = .85, spec = .75, what = "all", uc = .2))
  run_plot(plot_curve(prev = c(.005, .5, .9), sens = .85, spec = .75, what = "all", uc = .1))

  # Only mirt and fart (and no prev):
  run_plot(plot_curve(prev = NA, sens = NA, mirt = .15, spec = NA, fart = .25))

  # Default selection and labels:
  run_plot(plot_curve(what = "def"))
  run_plot(plot_curve(what = "default"))
  run_plot(plot_curve(main = NULL, sub = NULL))
  run_plot(plot_curve(cex_lbl = .4))

  # Deprecated title:
  expect_message(plot_curve(title_lbl = "Old title"), "deprecated")

  # Uncertainty note in margin:
  run_plot(plot_curve(prev = .15, sens = .85, spec = .75, uc = .1, mar_notes = TRUE))

  # Unknown prevalence input:
  expect_message(plot_curve(prev = NA), "No prevalence value")

})


# ----------
# eof.
