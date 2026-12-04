# Tests (F): Plot smoke tests
# 2026 12 04
# ---------------------------

# Goal: A plot's visual correctness can't easily be asserted,
# but we can verify that each plot type RUNS without error.
# (Output is discarded to a null PDF device.)


test_that("all main plot types run without error", {

  s <- riskyr(prev = .1, sens = .8, spec = .9, N = 1000)

  pdf(NULL); on.exit(dev.off())

  for (ty in c("prism", "tree", "tab", "area", "bar", "icons", "curve", "plane")) {

    expect_no_error(plot(s, type = ty))

  }

})


test_that("the default plot() and type aliases run without error", {

  s <- riskyr(prev = .10, sens = .80, spec = .90, N = 1000)

  pdf(NULL); on.exit(dev.off())

  expect_no_error(plot(s))                   # default (= "prism")
  expect_no_error(plot(s, type = "mosaic"))  # alias of "area"
  expect_no_error(plot(s, type = "net"))     # alias of "prism"
  expect_no_error(plot(s, type = "fbar"))    # alias of "bar"

})


test_that("every exported plot_*() function runs with default arguments", {

  pdf(NULL); on.exit(dev.off())

  # The exported plot_*() functions that work from package defaults:
  plot_fns <- c("plot_area", "plot_bar", "plot_curve", "plot_fnet",
                "plot_icons", "plot_plane", "plot_prism", "plot_tab")

  for (fn in plot_fns) {

    expect_no_error(do.call(fn, list()))

  }

})


test_that("deprecated plot functions still run (plot_mosaic, plot_tree)", {

  pdf(NULL); on.exit(dev.off())

  expect_no_error(expect_message(plot_mosaic(), "is deprecated"))  # deprecated -> delegates to plot_area()

  expect_no_error(expect_message(plot_tree(), "is deprecated"))    # deprecated -> delegates to plot_prism()

})


test_that("plot_crisk() runs for cumulative-risk data", {

  x <- seq(0, 100, by = 10)
  y <- c(0, 0, 0, 8, 24, 50, 70, 80, 83, 85, 85)

  pdf(NULL); on.exit(dev.off())

  expect_no_error(plot_crisk(x, y))
  expect_no_error(plot_crisk(x, y, fit_curve = TRUE))
  expect_no_error(plot_crisk(x, y, x_from = 30,
                             show_pas = TRUE, show_rem = TRUE, show_pop = TRUE))

})


test_that("key plot arguments run without error", {

  pdf(NULL); on.exit(dev.off())

  # Perspectives / layouts (using various color palettes):
  expect_no_error(plot_prism(by = "cddc", area = "hr"))
  expect_no_error(plot_prism(by = "cd", col_pal = pal_mod))

  # Area / mosaic plot:
  expect_no_error(plot_area(by = "cddc", scale = "f", col_pal = pal_kn))
  expect_no_error(plot_area(scale = "p", col_pal = pal_unikn))

  # Frequency net:
  expect_no_error(plot_fnet(by = "cddc", col_pal = pal_mod))
  expect_no_error(plot_fnet(by = "cd", col_pal = pal_rgb,
                            arr_c = 2, joint_p = FALSE, p_scale = TRUE))

  # Table / 2x2 matrix:
  expect_no_error(plot_tab(by = "cddc",  col_pal = pal_bw))
  expect_no_error(plot_tab(by = "cdac",  col_pal = pal_rgb, p_lbl = "all"))

  # Bars (with directions / selections and color palettes):
  expect_no_error(plot_bar(dir = 1, col_pal = pal_bwp))
  expect_no_error(plot_bar(dir = 2, col_pal = pal_mbw))
  expect_no_error(plot_bar(dir = 3, col_pal = pal_out))

  # Curves:
  expect_no_error(plot_curve(what = "all", aux_line = TRUE))
  expect_no_error(plot_curve(what = c("PPV", "NPV", "acc"), uc = .10))

  # Plane:
  expect_no_error(plot_plane(what = "PPV", step_size = .333))
  expect_no_error(plot_plane(what = "acc", what_col = "green4", line_col = "gold"))

})


# -- Parameterized option sweeps (exercise plot-option branches) ----------

# Goal: Each option value is swept once (other options at their defaults,
#       to a null device), verifying that every documented option value runs.

test_that("plot_prism() and plot_fnet() run across their option values", {

  pdf(NULL); on.exit(dev.off())

  by2  <- c("cddc", "cdac", "dccd", "dcac", "accd", "acdc")  # 2-perspective combos
  flbl <- c("num", "nam", "abb", "namnum", "def", "no")
  plbl <- c("mix", "def", "nam", "num", "namnum", "abb", "min", "no")

  for (fn in c("plot_prism", "plot_fnet")) {

    for (b  in by2)                 expect_no_error(do.call(fn, list(by    = b)))
    for (a  in c("no", "hr", "sq")) expect_no_error(do.call(fn, list(area  = a)))
    for (sc in c("p", "f"))         expect_no_error(do.call(fn, list(scale = sc)))
    for (fl in flbl)                expect_no_error(do.call(fn, list(f_lbl = fl)))
    for (pl in plbl)                expect_no_error(do.call(fn, list(p_lbl = pl)))

  }

})


test_that("plot_area() and plot_tab() run across their option values", {

  pdf(NULL); on.exit(dev.off())

  by1  <- c("cddc", "cd", "dc", "ac")
  flbl <- c("num", "nam", "abb", "namnum", "def", "no")
  plbl <- c("mix", "def", "nam", "num", "namnum", "abb", "min", "no")

  for (fn in c("plot_area", "plot_tab")) {

    for (b  in by1)                 expect_no_error(do.call(fn, list(by    = b)))
    for (a  in c("sq", "no", "hr")) expect_no_error(do.call(fn, list(area  = a)))
    for (sc in c("p", "f"))         expect_no_error(do.call(fn, list(scale = sc)))
    for (fl in flbl)                expect_no_error(do.call(fn, list(f_lbl = fl)))
    for (pl in plbl)                expect_no_error(do.call(fn, list(p_lbl = pl)))

  }

})


test_that("plot_bar() runs across by / dir / scale / label options", {

  pdf(NULL); on.exit(dev.off())

  for (b  in c("all", "cd", "dc", "ac")) expect_no_error(plot_bar(by = b))
  for (d  in c(1, 2, 3))                 expect_no_error(plot_bar(dir = d))
  for (sc in c("f", "p"))                expect_no_error(plot_bar(scale = sc))
  for (fl in c("num", "nam", "abb", "namnum", "def", "no")) expect_no_error(plot_bar(f_lbl = fl))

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


test_that("plot_plane() and plot_icons() run across their option values", {

  pdf(NULL); on.exit(dev.off())

  for (w in c("PPV", "NPV", "acc", "ppod")) expect_no_error(plot_plane(what = w))

  arr_types <- c("array", "mosaic", "equal", "fillleft", "filltop", "scatter", "shuffledarray")
  for (at in arr_types)                  expect_no_error(plot_icons(arr_type = at))
  for (b  in c("all", "cd", "dc", "ac")) expect_no_error(plot_icons(by = b))

})


test_that("plot_cbar() (cumulative-risk bars) runs across its options", {

  pdf(NULL); on.exit(dev.off())

  expect_no_error(riskyr:::plot_cbar(r = .5, t = 3))
  expect_no_error(riskyr:::plot_cbar(r = c(.1, .3, .5)))                      # vector of risks
  expect_no_error(riskyr:::plot_cbar(r = .5, t = 3, horizontal = FALSE))
  expect_no_error(riskyr:::plot_cbar(r = .5, t = 3, sort = TRUE))
  expect_no_error(riskyr:::plot_cbar(r = .5, t = 3,
                                     show_ev = FALSE, show_n = TRUE, show_bin = TRUE))

})


# ----------
# eof.
