# Tests (15): plot_prism()
# 2026 12 04
# ------------------------

# Goal: Verify that plot_prism() RUNS for every perspective x scaled area x scale,
# its argument aliases, and robustness branches.
# (Output is discarded to a null PDF device.)


# Helper: Run a plot call on a null device, checking that it does not fail.
run_plot <- function(expr) {

  pdf(NULL); on.exit(dev.off())
  expect_no_error(suppressWarnings(suppressMessages(expr)))

}


by_all <- c("cd", "dc", "ac", "cddc", "cdac", "dccd", "dcac", "accd", "acdc")


test_that("plot_prism() runs for key arguments (layouts and color palettes)", {

  pdf(NULL); on.exit(dev.off())

  # Perspectives / layouts (using various color palettes):
  expect_no_error(plot_prism(by = "cddc", area = "hr"))
  expect_no_error(plot_prism(by = "cd", col_pal = pal_mod))

})


test_that("plot_prism() runs across its option values", {

  pdf(NULL); on.exit(dev.off())

  by2  <- c("cddc", "cdac", "dccd", "dcac", "accd", "acdc")  # 2-perspective combos
  flbl <- c("num", "nam", "abb", "namnum", "def", "no")
  plbl <- c("mix", "def", "nam", "num", "namnum", "abb", "min", "no")

  fn <- "plot_prism"

  for (b  in by2)                 expect_no_error(do.call(fn, list(by    = b)))
  for (a  in c("no", "hr", "sq")) expect_no_error(do.call(fn, list(area  = a)))
  for (sc in c("p", "f"))         expect_no_error(do.call(fn, list(scale = sc)))
  for (fl in flbl)                expect_no_error(do.call(fn, list(f_lbl = fl)))
  for (pl in plbl)                expect_no_error(do.call(fn, list(p_lbl = pl)))

})


test_that("plot_prism() runs for all perspectives, areas and label types", {

  for (by in c("cd", "dc", "ac", "cddc", "cdac", "dccd", "dcac", "accd", "acdc")) {

    run_plot(plot_prism(prev = .15, sens = .85, spec = .75, N = 100, by = by))

  }

  for (ar in c("no", "hr", "sq")) {

    for (sc in c("p", "f")) {

      run_plot(plot_prism(prev = .15, sens = .85, spec = .75, N = 100, area = ar, scale = sc))

    }

  }

  for (pl in c("def", "abb", "min", "mix", "nam", "num", "namnum", "no")) {

    run_plot(plot_prism(prev = .15, sens = .85, spec = .75, N = 100, p_lbl = pl, p_scale = TRUE))

  }

  for (fl in c("def", "abb", "nam", "num", "namnum", "no")) {

    run_plot(plot_prism(prev = .15, sens = .85, spec = .75, N = 100, f_lbl = fl))

  }

  run_plot(plot_prism(prev = .15, sens = .85, spec = .75, N = 100,
                      f_lwd = 1, p_lwd = 2, arr_c = -3, round = FALSE,
                      sample = TRUE, mar_notes = TRUE, sub = "Subtitle"))

})


test_that("plot_prism() runs for every perspective x scaled area x scale", {

  for (by in by_all) {

    for (ar in c("hr", "sq")) {

      for (sc in c("p", "f")) {

        run_plot(plot_prism(prev = .15, sens = .85, spec = .75, N = 100,
                            by = by, area = ar, scale = sc, p_lbl = "def"))

      }

    }

  }

})


test_that("plot_prism() runs for every perspective with unscaled areas and p_scale", {

  for (by in by_all) {

    run_plot(plot_prism(prev = .15, sens = .85, spec = .75, N = 100,
                        by = by, area = "no", p_lbl = "num", p_scale = TRUE))

    run_plot(plot_prism(prev = .15, sens = .85, spec = .75, N = 100,
                        by = by, area = "sq", p_lbl = "num", p_scale = TRUE, arr_c = NA))

  }

})


test_that("plot_prism() accepts area and scale aliases and notes scaling", {

  pp <- list(prev = .15, sens = .85, spec = .75, N = 100)
  call_fn <- function(...) run_plot(do.call(plot_prism, c(pp, list(...))))

  for (a in c("horizontal", "hrect", "hbar", "h", "bar", "bars")) { call_fn(area = a) }
  for (a in c("square", "squares", "SQ")) { call_fn(area = a) }
  for (a in list(NULL, NA, "none", "fix")) { call_fn(area = a) }

  for (s in c("freq", "prob", "F", "P")) { call_fn(scale = s, area = "sq") }

  call_fn(scale = NULL, area = "sq")
  call_fn(scale = NA, area = "hr")

  # Note on scaling (margin note):
  call_fn(area = "sq", scale = "f", mar_notes = TRUE)
  call_fn(area = "hr", scale = "f", mar_notes = TRUE, by = "dcac")

})


test_that("plot_prism() handles unusual perspectives, labels and sizes", {

  pp <- list(prev = .15, sens = .85, spec = .75, N = 100)
  call_fn <- function(...) run_plot(do.call(plot_prism, c(pp, list(...))))

  # Perspectives:
  call_fn(by = NULL)
  call_fn(by = NA)
  call_fn(by = "cdcd")
  call_fn(by = "xx")
  call_fn(by = "cdxx")
  call_fn(by = "all")

  # Probability labels, arrows and sizes:
  for (pl in list(NA, NULL, "", "NULL", "na")) { call_fn(p_lbl = pl) }
  call_fn(arr_c = NULL, p_lbl = "def")
  call_fn(arr_c = NA, area = "hr", p_lbl = "def")
  call_fn(arr_c = NA, p_scale = TRUE, p_lbl = "def")
  call_fn(main = NA)
  call_fn(main = "", sub = "")
  call_fn(main = NULL, sub = NULL)
  call_fn(sub = NA)
  call_fn(cex_lbl = NA)
  call_fn(cex_lbl = NULL)  # (formerly failed: default cex_p_lbl = cex_lbl - .05 was negative)
  call_fn(cex_lbl = 0)
  call_fn(cex_lbl = NULL, cex_p_lbl = .5)
  call_fn(by = "cdc")      # (formerly failed in read_by(): 3-character by)
  call_fn(by = "acd", p_lbl = "def")
  call_fn(cex_p_lbl = NULL, p_lbl = "def")
  call_fn(cex_p_lbl = 0, p_lbl = "def")

  # Deprecated title_lbl:
  pdf(NULL); on.exit(dev.off())
  expect_message(suppressWarnings(do.call(plot_prism, c(pp, list(title_lbl = "Old title")))),
                 "deprecated")

  # Palettes (including white/equal background):
  call_fn(col_pal = pal_bwp)
  call_fn(col_pal = pal_bwp, p_lbl = "def", area = "sq")
  call_fn(col_pal = pal_mod, area = "hr")

})


test_that("plot_prism() handles invalid probability sets", {

  run_plot(plot_prism(prev = NA))
  run_plot(plot_prism(prev = .5, sens = 2, spec = .5))
  run_plot(plot_prism(prev = .15, mirt = .15, fart = .25, N = 100, area = "sq", by = "accd"))

})


# ----------
# eof.
