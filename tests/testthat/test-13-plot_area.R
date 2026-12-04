# Tests (13): plot_area()
# 2026 12 04
# -----------------------

# Goal: Verify that plot_area() RUNS across its option values (perspectives, splits, scalings,
# label types, probability links) and corrects invalid or unusual arguments.
# (A plot's visual correctness cannot easily be asserted. Output is discarded to a null PDF device.)


# Helper: Run a plot call on a null device, checking that it does not fail.
run_plot <- function(expr) {
  pdf(NULL); on.exit(dev.off())
  expect_no_error(suppressWarnings(suppressMessages(expr)))
}


pr <- list(prev = .15, sens = .85, spec = .75, N = 1000)


by_all <- c("cddc", "cdac", "dccd", "dcac", "accd", "acdc")


test_that("plot_area() runs for key arguments (scaling and color palettes)", {

  pdf(NULL); on.exit(dev.off())

  # Area / mosaic plot:
  expect_no_error(plot_area(by = "cddc", scale = "f", col_pal = pal_kn))
  expect_no_error(plot_area(scale = "p", col_pal = pal_unikn))

})


test_that("plot_area() runs across its option values", {

  pdf(NULL); on.exit(dev.off())

  by2  <- c("cddc", "cdac", "dccd", "dcac", "accd", "acdc")  # 2-perspective combos
  flbl <- c("num", "nam", "abb", "namnum", "def", "no")
  plbl <- c("mix", "def", "nam", "num", "namnum", "abb", "min", "no")

  fn <- "plot_area"

  for (b  in by2)                 expect_no_error(do.call(fn, list(by    = b)))
  for (a  in c("sq", "no", "hr")) expect_no_error(do.call(fn, list(area  = a)))
  for (sc in c("p", "f"))         expect_no_error(do.call(fn, list(scale = sc)))
  for (fl in flbl)                expect_no_error(do.call(fn, list(f_lbl = fl)))
  for (pl in plbl)                expect_no_error(do.call(fn, list(p_lbl = pl)))

})


test_that("plot_area() runs for all perspectives, splits and scalings", {

  for (by in c("cddc", "cdac", "dccd", "dcac", "accd", "acdc")) {

    for (ps in c("v", "h")) {

      run_plot(plot_area(prev = pr$prev, sens = pr$sens, spec = pr$spec, N = pr$N,
                         by = by, p_split = ps))

    }

  }

  for (ar in c("sq", "no")) {

    for (sc in c("p", "f")) {

      run_plot(plot_area(prev = .15, sens = .85, spec = .75, N = 10,
                         area = ar, scale = sc, p_lbl = "def"))

    }

  }

})


test_that("plot_area() runs for all label types and options", {

  for (fl in c("def", "abb", "nam", "num", "namnum", "no")) {

    run_plot(plot_area(f_lbl = fl, f_lbl_sum = fl, f_lbl_hd = fl, p_lbl = "num",
                       prev = .15, sens = .85, spec = .75, N = 100))

  }

  for (pl in c("def", "abb", "nam", "num", "namnum", "no")) {

    run_plot(plot_area(p_lbl = pl, prev = .15, sens = .85, spec = .75, N = 100))

  }

  run_plot(plot_area(prev = .15, sens = .85, spec = .75, N = 100,
                     f_lbl_sep = ":\n", f_lbl = "namnum", f_lwd = 1,
                     gaps = c(.03, .03), sum_w = .2, round = FALSE,
                     mar_notes = TRUE, sub = "Subtitle", cex_p_lbl = .8))
  run_plot(plot_area(prev = .15, mirt = .15, fart = .25, N = 100, sample = TRUE))

})


test_that("plot_area() draw probability links for every by x p_split", {

  fn <- plot_area

  for (by in by_all) {

    for (ps in c("v", "h")) {

      for (pl in c("def", "num", "nam", "no")) {

        run_plot(fn(prev = .15, sens = .85, spec = .75, N = 100,
                    by = by, p_split = ps, p_lbl = pl))

      }

    }

  }

})


test_that("plot_area() combine links with scaling and area options", {

  fn <- plot_area

  for (ar in c("sq", "no")) {

    for (sc in c("p", "f")) {

      for (ps in c("v", "h")) {

        run_plot(fn(prev = .15, sens = .85, spec = .75, N = 20, area = ar, scale = sc,
                    p_split = ps, p_lbl = "namnum", f_lbl = "namnum", round = FALSE))

      }

    }

  }

})


test_that("plot_area() correct invalid or unusual arguments", {

  fn <- plot_area

  pp <- list(prev = .15, sens = .85, spec = .75, N = 100)
  call_fn <- function(...) run_plot(do.call(fn, c(pp, list(...))))

  # Perspectives (by):
  call_fn(by = NULL)
  call_fn(by = NA)
  call_fn(by = "all")
  call_fn(by = "CDDC")          # upper case
  call_fn(by = "cdcd")          # identical perspectives
  call_fn(by = "xxdc")          # invalid 1st perspective
  call_fn(by = "cdxx")          # invalid 2nd perspective
  call_fn(by = "dcxx")
  call_fn(by = "acxx")
  call_fn(by = "cdac", p_lbl = "def")

  # Area and scale aliases:
  call_fn(area = NULL)
  call_fn(area = NA)
  call_fn(area = "square")
  call_fn(area = "SQ")
  call_fn(scale = NULL)
  call_fn(scale = "freq")
  call_fn(scale = "prob")

  # Gaps:
  call_fn(gaps = NULL)
  call_fn(gaps = c(.03, .03))
  call_fn(gaps = c(-1, -1))
  call_fn(gaps = c(.02, .2))    # h_gap too large
  call_fn(gaps = "a")
  call_fn(gaps = 1)             # wrong length
  call_fn(gaps = c(NA, NA), p_split = "h")

  # Labels, sizes and arrows:
  call_fn(main = NA)
  call_fn(main = NULL, sub = NULL)
  call_fn(sub = NA)
  call_fn(cex_lbl = NULL)
  call_fn(cex_lbl = NA)
  call_fn(cex_lbl = 0)
  call_fn(cex_p_lbl = NULL, p_lbl = "def")
  call_fn(cex_p_lbl = 0, p_lbl = "def")
  call_fn(arr_c = NULL, p_lbl = "def")
  call_fn(f_lbl = NULL)         # (formerly failed: f_lbl_sep stayed NA)
  call_fn(f_lbl = NA)
  call_fn(f_lbl = "def", f_lbl_sep = ":\n")

  # Probability colors:
  call_fn(p_lbl = "def", col_p = "red")
  call_fn(p_lbl = "def", col_p = c("red", "blue"))

  # Palettes with a white or equal background:
  call_fn(col_pal = pal_bwp)
  call_fn(col_pal = pal_bwp, p_lbl = "def")
  call_fn(col_pal = pal_mod)

})


test_that("plot_area() handle invalid probability sets and borders", {

  fn <- plot_area

  call_fn <- function(...) run_plot(fn(...))

  # No valid set: fall back to global prob/freq:
  call_fn(prev = NA)
  call_fn(prev = .5, sens = 2, spec = .5)
  call_fn(prev = .5, sens = .5, spec = .5, N = 1000)

  # Border widths (clipped to [0, 1]):
  if (identical(fn, plot_area)) {

    call_fn(prev = .15, sens = .85, spec = .75, sum_w = NULL)
    call_fn(prev = .15, sens = .85, spec = .75, sum_w = 2)
    call_fn(prev = .15, sens = .85, spec = .75, sum_w = -1)
    call_fn(prev = .15, sens = .85, spec = .75, sum_w = 0)

  } else {

    call_fn(prev = .15, sens = .85, spec = .75, brd_w = NULL)
    call_fn(prev = .15, sens = .85, spec = .75, brd_w = 2)
    call_fn(prev = .15, sens = .85, spec = .75, brd_w = 0)

  }

})


# ----------
# eof.
