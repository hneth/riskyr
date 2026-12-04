# Tests (12): Plot utility functions
# 2026 12 04
# ----------------------------------

# Goal: Pin the text of label builders and cover the low-level helpers
# (box objects, margin labels, link and box drawing) that plots rely on.
# Graphics output is discarded to a null PDF device.


test_that("every exported plot_*() function runs with default arguments", {

  pdf(NULL); on.exit(dev.off())

  # The exported plot_*() functions that work from package defaults:
  plot_fns <- c("plot_area", "plot_bar", "plot_curve", "plot_fnet",
                "plot_icons", "plot_plane", "plot_prism", "plot_tab")

  for (fn in plot_fns) {

    expect_no_error(do.call(fn, list()))

  }

})


test_that("make_freq_lbl() labels the 4 essential frequencies", {

  expect_equal(make_freq_lbl(80, 20, 90, 810),
               "Freq (N = 1000):  TP = 80, FN = 20, FP = 90, TN = 810")

})


test_that("make_cond_lbl() formats single, multiple, NA and missing values", {

  expect_equal(make_cond_lbl(.1, .8, .9),
               "Cond:  prev = 10%, sens = 80%, spec = 90%, ")

  # Small values (< 1%) are shown with more digits:
  expect_equal(make_cond_lbl(.001, 6/7, 2/3),
               "Cond:  prev = 0.1%, sens = 85.7%, spec = 66.7%, ")

  # NA values:
  expect_equal(make_cond_lbl(NA, NA, NA),
               "Cond:  prev = NA, sens = NA, spec = NA, ")

  # Vectors of values:
  expect_equal(make_cond_lbl(c(.1, .2), c(.5, .6), c(.7, .8)),
               "Cond:  prev = 10/20%, sens = 50/60%, spec = 70/80%, ")
  expect_equal(make_cond_lbl(c(.001, .2), c(.005, .6), c(.7, .008)),
               "Cond:  prev = 0.1/20%, sens = 0.5/60%, spec = 70/0.8%, ")

  # Something else (e.g., NULL):
  expect_equal(make_cond_lbl(NULL, NULL, NULL),
               "Cond:  prev = ?, sens = ?, spec = ?, ")

})


test_that("make_dec_lbl() labels decision-based probabilities", {

  expect_equal(make_dec_lbl(ppod = 1/3, PPV = 2/3, NPV = 1/7),
               "Dec:  ppod = 33.3%, PPV = 66.7%, NPV = 14.3%")

})


test_that("make_accu_lbl() gives reduced and complete labels", {

  # Reduced label (acc only):
  expect_equal(make_accu_lbl(acc = 1/3), "Accu:  acc = 33.3%")

  # Complete label with balanced accuracy (w = .5):
  expect_equal(make_accu_lbl(acc = .85, w = .5, wacc = .85, mcc = .5),
               "Accu:  acc = 85%, bacc = 85%, mcc = 0.5 ")

  # Complete label with weighted accuracy (w != .5):
  expect_equal(make_accu_lbl(acc = .85, w = .7, wacc = .8, mcc = .5),
               "Accu:  acc = 85%, wacc = 80% (w = 0.7), mcc = 0.5 ")

})


test_that("label_note() describes area scaling", {

  expect_equal(label_note("hr", "f"), "Horizontal widths are scaled by frequencies.")
  expect_equal(label_note("sq", "p"), "Areas are scaled by probabilities.")
  expect_equal(label_note("bar", "f"), "Bar heights are scaled by frequencies.")
  expect_equal(label_note("xx", "x"), "Areas are scaled by .")  # unknown inputs
  expect_equal(label_note(NULL), "")

})


test_that("make_title_sub() combines main title and subtitle", {

  expect_equal(make_title_sub("Main", "Sub"), "Main:\nSub")
  expect_equal(make_title_sub("Main", ""), "Main")
  expect_equal(make_title_sub("", "Sub"), "Sub")

})


test_that("make_box() creates and validates box objects", {

  b <- make_box("b1", x = .1, y = .2, lx = 1, ly = 2)

  expect_s3_class(b, "box")
  expect_equal(b$name, "b1")
  expect_equal(c(b$x, b$y, b$lx, b$ly), c(.1, .2, 1, 2))

  expect_error(make_box(1, 0, 0, 1, 1), "name must be a character")
  expect_error(make_box("b", "0", 0, 1, 1), "x must be numeric")
  expect_error(make_box("b", 0, "0", 1, 1), "y must be numeric")
  expect_error(make_box("b", 0, 0, "1", 1), "lx must be numeric")
  expect_error(make_box("b", 0, 0, 1, "1"), "ly must be numeric")

})


test_that("print.box() prints name, position and size", {

  b <- make_box("b1", x = .1, y = .2, lx = 1, ly = 2)

  expect_output(print(b), "box name: b1")
  expect_output(print(b), "position: x = 0.1 ; y = 0.2")
  expect_output(print(b), "height:  ly = 2")

})


test_that("all_equal() detects identical elements", {

  expect_true(all_equal(c(1, 1, 1)))
  expect_true(all_equal(NA))
  expect_true(all_equal(c("white", "white")))
  expect_false(all_equal(c(1, 0, 1)))
  expect_false(all_equal(NULL))

})


test_that("plot_exists() reflects the state of the graphics devices", {

  while (!is.null(grDevices::dev.list())) { grDevices::dev.off() }
  expect_false(plot_exists())

  pdf(NULL); on.exit(dev.off())
  expect_true(plot_exists())

})


test_that("ex() returns invisibly and restores par()", {

  pdf(NULL); on.exit(dev.off())
  plot(0:1, 0:1)

  expect_null(ex())
  expect_invisible(ex())

})


test_that("box_text() returns the coordinates of its text box(es)", {

  pdf(NULL); on.exit(dev.off())
  plot(0:1, 0:1)

  # 1 label: vector (xleft, xright, ybottom, ytop), centered on (x, y):
  r1 <- box_text(.5, .5, "Hi", col_bg = "gold")
  expect_length(r1, 4)
  expect_true(r1[1] < .5 && r1[2] > .5 && r1[3] < .5 && r1[4] > .5)

  # 2 labels, recycled coordinates and all pos values: matrix with 1 row per label:
  r2 <- box_text(c(.2, .8), c(.2, .8), c("a", "bb"), pos = 4, padding = .5)
  expect_equal(dim(r2), c(2, 4))
  expect_true(all(r2[, 1] >= c(.2, .8) - 1e-9))  # boxes start at (or right of) x

  for (p in 1:3) { expect_no_error(box_text(.5, .5, "x", pos = p)) }

  # y missing (uses x), y recycled, and adj given:
  expect_no_error(box_text(.5, labels = "x", adj = 0))
  expect_no_error(box_text(c(.2, .4, .6), .5, c("a", "b", "c")))
  expect_no_error(box_text(.5, c(.2, .4), c("a", "b")))

  expect_error(box_text(.5, .5, "x", pos = 9), "Invalid argument pos")

})


test_that("plot_poly() draws a polygon with and without a label", {

  pdf(NULL); on.exit(dev.off())
  plot(0:1, 0:1)

  expect_no_error(plot_poly(0, 0, 1, 0, 0, 1, 1, 1, col_fill = "red"))
  expect_no_error(plot_poly(0, 0, 1, 0, 0, 1, 1, 1, col_fill = "red", lbl = "label"))

})


test_that("plot_mar() adds margin labels for all option combinations", {

  s <- riskyr(prev = .1, sens = .8, spec = .9, N = 1000)

  fr <- list(hi = 80, mi = 20, fa = 90, cr = 810)
  pr <- list(prev = .1, sens = .8, spec = .9,
             ppod = .17, PPV = 80/170, NPV = 810/830)

  pdf(NULL); on.exit(dev.off())
  plot(0:1, 0:1)

  expect_no_error(plot_mar(cur_freq = fr, cur_prob = pr, note = "A note"))
  expect_no_error(plot_mar(cur_freq = fr, cur_prob = pr, accu_from_freq = TRUE))
  expect_no_error(plot_mar(show_freq = FALSE, show_cond = FALSE,
                           show_dec = FALSE, show_accu = FALSE,
                           cur_freq = fr, cur_prob = pr))

})


test_that("label_prob() labels all probability names with every label type", {

  pr <- comp_prob(prev = .15, sens = .85, spec = .75)

  for (pn in c("prev", "cprev", "sens", "spec", "mirt", "fart",
               "ppod", "cppod", "pned", "PPV", "NPV", "FDR", "FOR",
               "acc", "cor", "err")) {

    for (lt in c("def", "default", "abb", "nam", "num", "namnum", "min", "mix", "val", "all")) {

      expect_no_error(suppressWarnings(label_prob(pn, lbl_type = lt, cur_prob = pr)))

    }
  }

  # Specific values:
  expect_equal(label_prob("sens", lbl_type = "num", cur_prob = pr), "85%")
  expect_match(label_prob("sens", lbl_type = "namnum", cur_prob = pr), "85%")
  expect_match(label_prob("PPV", lbl_type = "def", cur_prob = pr), "PPV")

  # Hidden labels:
  for (lt in list(NA, NULL, "no", "none", "hide", "nil")) {

    expect_true(is.na(label_prob("sens", lbl_type = lt, cur_prob = pr)))

  }

  expect_true(is.na(label_prob(NA, cur_prob = pr)))

})


test_that("label_freq() labels all frequency names with every label type", {

  fr <- comp_freq(prev = .15, sens = .85, spec = .75, N = 1000)

  for (fn in c("N", "cond_true", "cond_false", "dec_pos", "dec_neg",
               "dec_cor", "dec_err", "hi", "mi", "fa", "cr")) {

    for (lt in c("def", "default", "abb", "nam", "num", "namnum", "val", "all")) {

      expect_no_error(label_freq(fn, lbl_type = lt, cur_freq = fr))

    }
  }

  expect_equal(label_freq("hi", lbl_type = "num", cur_freq = fr), "128")
  expect_true(is.na(label_freq("hi", lbl_type = "no", cur_freq = fr)))
  expect_true(is.na(label_freq("hi", lbl_type = NULL, cur_freq = fr)))

  # Long labels are split into 2 lines at the separator:
  expect_no_error(label_freq("dec_cor", lbl_type = "namnum", lbl_sep = " = ", cur_freq = fr))

})


test_that("plot_link() connects boxes from every position", {

  b1 <- make_box("cond_true", .3, .8, .3, .1)
  b2 <- make_box("hi",        .2, .4, .2, .1)

  pdf(NULL); on.exit(dev.off())
  plot(0:1, 0:1, type = "n")

  ok <- function(e) expect_no_error(suppressWarnings(suppressMessages(e)))

  for (p1 in c(NULL, 0:8)) {

    for (p2 in 0:8) {

      ok(plot_link(b1, b2, pos1 = p1, pos2 = p2))

    }

  }

  # Label types, explicit labels and scaled line widths:
  for (lt in c("def", "nam", "num", "namnum", "no", NA)) {

    ok(plot_link(b1, b2, 3, 1, lbl_type = lt, cur_prob = comp_prob()))

  }

  ok(plot_link(b1, b2, 3, 1, lbl = "My label"))
  ok(plot_link(b1, b2, 3, 1, p_scale = TRUE, p_lwd = 5, arr_code = 2))
  ok(plot_link(b1, b2, NULL, NULL))
  ok(plot_link(make_box("unknown_a", .3, .8, .3, .1),
                     make_box("unknown_b", .2, .4, .2, .1), 3, 1))

})


test_that("plot_cbox() draws a box with optional labels", {

  pdf(NULL); on.exit(dev.off())
  plot(0:1, 0:1, type = "n")

  expect_no_error(plot_cbox(.5, .5, .2, .2))
  expect_no_error(plot_cbox(.5, .5, .2, .2, lbl = "Mid", lbl_top = "Top", lbl_bot = "Bottom"))
  expect_no_error(plot_cbox(.5, .5, .2, .2, density = 20, angle = 30, col_fill = "gold"))

})


test_that("label_prob() labels names of accuracy-based probabilities", {

  pr <- comp_prob(prev = .15, sens = .85, spec = .75)

  expect_equal(label_prob("acc_hi", lbl_type = "namnum", cur_prob = pr), "p(hi | dec_cor) = 16.7%")

  expect_equal(label_prob("acc_hi", lbl_type = "nam", cur_prob = pr), "p(hi | dec_cor)")

  expect_match(label_prob("err_fa", lbl_type = "def", cur_prob = pr), "^p\\(fa\\|err\\) = ")

  for (pn in c("acc_hi", "acc_cr", "err_mi", "err_fa")) {

    for (lt in c("nam", "namnum", "def", "num")) {

      expect_no_error(label_prob(pn, lbl_type = lt, cur_prob = pr))

    }

  }

})


test_that("label_prob() labels values that are not probabilities as numbers", {

  pr <- comp_prob(prev = .15, sens = .85, spec = .75)
  pr$sens <- 2  # not a probability

  expect_equal(suppressWarnings(label_prob("sens", lbl_type = "num", cur_prob = pr)), "2")

  expect_equal(suppressWarnings(label_prob("sens", lbl_type = "namnum", cur_prob = pr)), "Sensitivity = 2")

  expect_equal(suppressWarnings(label_prob("sens", lbl_type = "def", cur_prob = pr)), "sens = 2")

})


test_that("label_freq() shortens names containing a dot", {

  fr <- comp_freq(prev = .15, sens = .85, spec = .75, N = 1000)

  expect_equal(label_freq("cond.true", lbl_type = "abb", cur_freq = fr), "true")

  expect_equal(label_freq("freq.hi", lbl_type = "abb", cur_freq = fr), "hi")

})


# ----------
# eof.
