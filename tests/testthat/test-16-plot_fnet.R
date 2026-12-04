# Tests (16): plot_fnet() and read_by()
# 2026 12 04
# -------------------------------------

# Goal: Verify that plot_fnet() RUNS across its option values and that read_by()
# handles perspectives of any length. (Output is discarded to a null PDF device.)


# Helper: Run a plot call on a null device, checking that it does not fail.
run_plot <- function(expr) {

  pdf(NULL); on.exit(dev.off())
  expect_no_error(suppressWarnings(suppressMessages(expr)))

}


test_that("plot_fnet() runs for key arguments (arrows, joint probabilities, palettes)", {

  pdf(NULL); on.exit(dev.off())

  # Frequency net:
  expect_no_error(plot_fnet(by = "cddc", col_pal = pal_mod))
  expect_no_error(plot_fnet(by = "cd", col_pal = pal_rgb,
                            arr_c = 2, joint_p = FALSE, p_scale = TRUE))

})


test_that("plot_fnet() runs across its option values", {

  pdf(NULL); on.exit(dev.off())

  by2  <- c("cddc", "cdac", "dccd", "dcac", "accd", "acdc")  # 2-perspective combos
  flbl <- c("num", "nam", "abb", "namnum", "def", "no")
  plbl <- c("mix", "def", "nam", "num", "namnum", "abb", "min", "no")

  fn <- "plot_fnet"

  for (b  in by2)                 expect_no_error(do.call(fn, list(by    = b)))
  for (a  in c("no", "hr", "sq")) expect_no_error(do.call(fn, list(area  = a)))
  for (sc in c("p", "f"))         expect_no_error(do.call(fn, list(scale = sc)))
  for (fl in flbl)                expect_no_error(do.call(fn, list(f_lbl = fl)))
  for (pl in plbl)                expect_no_error(do.call(fn, list(p_lbl = pl)))

})


test_that("plot_fnet() runs for all perspectives, areas and label types", {

  for (by in c("cd", "dc", "ac", "cddc", "cdac", "dccd", "dcac", "accd", "acdc")) {

    run_plot(plot_fnet(prev = .15, sens = .85, spec = .75, N = 100, by = by))

  }

  for (ar in c("no", "sq")) {

    for (sc in c("p", "f")) {

      run_plot(plot_fnet(prev = .15, sens = .85, spec = .75, N = 100, area = ar, scale = sc))

    }

  }

  for (pl in c("def", "abb", "min", "mix", "nam", "num", "namnum", "no")) {

    run_plot(plot_fnet(prev = .15, sens = .85, spec = .75, N = 100, p_lbl = pl, p_scale = TRUE))

  }

  run_plot(plot_fnet(prev = .15, sens = .85, spec = .75, N = 100, joint_p = FALSE))
  run_plot(plot_fnet(prev = .15, sens = .85, spec = .75, N = 100,
                     f_lbl = "namnum", f_lwd = 1, round = FALSE, sample = TRUE,
                     mar_notes = TRUE, sub = "Subtitle"))

})


test_that("read_by() handles perspectives of any length", {

  expect_equal(read_by("cddc"), c("cd", "dc", "cddc"))
  expect_equal(suppressMessages(read_by("cd")), c("cd", NA, "cd"))
  expect_equal(suppressMessages(read_by("xx")), c("cd", NA, "cd"))

  # 3-character input: 2nd perspective is invalid and replaced by a default:
  expect_message(res <- read_by("cdc"), "Invalid 2nd perspective")
  expect_equal(res, c("cd", "dc", "cddc"))

})


# ----------
# eof.
